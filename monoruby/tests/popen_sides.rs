//! The two sides of an `IO.popen` stream: copies of it, its descriptors
//! and closing one side after the other (#3248, #3259, #3260).
//!
//! Each script runs in a process of its own, on monoruby and on the host
//! CRuby, as it names descriptors and waits for children (see
//! `spawn_fds.rs`).

use std::process::Command;

fn run(cmd: &mut Command, script: &str) -> String {
    let out = cmd
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .arg("--disable=gems")
        .arg("-e")
        .arg(script)
        .output()
        .expect("failed to spawn");
    assert!(
        out.status.success(),
        "{:?} failed: {}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8(out.stdout).unwrap()
}

#[track_caller]
fn assert_same_as_cruby(script: &str) {
    let prelude = r##"
    def attempt = (yield rescue [$!.class, $!.message])
    def status = $?&.exitstatus
    def named?(io) = io.inspect == "#<#{io.class}:fd #{io.fileno}>"
    "##;
    let script = format!("{prelude}{script}");
    let expected = run(&mut Command::new(monoruby::tests::ruby_path()), &script);
    let actual = run(&mut Command::new(env!("CARGO_BIN_EXE_monoruby")), &script);
    assert!(!expected.is_empty());
    assert_eq!(actual, expected);
}

/// `dup` and `clone` copy both sides, and each copy is closed on its own.
#[test]
fn a_copy_of_a_duplex_popen_has_both_sides() {
    assert_same_as_cruby(
        r##"
    io = IO.popen("cat", "r+")
    d = io.dup
    p named?(io), named?(d), d.fileno != io.fileno
    p d.pid == io.pid, d.sync, d.close_on_exec?, d.autoclose?
    io.close_write
    p d.write("abc"), d.close_write, d.read(3), d.read, io.read
    d.close
    p d.closed?, status
    io.close
    p $?, io.inspect

    # What the original has buffered goes out ahead of the copy's.
    io = IO.popen("cat", "r+")
    io.sync = false
    io.write("pend")
    d = io.clone
    p d.sync, d.write("Z")
    d.flush
    p io.read(5)
    # Only the write side of the copy is left.
    d.close_read
    p d.closed?, named?(d), d.syswrite("k"), io.read(1)
    e = d.dup
    p e.write_nonblock("n"), io.read(1), attempt { e.read }
    # The child ends once nobody can write to it any more.
    Thread.new { e.close }
    io.close_write
    d.close_write
    p d.closed?, d.inspect
    "##,
    );
}

/// The copies of a stream with one side, of a subclass, and what else a
/// copy takes over.
#[test]
fn a_copy_of_a_popen_keeps_its_state() {
    assert_same_as_cruby(
        r##"
    io = IO.popen("echo hi; exit 3")
    d = io.dup
    p named?(io), d.pid == io.pid, d.sync, d.read, attempt { d.write("a") }
    d.close
    p status
    io.close
    p $?

    io = IO.popen("cat >/dev/null", "w")
    d = io.dup
    p named?(io), named?(d), d.write("a"), attempt { d.read }

    class Sub < IO; end
    io = Sub.popen("cat", "r+", external_encoding: "EUC-JP")
    io.timeout = 5
    io.write("one\ntwo\n")
    io.gets
    d = io.dup
    p d.class, named?(d), d.lineno, d.external_encoding, d.timeout, d.binmode?
    p IO.select(nil, [d], nil, 0)[1].size
    io.close_write
    d.close_write
    p io.gets, d.gets

    p attempt { io.close; io.dup }
    "##,
    );
}

/// A stream without a path names its descriptor, a copy its own; a copy
/// is synchronized as the original is.
#[test]
fn inspect_and_sync_of_copies() {
    assert_same_as_cruby(
        r##"
    r, w = IO.pipe
    p named?(r), named?(w), named?(r.dup), named?(w.dup)
    p r.sync, r.dup.sync, w.dup.sync
    f = File.open("/dev/null", "w")
    p f.dup.inspect, f.dup.sync
    f.sync = true
    g = f.dup
    f.sync = false
    p g.sync, f.dup.sync
    p $stdout.dup.inspect
    f.reopen(w)
    p f.inspect == "#<File:fd #{f.fileno}>"
    io = IO.popen("cat", "r+")
    a = io.sync
    io.close_write
    p a, io.sync, IO.popen("echo").sync
    "##,
    );
}

/// Closing the side a stream has left closes the stream and waits for the
/// child, whose status is `$?`; one reaped by somebody else leaves none.
#[test]
fn closing_the_last_side_waits_for_the_child() {
    assert_same_as_cruby(
        r##"
    def fresh(mode)
      `exit 9`
      IO.popen("exit 3", mode)
    end
    %w[w r].each do |mode|
      %i[close_write close_read].each do |name|
        io = fresh(mode)
        p [mode, name, io.__send__(name), io.closed?, status]
      end
    end
    [%i[close_read close_write], %i[close_write close_read], %i[close_write close_write]].each do |names|
      io = fresh("r+")
      p names.map { |name| io.__send__(name); [io.closed?, status] }
    end
    io = fresh("r")
    Process.wait(io.pid)
    io.close
    p $?
    fresh("r+") { }
    IO.popen("exit 3", "r+") { |i| Process.wait(i.pid) }
    p $?
    "##,
    );
}

/// `autoclose = false` leaves the descriptor `#fileno` names open.
#[test]
fn autoclose_of_a_popen() {
    assert_same_as_cruby(
        r##"
    io = IO.popen("echo a; exit 3", "r+")
    d = io.dup
    d.autoclose = false
    p io.autoclose?, d.autoclose?
    fd = d.fileno
    d.close
    p status, IO.for_fd(fd).read
    io.autoclose = false
    io.autoclose = true
    fd = io.fileno
    io.close
    p attempt { IO.for_fd(fd) }

    io = IO.popen("exec cat >/dev/null", "r+")
    io.close_read
    pid = io.pid
    io.autoclose = false
    w = IO.for_fd(io.fileno, "w")
    w.sync = true
    p w.write("a"), io.autoclose?
    Process.kill(:KILL, pid)
    io.close
    p $?.signaled?, w.close
    "##,
    );
}

/// An IO made over a descriptor of a `popen` stream only borrows it: both
/// can be closed. (CRuby closes it twice, for an `EBADF`.)
#[test]
fn an_io_over_the_descriptor_of_a_popen() {
    let script = r##"
    [0, 1].each do |first|
      io = IO.popen("echo a", "r+")
      ios = [io, IO.new(io.fileno)]
      p ios[1].read
      ios.rotate(first).each(&:close)
      p ios.map(&:closed?)
    end
    "##;
    let out = run(&mut Command::new(env!("CARGO_BIN_EXE_monoruby")), script);
    assert_eq!(out, "\"a\\n\"\n[true, true]\n".repeat(2));
}

/// `sync=` on a stream without a write side is kept all the same.
#[test]
fn sync_of_a_popen_that_is_only_read() {
    assert_same_as_cruby(
        r##"
    io = IO.popen("echo a")
    p io.sync
    io.sync = false
    p io.sync, io.dup.sync
    io.sync = true
    p io.sync, io.read
    io.close
    io = IO.popen("cat", "r+")
    io.close_write
    io.sync = false
    p io.sync
    io.sync = true
    p io.sync
    io.close
    "##,
    );
}

/// Every read writes out first what is still buffered for the child
/// (#3265), also one that does not wait for input.
#[test]
fn a_read_flushes_what_the_child_waits_for() {
    assert_same_as_cruby(
        r##"
    def cat
      io = IO.popen("cat", "r+")
      io.sync = false
      io.write("abc\n")
      yield io
    ensure
      io.close
    end
    # Whether the child has been given the line, and so has answered.
    def answered?(io) = io.wait(1, 5) == 1

    reads = {
      gets: [], readline: [], getc: [], readchar: [], getbyte: [], readbyte: [],
      eof?: [], read: [2], readpartial: [10], sysread: [10],
    }
    reads.each { |name, args| cat { |io| p [name, io.__send__(name, *args)] } }
    %i[each_line each_char each_codepoint].each do |name|
      cat { |io| p [name, io.__send__(name) { |x| break x }] }
    end

    cat { |io| p io.wait_readable(5).equal?(io) }
    cat { |io| p io.wait_priority(0), answered?(io) }
    cat { |io| io.read_nonblock(1, exception: false); p answered?(io) }
    cat { |io| p io.read_nonblock(0), answered?(io) }
    cat { |io| p io.read(0), answered?(io) }
    cat { |io| p io.readpartial(0), answered?(io) }
    cat { |io| p io.gets(0), answered?(io) }
    cat { |io| p attempt { io.pread(1, 0) }.first, answered?(io) }
    cat { |io| io.ungetbyte(65); p io.eof?, io.getbyte, answered?(io) }
    cat { |io| io.ungetbyte(65); p io.wait_readable(0), io.getbyte, answered?(io) }
    cat { |io| io.ungetc("x"); p io.getc, answered?(io) }
    cat { |io| io.set_encoding("UTF-8:UTF-16LE"); p io.gets.encoding, io.write("d"), io.getc.encoding }
    cat do |io|
      r, w = IO.pipe
      p IO.copy_stream(io, w, 4), r.read(4)
    end
    cat { |io| d = io.dup; d.write("dup\n"); p d.gets; io.close_write; p d.close }

    # Neither `select` nor `wait` flushes.
    cat { |io| p IO.select([io], nil, nil, 0.1), io.wait(1, 0.1), io.gets }
    "##,
    );
}

/// The flush of a read waits for room when the child is not reading yet,
/// and raises when it never will.
#[test]
fn a_read_flushes_into_a_full_or_broken_pipe() {
    assert_same_as_cruby(
        r##"
    io = IO.popen("sleep 0.2; cat", "r+")
    sent = 0
    begin
      loop { sent += io.write_nonblock("x" * 4096) }
    rescue IO::WaitWritable
    end
    io.sync = false
    io.write("tail\n")
    ticks = 0
    t = Thread.new { loop { ticks += 1; sleep 0.01 } }
    p io.gets.size == sent + 5, ticks > 1
    t.kill.join
    io.close

    io = IO.popen("exec 0<&-; echo ready; sleep 0.1; echo z", "r+")
    p io.gets
    io.sync = false
    io.write("a")
    p attempt { io.gets }, attempt { io.read(1) }, attempt { io.wait_readable }
    attempt { io.close }

    io = IO.popen("cat", "r+")
    io.sync = false
    io.write("a")
    io.close_read
    p attempt { io.gets }, attempt { io.wait_readable }
    io.close
    "##,
    );
}
