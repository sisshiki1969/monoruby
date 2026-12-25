//! #3108: the methods that take a path and read or write the file
//! themselves, on a FIFO. Its open(2) waits for the other end, and a read
//! for what the other end writes: the other threads, one of which is that
//! end, have to run meanwhile.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
require "tmpdir"
require "stringio"
require "timeout"
# What the block answers with a thread that writes `text` to the FIFO whose
# path it gets, a character at a time. (No chdir: other tests may run in
# this process.)
def fed(text = "héy\nyou\n", pause = 0)
  Dir.mktmpdir do |dir|
    ff = File.join(dir, "ff")
    File.mkfifo(ff)
    reader = Thread.new { yield ff, dir rescue [$!.class, $!.message.sub(dir, "D")] }
    writer = Thread.new do
      sleep 0.02
      File.open(ff, "w") do |f|
        f.sync = true
        text.each_char { |c| f.write(c); sleep pause if pause > 0 }
      end
    rescue Errno::EPIPE
    end
    r = reader.join(20) ? reader.value : :hang
    writer.join
    r
  end
end
# What the block answers, and what another thread reads from the FIFO.
def drained
  Dir.mktmpdir do |dir|
    ff = File.join(dir, "ff")
    File.mkfifo(ff)
    reader = Thread.new { sleep 0.02; File.open(ff, &:read) }
    writer = Thread.new { yield ff, dir rescue [$!.class, $!.message] }
    writer.join(20) ? [writer.value, reader.value] : :hang
  end
end
"##;

#[test]
fn reads() {
    run_test_once(&format!(
        r##"{PRELUDE}
        [fed {{ |ff| File.read(ff) }}, fed {{ |ff| File.read(ff, 3) }}, fed {{ |ff| File.read(ff, 3, 1) }},
         fed {{ |ff| File.read(ff, mode: "rb").encoding.to_s }}, fed {{ |ff| File.binread(ff) }},
         fed {{ |ff| File.binread(ff, 2) }}, fed {{ |ff| File.binread(ff, 2, 1) }},
         fed {{ |ff| IO.readlines(ff, chomp: true) }}, fed {{ |ff| a = []; IO.foreach(ff) {{ |l| a << l }}; a }},
         fed {{ |ff, dir| [IO.copy_stream(ff, dir + "/out"), File.read(dir + "/out")] }},
         fed {{ |ff| s = StringIO.new; [IO.copy_stream(ff, s, 4), s.string] }},
         fed {{ |ff| File.open("/dev/null") {{ |f| f.reopen(ff, "r"); f.read }} }},
         fed("") {{ |ff| File.read(ff) }}, fed("") {{ |ff| [File.read(ff, 3), File.binread("/dev/null", 1)] }}]
        "##
    ));
}

/// The bytes come one by one, with pauses in which nothing is there.
#[test]
fn reads_of_a_slow_writer() {
    run_test_once(&format!(
        r##"{PRELUDE}
        [fed("abcd", 0.01) {{ |ff| File.read(ff) }}, fed("abcd", 0.01) {{ |ff| File.binread(ff) }},
         fed("a\nb\n", 0.01) {{ |ff| IO.readlines(ff) }},
         fed("abcd", 0.01) {{ |ff, dir| IO.copy_stream(ff, dir + "/out") }}]
        "##
    ));
}

/// The mark was taken off by going back to the byte after it, which a FIFO
/// cannot do.
#[test]
fn byte_order_mark() {
    run_test_once(&format!(
        r##"{PRELUDE}
        opt = {{ encoding: "BOM|utf-8" }}
        ["\uFEFFabcdef", "abcdef", "a", "", "\uFEFF"].map do |s|
          File.write(file = File.join(Dir.tmpdir, "bom#{{$$}}"), s)
          [fed(s) {{ |ff| File.read(ff, **opt) }}, fed(s) {{ |ff| File.read(ff, 3, **opt) }},
           fed(s) {{ |ff| IO.readlines(ff, **opt) }}, File.read(file, **opt), File.read(file, 2, **opt),
           File.read(file, 3, 1, **opt)]
        ensure
          File.unlink(file)
        end
        "##
    ));
}

#[test]
fn writes() {
    run_test_once(&format!(
        r##"{PRELUDE}
        [drained {{ |ff| File.write(ff, "abc") }}, drained {{ |ff| File.binwrite(ff, "abc") }},
         drained {{ |ff, dir| File.write(dir + "/src", "xyz"); IO.copy_stream(dir + "/src", ff) }},
         drained {{ |ff, dir| File.write(dir + "/src", "xyz"); IO.copy_stream(dir + "/src", ff, 0) }},
         drained {{ |ff| IO.copy_stream(StringIO.new("sio"), ff) }},
         drained {{ |ff, dir| File.open(dir + "/out", "w") {{ |f| f.reopen(ff, "w"); f.write("q") }} }},
         drained {{ |ff| File.read(ff, mode: "w") }}, drained {{ |ff| IO.readlines(ff, mode: "a") }}]
        "##
    ));
}

/// Regular files go another way: read in one piece by their size, which a
/// file of `/proc` does not tell.
#[test]
fn regular_files() {
    run_test_once(
        r##"
        require "tempfile"
        Tempfile.create("reg") do |f|
          f.write("0123456789" * 1000)
          f.flush
          sizes = [nil, 0, 1, 9999, 10000, 10001, 1 << 20]
          offsets = [nil, 0, 7, 9999, 10000, 10001]
          read = sizes.product(offsets).flat_map do |args|
            [File.read(f.path, *args), File.binread(f.path, *args)].map { |s| s && [s.size, s[0], s[-1], s.encoding.to_s] }
          end
          proc = !File.exist?("/proc/version") ||
                 [File.read("/proc/version"), File.read("/proc/version", 20)].map { |s| s.start_with?("Linux") } == [true, true]
          dir = [-> { File.read("/") }, -> { File.binread("/") }].map { |l| l.call rescue [$!.class, $!.message] }
          [read, proc, dir]
        end
        "##,
    );
}

/// Nobody comes to the other end, or nothing is written there: the thread
/// can be interrupted in either wait.
#[test]
fn interrupts() {
    run_test_once(&format!(
        r##"{PRELUDE}
        Dir.mktmpdir do |dir|
          ff = File.join(dir, "ff")
          File.mkfifo(ff)
          calls = [-> {{ File.read(ff) }}, -> {{ File.binread(ff) }}, -> {{ IO.readlines(ff) }},
                   -> {{ IO.copy_stream(ff, dir + "/out") }}, -> {{ File.read(ff, mode: "w") }}]
          waits = -> {{
            calls.map do |c|
              Timeout.timeout(0.05) {{ c.call }}
            rescue Timeout::Error, IOError => e
              e.class.to_s
            end
            }}
            alone = waits.call
            [alone, File.open(ff, File::RDWR) {{ waits.call }}]
        end
        "##
    ));
}
