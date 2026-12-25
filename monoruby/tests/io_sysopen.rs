//! #3104: the mode and the permission of `IO.sysopen`, and of `File.open`
//! where the two read them alike.
//!
//! In a process of its own, on monoruby and on the host CRuby: the umask
//! and the current directory are the process's.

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

/// Runs `body` in a fresh directory. `t` prints what a block answered,
/// and `look(path, ..)` says what `IO.sysopen` made of its arguments.
#[track_caller]
fn check(body: &str) {
    let script = format!(
        r##"
        require "tmpdir"
        require "fcntl"
        def t
          p yield
        rescue SystemCallError, ArgumentError, TypeError, RangeError => e
          p [e.class, e.message]
        end
        def look(path, *args)
          io = IO.for_fd(IO.sysopen(path, *args))
          st = io.stat
          [io.fcntl(Fcntl::F_GETFL), io.close_on_exec?, st.mode.to_s(8), st.size]
        ensure
          io&.close
        end
        class Int
          def initialize(v) = @v = v
          def to_int = @v
          def inspect = "Int"
        end
        class Str
          def initialize(v) = @v = v
          def to_str = @v
          def inspect = "Str"
        end
        Dir.mktmpdir do |d|
          Dir.chdir(d) do
            File.umask(022)
            {body}
          end
        end
        "##
    );
    let expected = run(&mut Command::new(monoruby::tests::ruby_path()), &script);
    let actual = run(&mut Command::new(env!("CARGO_BIN_EXE_monoruby")), &script);
    assert_eq!(actual, expected);
}

#[test]
fn mode() {
    check(
        r##"
        [nil, "r", "w", "a", "r+", "w+", "a+", "rb", "wb", "rb+", "r+b", "a+b", "rt", "wt", "r+t",
         "+r", "wx", "wbx", "w+x", "rx", "ax", "zz", "", "rw", "r++", "rbt", "wtb", "r:utf-8",
         "wx:utf-8", "zz:utf-8", "r+:utf-8:euc-jp", "r\0", "r ", :r, 1.5, true, [],
         0, 1, 2, File::RDWR | File::CREAT, File::WRONLY | File::CREAT | File::EXCL,
         File::RDWR | File::TRUNC, File::WRONLY | File::APPEND, File::RDONLY | File::NONBLOCK,
         2**31, -2**31 - 1, 2**40, 2**70, Int.new(2), Int.new("a"), Int.new(nil), Str.new("w"), Str.new(3)
        ].each do |mode|
          File.write("there", "data")
          p mode
          t { look("there", mode) }
          t { look("new", mode) }
          t { File.open("there", mode) { File.size("there") } }
          File.delete("new") if File.exist?("new")
        end
        t { look("there") }
        t { look(".") }
        t { look(".", "w") }
        t { look("no/such") }
        t { look("a\0b") }
        "##,
    );
}

#[test]
fn permission() {
    check(
        r##"
        perms = [nil, 0600, 0777, 0, Int.new(0640), 1.9, "x", true]
        # What does not fit a `mode_t` depends on how wide that is.
        perms += [-1, -2**31, -2**31 - 1, 2**32, 2**70] if RUBY_PLATFORM.include?("linux")
        perms.each do |perm|
          p perm
          [-> { look("new", "w", perm) }, -> { look("new", File::RDWR | File::CREAT, perm) },
           -> { File.open("new", "w", perm) { File.stat("new").mode.to_s(8) } },
           -> { File.open("new", "w", perm: perm) { File.stat("new").mode.to_s(8) } }].each do |open|
            t(&open)
            File.delete("new") if File.exist?("new")
          end
        end
        # The path, the mode and the permission are read in this order.
        t { IO.sysopen(1, "zz", "x") }
        t { IO.sysopen("no/such", "zz", "x") }
        t { IO.sysopen("no/such", "r", "x") }
        "##,
    );
}

/// The open of a FIFO waits for its other end without stopping the
/// thread that is to open it.
#[test]
fn fifo() {
    check(
        r##"
        File.mkfifo("ff")
        reader = Thread.new { IO.for_fd(IO.sysopen("ff")).read }
        sleep 0.05
        IO.open(IO.sysopen("ff", "w"), "w") { |w| w.write("hey") }
        p reader.value
        "##,
    );
}
