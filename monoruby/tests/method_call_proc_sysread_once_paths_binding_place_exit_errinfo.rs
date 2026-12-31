//! Five differences from CRuby 4.0.9 found by checking against it:
//!
//! - a block given to `Method#call` / `UnboundMethod#bind_call` is a Proc
//!   in the method that is called (#3281);
//! - `IO#sysread` asks a fiber scheduler's `io_read` once, and raises for
//!   what it answers (#3310);
//! - `SyntaxError#path` of an `eval` and
//!   `ObjectSpace.allocation_sourcefile` are BINARY (#3331);
//! - the line of `Binding#source_location` for the Binding of a Proc and
//!   for `binding` through `send` (#3333);
//! - `$!` in an `at_exit` handler after `exit` / `abort` (#3336).
extern crate monoruby;
use monoruby::tests::*;
use std::process::Command;

/// CRuby's `method_call` and `umethod_bind_call` make a Proc of the
/// block they are given (`rb_block_proc`), so the method called has a
/// Proc where a plain call or a `send` would hand it the block, and
/// `Hash#each` asks a Proc by another rule
/// (`rb_block_pair_yield_optimizable`): the stand-in block of `find` is
/// handed the pair, and the one of `map` over a lambda with a rest too.
///
/// The harness runs the code often enough for the JIT to turn `call`
/// into a call of the method itself, where no frame of `Method#call` is
/// left to tell.
#[test]
fn a_block_given_to_a_method_object_is_a_proc() {
    run_test(
        r#"
        class W
          include Enumerable
          def initialize(h) = @h = h
          def each(&b) = method(:walk).call(&b)
          def walk(&c) = @h.each(&c)
        end
        class WBindCall < W
          def each(&b) = method(:walk).unbind.bind_call(self, &b)
        end
        class WParen < W
          def each(&b) = method(:walk).(&b)
        end
        class WIndex < W
          def each(&b) = method(:walk)[&b]
        end
        class WHashEach < W
          def each(&b) = @h.method(:each).call(&b)
        end
        class WHashBindCall < W
          def each(&b) = @h.method(:each).unbind.bind_call(@h, &b)
        end
        class WToProc < W
          def each(&b) = method(:walk).to_proc.call(&b)
        end
        class WBound < W
          def each(&b) = W.instance_method(:walk).bind(self).call(&b)
        end
        class WTwice < W
          def each(&b) = method(:walk2).call(&b)
          def walk2(&c) = walk(&c)
        end
        class WEachPair < W
          def each(&b) = @h.each_pair.method(:each).call(&b)
        end
        class WCurry < W
          def each(&b) = method(:walk).curry.call(&b)
        end
        class WAlias < W
          alias_method :w, :walk
          def each(&b) = method(:w).call(&b)
        end
        class WPublicSend < W
          def each(&b) = method(:walk).public_send(:call, &b)
        end
        class WCallOfCall < W
          def each(&b) = method(:walk).method(:call).call(&b)
        end
        # Not through a Method object: the block stays a block.
        class WSend < W
          def each(&b) = send(:walk, &b)
        end
        class WPlain < W
          def each(&b) = walk(&b)
        end
        # A block written at the `call` is a Proc of its own.
        class WLiteral < W
          def each = method(:walk).call { |*a| yield(*a) }
        end
        def err
          yield
        rescue ArgumentError => ex
          ex.class.to_s
        end
        h = {a: 1, b: 2}
        W.subclasses.push(W).sort_by(&:name).map { |c|
          w = c.new(h)
          [
            c.name,
            err { w.find(&->(k, v) { v > 1 }) },
            err { w.map(&->(k, v, *r) { v }) },
            err { w.map(&->(k, v) { v }) },
            err { w.find { |k, v| v > 1 } },
            err { w.map { |k, v| v } },
            err { w.select(&->(k, v) { v > 1 }) },
            err { w.each(&->(k, v) { v > 1 }).class },
            err { w.any?(&->(k, v) { v > 1 }) },
            err { w.min_by(&->(k, v) { v }) },
            err { w.each_entry.to_a },
            err { w.to_a },
            err { w.inject { |a, b| a + b } },
          ]
        }
        "#,
    );
}

/// The scheduler of the tests of `sysread`: `io_read` answers what
/// `IO::Buffer#read` gave it, an `-EAGAIN` of an empty pipe included, or
/// what the test sets; `io_wait` writes to the pipe before it waits.
const SCHEDULER: &str = r##"
        Warning[:experimental] = false
        sched_class = Class.new do
          attr_reader :events
          attr_accessor :on_wait, :answer
          def initialize; @events = []; end
          def block(blocker, timeout = nil); Fiber.yield; end
          def unblock(blocker, fiber); end
          def kernel_sleep(duration = nil); end
          def io_wait(io, events, timeout)
            @events << [:io_wait, events]
            Fiber.blocking { on_wait&.call; io.wait_readable }
            events
          end
          def io_read(io, buffer, length, offset)
            r = answer || Fiber.blocking { buffer.read(io, length, offset) }
            @events << [:io_read, r]
            r
          end
          def fiber_interrupt(fiber, exception); end
          def fiber(&block); f = Fiber.new(blocking: false, &block); f.resume; f; end
          def close; end
        end
        path = File.join(Dir.tmpdir, "monoruby_sysread_once_#{Process.pid}_#{rand(1 << 32)}")
        File.write(path, "Hello World!\n")
        res = []
        run = ->(answer = nil, &blk) do
          Fiber.set_scheduler(nil)
          s = sched_class.new
          s.answer = answer
          Fiber.set_scheduler(s)
          r = nil
          Fiber.schedule do
            r = blk.call(s)
          rescue SystemCallError, EOFError, IOError, TypeError => e
            r = "#{e.class}: #{e.message.gsub(path, "PATH")}"
          end
          [r, s.events]
        end
"##;

/// `rb_io_sysread` hands what the scheduler's `io_read` answered to
/// `rb_sys_fail` as it is: an `-EAGAIN` raises `Errno::EAGAIN` and an
/// `-EINTR` `Errno::EINTR`, where `read`, `gets` and `readpartial` wait
/// and ask again. The hook is called once either way.
#[test]
fn sysread_asks_the_fiber_scheduler_once() {
    run_test_once(&format!(
        "require 'tmpdir'\nbegin\n{SCHEDULER}\n{}\nensure\nFiber.set_scheduler(nil)\nFile.delete(path) rescue nil\nend\nres",
        r##"
        # An empty pipe that is not blocking: `-EAGAIN`, raised.
        res << run.() { |s| r, w = IO.pipe; s.on_wait = -> { w.write("xyz"); w.close }; r.sysread(10) }
        # The buffered reads wait for it and ask again.
        res << run.() { |s| r, w = IO.pipe; s.on_wait = -> { w.write("xyz"); w.close }; r.readpartial(10) }
        res << run.() { |s| r, w = IO.pipe; s.on_wait = -> { w.write("xyz"); w.close }; r.read(3) }
        # What is there is read, into the buffer given.
        res << run.() { r, w = IO.pipe; w.write("abc"); r.sysread(10) }
        res << run.() { r, w = IO.pipe; w.write("abc"); buf = +"zz"; [r.sysread(2, buf), buf] }
        res << run.() { File.open(path) { |f| [f.sysread(7), f.sysread(3), f.pos] } }
        # The end of the stream.
        res << run.() { r, w = IO.pipe; w.close; r.sysread(10) }
        res << run.() { r, w = IO.pipe; w.close; buf = +"zz"; [(r.sysread(10, buf) rescue $!.class), buf] }
        res << run.(0) { File.open(path) { |f| f.sysread(10) } }
        # Any errno the hook answers is raised, with the path of a File.
        res << run.(-Errno::EINTR::Errno) { r, w = IO.pipe; r.sysread(10) }
        res << run.(-Errno::EBADF::Errno) { r, w = IO.pipe; r.sysread(10) }
        res << run.(-Errno::EAGAIN::Errno) { File.open(path) { |f| f.sysread(10) } }
        res << run.(-Errno::EIO::Errno) { File.open(path) { |f| f.sysread(10) } }
        res << run.("x") { r, w = IO.pipe; r.sysread(3) }
        # Not asked: nothing to read, a buffered stream, a blocking fiber.
        res << run.() { File.open(path) { |f| f.sysread(0) } }
        res << run.() { File.open(path) { |f| f.gets; f.sysread(7) } }
        res << run.() { r, w = IO.pipe; w.write("ab"); r.ungetbyte(65); r.sysread(3) }
        res << run.() { r, w = IO.pipe; w.write("q"); Fiber.blocking { r.sysread(3) } }
        "##
    ));
}

/// The name of an `eval` that is given none is made with no encoding
/// (`rb_sprintf`), and that String is what `SyntaxError#path` answers:
/// BINARY, where the `__FILE__` the parsed source sees is in the
/// source's encoding. A name the `eval` was given is in that String's
/// encoding. The compiler's own SyntaxError (a `yield` in no method)
/// and the one of a regexp literal name the source the same way.
#[test]
fn syntax_error_path_of_an_eval() {
    run_test(
        r##"
        res = []
        t = ->(&blk) do
          blk.call
          :none
        rescue SyntaxError => e
          [e.path.sub(/\A\(eval at .*\)\z/, "(eval at)"), e.path.encoding.to_s, e.path.frozen?,
           e.path.valid_encoding?]
        end
        res << t.() { eval("1 +") }
        res << t.() { binding.eval("1 +") }
        res << t.() { Object.new.instance_eval("1 +") }
        res << t.() { Object.class_eval("1 +") }
        res << t.() { eval("eval('1 +', nil, __FILE__)") }
        res << t.() { eval("1 +", nil, "foo.rb") }
        res << t.() { eval("1 +", nil, "foo\u00e9.rb") }
        res << t.() { eval("1 +", nil, "foo\xff.rb".b) }
        res << t.() { eval("1 +", nil, "foo.rb".encode("Shift_JIS")) }
        res << t.() { eval("1 +", nil, "foo.rb".force_encoding("US-ASCII")) }
        res << t.() { binding.eval("1 +", "bar.rb", 3) }
        res << t.() { Object.new.instance_eval("1 +", "ie.rb") }
        res << t.() { Kernel.module_eval("1 +", "ce.rb") }
        res << t.() { eval("1 +", nil, "(eval at x:1)") }
        res << t.() { eval("yield") }
        res << t.() { eval("yield", nil, "y.rb") }
        res << t.() { eval("yield", nil, "y.rb".encode("Shift_JIS")) }
        res << t.() { eval("/(/") }
        res << t.() { eval("/(/", nil, "r.rb") }
        # The eval'd code's own view of its name is not that String.
        res << eval("__FILE__").encoding.to_s
        res
        "##,
    );
}

/// A file that does not parse is named in the encoding its path has.
#[test]
fn syntax_error_path_of_a_file() {
    run_test_once(
        r##"
        require "tempfile"
        f = Tempfile.new(["bad", ".rb"])
        f.write("1 +\n")
        f.close
        res = [:load, :require].map do |m|
          send(m, f.path)
        rescue SyntaxError => e
          [e.path == f.path, e.path.encoding.to_s, e.path.frozen?]
        end
        f.unlink
        res
        "##,
    );
}

/// objspace keeps the path as a C string and answers `rb_str_new2` of
/// it: a new BINARY String for every call.
#[test]
fn allocation_sourcefile_is_binary() {
    run_test_once(
        r##"
        require "objspace"
        res = []
        ObjectSpace.trace_object_allocations do
          o = Object.new
          f = ObjectSpace.allocation_sourcefile(o)
          res << [f == __FILE__.b, f.encoding.to_s, f.frozen?, f.equal?(ObjectSpace.allocation_sourcefile(o))]
          o = eval("Object.new")
          f = ObjectSpace.allocation_sourcefile(o)
          res << [f.start_with?("(eval at "), f.encoding.to_s, f.frozen?]
          o = eval("Object.new", nil, "foo\u00e9.rb")
          f = ObjectSpace.allocation_sourcefile(o)
          res << [f, f.encoding.to_s, f.frozen?, f.valid_encoding?]
          o = eval("Object.new", nil, "foo\xff.rb".b)
          f = ObjectSpace.allocation_sourcefile(o)
          res << [f, f.encoding.to_s]
        end
        res
        "##,
    );
}

/// CRuby's `proc_binding` puts the Binding of a Proc at the first line
/// of the Proc's block, wherever the Proc was made of it: a block the
/// method was given (`&b`) is no line of the method that made the Proc.
#[test]
fn source_location_of_a_proc_binding() {
    run_test(
        r##"
        def given(&b) = b.binding
        def taken(a,
          &b) = b
        l0 = __LINE__
        res = []
        res << given { }.source_location[1] - l0
        pr = proc do
          1
        end
        res << pr.binding.source_location[1] - l0
        q = taken(1) do

        end
        res << q.binding.source_location[1] - l0
        q = taken(
          1) do |x|
          x
        end
        res << q.binding.source_location[1] - l0
        l = lambda { }
        res << l.binding.source_location[1] - l0
        l2 = ->(x) do
          x
        end
        res << l2.binding.source_location[1] - l0
        q = taken(1) { |x|
          x
        }
        b = q.binding
        res << b.source_location[1] - l0
        # What the Binding evaluates since does not move it, and a copy
        # is at the same place.
        b.eval("y = 1")
        b.local_variable_set(:z, 2)
        res << b.source_location[1] - l0 << b.dup.source_location[1] - l0
        res << (b.source_location[0] == __FILE__)
        # A Proc of a method has its method's place.
        def meth
          1
        end
        res << method(:meth).to_proc.binding.source_location[1] - l0
        res << (:sym.to_proc.binding rescue $!.message)
        # A Proc of a block of `define_method`, and one made in a block.
        o = Class.new { define_method(:dm) { |&b|
          b.binding } }.new
        res << o.dm { }.source_location[1] - l0
        res << [1].map { |x| proc {
          x }.binding }[0].source_location[1] - l0
        res
        "##,
    );
}

/// `send` / `__send__` have no frame in CRuby, so a `binding` reached
/// through them is at the line of the `send`, as one called by name.
#[test]
fn source_location_of_binding_through_send() {
    run_test(
        r##"
        def sent
          x = 1
          send(:binding)
        end
        def sent2 = __send__(:binding)
        def sent3
          1
          send(:send, :binding)
        end
        def sent4
          y = 1
          send(
            :binding)
        end
        def sent5 = [1].map { send(:binding) }[0]
        def plain
          x = 1
          binding
        end
        def refused
          method(:binding).call
        rescue RuntimeError => e
          e.message
        end
        l0 = __LINE__
        [
          sent.source_location[1] - l0, sent2.source_location[1] - l0, sent3.source_location[1] - l0,
          sent4.source_location[1] - l0, sent5.source_location[1] - l0, plain.source_location[1] - l0,
          sent.local_variables, sent4.local_variable_get(:y), refused,
          (public_send(:binding) rescue $!.class),
        ]
        "##,
    );
}

/// The binary's standard output and exit status for *script*.
fn run_script(script: &str) -> (String, Option<i32>) {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["--disable=gems", "-e", script])
        .output()
        .expect("spawn monoruby");
    (
        String::from_utf8_lossy(&out.stdout).into_owned(),
        out.status.code(),
    )
}

/// `$!` in an `at_exit` handler, an `END` block and an EXIT trap is the
/// exception the program is ending with, the SystemExit of `exit` and
/// `abort` included: a library tells a failing exit from a clean one by
/// `$!.status`. The expectations are CRuby 4.0.9's output.
#[test]
fn errinfo_in_at_exit_after_exit() {
    let cases: &[(&str, &str, i32)] = &[
        ("at_exit { p $! }; exit 3", "#<SystemExit: exit>\n", 3),
        (
            "at_exit { p $!, $!.status, $!.success? }; exit",
            "#<SystemExit: exit>\n0\ntrue\n",
            0,
        ),
        (
            "at_exit { p $!, $!.status }; $stderr.reopen(IO::NULL); abort 'msg'",
            "#<SystemExit: msg>\n1\n",
            1,
        ),
        (
            "at_exit { p $! }; Thread.main.kill",
            "#<SystemExit: exit>\n",
            0,
        ),
        ("END { p $! }; exit false", "#<SystemExit: exit>\n", 1),
        ("at_exit { p $! }; 1", "nil\n", 0),
        (
            "at_exit { p $! }; raise SystemExit.new(6, 'bye')",
            "#<SystemExit: bye>\n",
            6,
        ),
        (
            "trap('EXIT') { p [:trap, $!] }; at_exit { p $! }; exit 2",
            "[:trap, #<SystemExit: exit>]\n#<SystemExit: exit>\n",
            2,
        ),
        (
            "at_exit { p $! }; trap('TERM', 'EXIT'); Process.kill('TERM', $$); sleep 1",
            "#<SystemExit: exit>\n",
            0,
        ),
        // The one the program raised itself, with its backtrace and cause.
        (
            "at_exit { p $!.equal?($e) }; begin; exit 5; rescue SystemExit => e; $e = e; raise; end",
            "true\n",
            5,
        ),
        (
            "at_exit { p $!, $!.cause }; begin; raise 'a'; rescue; exit 4; end",
            "#<SystemExit: exit>\n#<RuntimeError: a>\n",
            4,
        ),
        (
            "at_exit { p $!.backtrace }; def f = exit(1); f",
            "[\"-e:1:in 'Kernel#exit'\", \"-e:1:in 'Object#f'\", \"-e:1:in '<main>'\"]\n",
            1,
        ),
        (
            "at_exit { p $! }; Thread.new { exit 9 }.join",
            "#<SystemExit: exit>\n",
            9,
        ),
        (
            "at_exit { p $! }; Fiber.new { exit 2 }.resume",
            "#<SystemExit: exit>\n",
            2,
        ),
        // An `exit` in a handler is `$!` for the handlers after it, a
        // rescued one is not.
        (
            "at_exit { p $!.status }; at_exit { p $!.status; exit 7 }; exit 3",
            "3\n7\n",
            7,
        ),
        (
            "at_exit { p $! }; at_exit { exit 5 }; 1",
            "#<SystemExit: exit>\n",
            5,
        ),
        (
            "at_exit { p $!.status }; at_exit { begin; exit 7; rescue SystemExit; end }; exit 3",
            "3\n",
            3,
        ),
        // After an EXIT trap that raised, the handlers see no `$!`.
        (
            "at_exit { p $! }; trap('EXIT') { exit 8 }; exit 2",
            "nil\n",
            8,
        ),
        // The finalizers do not see it.
        (
            "ObjectSpace.define_finalizer(Object.new, proc { p [:fin, $!] }); exit 3",
            "[:fin, nil]\n",
            3,
        ),
        // A forked child ends the same way.
        (
            "at_exit { p $! }; fork { exit 2 }; Process.wait; p $?.exitstatus",
            "#<SystemExit: exit>\n2\nnil\n",
            0,
        ),
    ];
    for (script, stdout, status) in cases {
        let (out, code) = run_script(script);
        assert_eq!((out.as_str(), code), (*stdout, Some(*status)), "{script}");
    }
}
