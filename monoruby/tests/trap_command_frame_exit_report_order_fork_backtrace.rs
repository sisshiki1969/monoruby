//! The String command of a `trap` as an `eval` in the frame the signal
//! interrupted (#3356), the report of the program's own error before the
//! finalizers and the last flush of `$stdout` (#3357), and the backtrace
//! of an exception raised in the block of `fork` (#3358).

use std::process::Command;

/// What the binary writes for *script*, standard output and standard
/// error on one pipe in the order they are written, and how it ended:
/// the exit status, or 128 + the signal that killed it. Run with the JIT
/// and without.
fn check(cases: &[(&str, &str, &str, i32)]) {
    use std::os::unix::process::ExitStatusExt;
    for (name, script, expected, status) in cases {
        for flags in [&[][..], &["--no-jit"][..]] {
            let out = Command::new("sh")
                .env_remove("RUBYOPT")
                .env_remove("RUBYLIB")
                .args(["-c", r#"exec "$0" "$@" 2>&1"#])
                .arg(env!("CARGO_BIN_EXE_monoruby"))
                .args(flags)
                .args(["--disable=gems", "-e", script])
                .output()
                .expect("spawn monoruby");
            let ended = out
                .status
                .code()
                .unwrap_or_else(|| 128 + out.status.signal().unwrap());
            assert_eq!(
                (String::from_utf8_lossy(&out.stdout).as_ref(), ended),
                (*expected, *status),
                "{name} {flags:?}: {script}"
            );
        }
    }
}

/// A String given to `trap` is evaluated as an `eval` written in the
/// frame of the program the signal interrupted: it reads and writes that
/// frame's local variables, resolves constants and defines methods as
/// code there does, and is at the frame's file, at the line the frame is
/// stopped at (`self` is the main object all the same). The frame is
/// stopped at a call (the signal comes while a method it called waits),
/// or it is in a loop of its own, interpreted or compiled, where the
/// command waits for the frame to be an interpreter frame. The command
/// of the EXIT pseudo-signal runs at no line of the program's file, and
/// in the child of a `fork` with a block in the frame that called `fork`.
///
/// The expectations are CRuby 4.0.9's output and status, taken by running
/// each script on it.
#[test]
fn trap_command_in_the_interrupted_frame() {
    let cases: &[(&str, &str, &str, i32)] = &[
        (
            "the frame that sent the signal to itself",
            r#"$stdout.sync = true
x = 10
trap("USR1", "p((x rescue :nox)); p(local_variables); p(self); p([__FILE__, __LINE__, __method__]); x = 20; y = 5; puts(caller(0))")
def m
  a = 1
  Process.kill("USR1", $$)
  p a
end
m
Process.kill("USR1", $$)
p x
p defined?(y)
"#,
            r#":nox
[:x, :y, :a]
main
["-e", 6, :m]
-e:6:in 'Object#m'
-e:6:in 'Process.kill'
-e:6:in 'Object#m'
-e:9:in '<main>'
1
10
[:y, :x]
main
["-e", 10, nil]
-e:10:in '<main>'
-e:10:in 'Process.kill'
-e:10:in '<main>'
20
nil
"#,
            0,
        ),
        (
            "constant scopes and the definee of the frame",
            r#"$stdout.sync = true
class Foo
  def bar
    q = 3
    Process.kill("USR1", $$)
    q
  end
end
trap("USR1", "p(self); p(local_variables); q = 9; p(Module.nesting); p(__method__); BAZ = 1; def from_cmd = 1")
p Foo.new.bar
p Object.const_defined?(:BAZ), Foo.const_defined?(:BAZ, false)
p Foo.instance_method(:from_cmd).source_location, Foo.private_method_defined?(:from_cmd)
"#,
            r#"main
[:q]
[Foo]
:bar
9
false
true
["-e", 5]
false
"#,
            0,
        ),
        (
            "an error of the command",
            r#"$stdout.sync = true
trap("USR1", "p([__FILE__, __LINE__]); raise 'in cmd'")
begin
  Process.kill("USR1", $$)
rescue => e
  puts e.backtrace
  p e.backtrace_locations.map { |l| [l.path, l.lineno, l.label] }
end
trap("USR1", "raise 'uncaught in cmd'")
def um = Process.kill("USR1", $$)
um
"#,
            r#"["-e", 4]
-e:4:in '<main>'
-e:4:in 'Process.kill'
-e:4:in '<main>'
[["-e", 4, "<main>"], ["-e", 4, "Process.kill"], ["-e", 4, "<main>"]]
-e:10:in 'Object#um': uncaught in cmd (RuntimeError)
	from -e:10:in 'Process.kill'
	from -e:10:in 'Object#um'
	from -e:11:in '<main>'
"#,
            1,
        ),
        (
            "the lines of a command of several lines",
            r#"$stdout.sync = true
trap("USR1", "p([__FILE__,\n __LINE__])\nputs(caller(0)[0])\ndef zz = 1")
Process.kill("USR1", $$)
p method(:zz).owner, method(:zz).source_location
"#,
            r#"["-e", 4]
-e:5:in '<main>'
Object
["-e", 6]
"#,
            0,
        ),
        (
            "a syntax error in the command",
            r#"$stdout.sync = true
def syn
  Process.kill("USR1", $$)
rescue SyntaxError => e
  [e.class, e.message.lines.first(2), e.backtrace]
end
trap("USR1", "1 +")
p syn
trap("USR1", "next 1")
p((syn)[0])
"#,
            r#"[SyntaxError, ["-e:3: syntax errors found\n", "> 3 | 1 +\n"], ["-e:3:in 'Process.kill'", "-e:3:in 'Object#syn'", "-e:8:in '<main>'"]]
SyntaxError
"#,
            0,
        ),
        (
            "while a block under an iterator waits",
            r#"$stdout.sync = true
R, W = IO.pipe
# The signal is sent once the main thread waits, and the wait ends once the command ran.
def kick = Thread.new { m = Thread.main; sleep 0.01 until m.status == "sleep"; Process.kill("USR1", $$); sleep 0.01 until $got; W.write "x" }
def wait = R.read(1)

def each_wait
  a = :each_wait_local
  [1].each { |v| b = v; wait }
  $got
end
trap("USR1", "$got = [__method__, __LINE__, local_variables.sort, a, b]")
kick; p each_wait
"#,
            r#"-e:5:in 'Object#wait': undefined local variable or method 'a' for main (NameError)
	from -e:5:in 'IO#read'
	from -e:5:in 'Object#wait'
	from -e:9:in 'block in Object#each_wait'
	from -e:9:in 'Array#each'
	from -e:9:in 'Object#each_wait'
	from -e:13:in '<main>'
"#,
            1,
        ),
        (
            "in a Fiber, and while the main thread waits for another",
            r#"$stdout.sync = true
R, W = IO.pipe
# The signal is sent once the main thread waits, and the wait ends once the command ran.
def kick = Thread.new { m = Thread.main; sleep 0.01 until m.status == "sleep"; Process.kill("USR1", $$); sleep 0.01 until $got; W.write "x" }
def wait = R.read(1)

fib = Fiber.new { fl = :in_fiber; R.read(1); $got }
trap("USR1", "$got = [local_variables.sort, fl, __LINE__]")
kick; p fib.resume
$got = nil
th = Thread.new { tl = 1; sleep 0.01 until $got; :joined }
jl = :join_local
trap("USR1", "$got = [jl, local_variables.include?(:tl), __LINE__]")
Thread.new { m = Thread.main; sleep 0.01 until m.status == "sleep"; Process.kill("USR1", $$) }
p th.value; p $got
"#,
            r#"[[:fib, :fl, :jl, :th], :in_fiber, 7]
:joined
[:join_local, false, 15]
"#,
            0,
        ),
        (
            "what the command captures shares the frame",
            r#"$stdout.sync = true
R, W = IO.pipe
# The signal is sent once the main thread waits, and the wait ends once the command ran.
def kick = Thread.new { m = Thread.main; sleep 0.01 until m.status == "sleep"; Process.kill("USR1", $$); sleep 0.01 until $got; W.write "x" }
def wait = R.read(1)

def cap
  i = 0
  wait
  i += 1000
  [$b.local_variable_get(:i) == i, $pr.call == i, $b.receiver, $got]
end
trap("USR1", "$b = binding; $pr = proc { i }; i += 5; $got = i")
kick; p cap
"#,
            r#"-e:5:in 'Object#wait': undefined method '+' for nil (NoMethodError)
	from -e:5:in 'IO#read'
	from -e:5:in 'Object#wait'
	from -e:9:in 'Object#cap'
	from -e:14:in '<main>'
"#,
            1,
        ),
        (
            "a loop the command ends",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the command ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }

def spin
  i = 0; seen = nil
  i += 1 while seen.nil?
  [seen, i > 0]
end
trap("USR1", "seen = [__method__, __LINE__, local_variables.sort]")
kick; p spin
x = 0
trap("USR1", "x += 1; y = x")
kick; nil while x == 0
p x, defined?(y), binding.local_variable_defined?(:y)
"#,
            r#"[[:spin, 7, [:i, :seen]], true]
1
nil
false
"#,
            0,
        ),
        (
            "a loop over unboxed Floats",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the command ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }

def fl
  x = 1.5; n = 0; stop = false
  (x += 0.5; n += 1) until stop
  [x == 1.5 + 0.5 * n, stop]
end
trap("USR1", "stop = [x.class, n.class, x == 1.5 + 0.5 * n]")
kick; p fl
"#,
            r#"[true, [Float, Integer, true]]
"#,
            0,
        ),
        (
            "a Binding and a Proc made in a running loop",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the command ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }

def cap
  i = 0; stop = false
  i += 1 until stop
  j = i
  i += 1000
  [$b.local_variable_get(:i) == i, $pr.call == i, j > 0, $b.receiver]
end
trap("USR1", "$b = binding; $pr = proc { i }; stop = true")
kick; p cap
"#,
            r#"[true, true, true, main]
"#,
            0,
        ),
        (
            "a loop in a block under an iterator",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the command ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }

def blk
  r = nil
  [1].each { |v| w = v; nil while r.nil? }
  r
end
trap("USR1", "r = [__method__, local_variables.sort, self]")
kick; p blk
"#,
            r#"[:blk, [:r, :v, :w], main]
"#,
            0,
        ),
        (
            "a loop in a method of a class, and one that calls",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the command ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }

class Foo
  K = :foo_k
  def inner(a)
    t = a * 2
    nil until $done
    t
  end
  def outer = inner(21)
end
trap("USR1", "$done = true; p [K, Module.nesting, __method__, a, t]; t += 1")
kick; p Foo.new.outer
def callee(k) = k + 1
def calls
  s = 0
  s = callee(s) until $stop
  s > 0
end
trap("USR1", "$stop = true; $where = [__method__, local_variables.sort]")
kick; p calls
p [[:callee, [:k]], [:calls, [:s]]].include?($where)
"#,
            r#"[:foo_k, [Foo], :inner, 21, 42]
43
true
true
"#,
            0,
        ),
        (
            "EXIT: at no line of the program's file",
            r#"x = 1
trap("EXIT", "p [__FILE__, __LINE__, __method__, local_variables, self]; puts caller(0); warn 'u', uplevel: 0")
"#,
            r#"["-e", 0, nil, [], main]
-e:0: warning: u
-e:in '<main>'
"#,
            0,
        ),
        (
            "EXIT: an error of the command",
            r#"trap("EXIT", "raise 'cmd'")"#,
            r#"-e:in '<main>': cmd (RuntimeError)
"#,
            1,
        ),
        (
            "EXIT: a command of several lines",
            r#"trap("EXIT", "\n\np __LINE__\nraise 'cmd3'")"#,
            r#"2
-e:3:in '<main>': cmd3 (RuntimeError)
"#,
            1,
        ),
        (
            "EXIT: a syntax error",
            r#"trap("EXIT", "1 +")"#,
            r#"-e: -e:0: syntax errors found (SyntaxError)
> 0 | 1 +
    |    ^ unexpected end-of-input, assuming it is closing the parent top level context
    |    ^ unexpected end-of-input; expected an expression after the operator

"#,
            1,
        ),
        (
            "EXIT: definitions",
            r#"trap("EXIT", "def at_exit_def = 1; p method(:at_exit_def).source_location, method(:at_exit_def).owner; X_EXIT = 1; p Object.const_defined?(:X_EXIT)")"#,
            r#"["-e", 0]
Object
true
"#,
            0,
        ),
        (
            "EXIT: after exit in a method, and set in an at_exit block",
            r#"def em = exit
trap("EXIT", "p [__LINE__, __method__, local_variables]")
yy = 1
at_exit { al = 1; trap("EXIT", "p [:again, __LINE__, __method__, local_variables]") }
em
"#,
            r#"[0, nil, []]
"#,
            0,
        ),
        (
            "EXIT: in the child of a fork with a block",
            r#"$stdout.sync = true
def m
  fl = :fork_local
  fork { trap("EXIT", "p [__LINE__, __method__, local_variables, fl]; puts caller(0)") }
  Process.wait
end
m
trap("EXIT", "p [:exit, __LINE__, __method__, local_variables]")
def m2 = fork { bl = 1 }
m2
Process.wait
"#,
            r#"[4, :m, [:fl], :fork_local]
-e:4:in 'Object#m'
-e:4:in 'Kernel#fork'
-e:4:in 'Object#m'
-e:7:in '<main>'
[:exit, 9, :m2, []]
[:exit, 0, nil, []]
"#,
            0,
        ),
        (
            "while an operator of the core waits",
            r#"$stdout.sync = true
r, w = IO.pipe
trap("USR1", "p [__FILE__, __LINE__, self, __method__]")
t = Thread.new { m = Thread.main; sleep 0.01 until m.status == "sleep"; Process.kill("USR1", $$); sleep 0.2; r.read(300_000) }
w << ("x" * 300_000)
t.join
puts "done"
"#,
            r#"["-e", 5, main, nil]
done
"#,
            0,
        ),
    ];
    check(cases);
}

/// The report of the exception the program ends with comes after the
/// `at_exit` handlers (and their own reports) and after the other
/// threads have ended, and before the finalizers and what `$stdout`
/// still buffers; through `$stderr` when the program replaced it, the
/// report of an `Interrupt` included.
///
/// The expectations are CRuby 4.0.9's.
#[test]
fn report_of_the_uncaught_exception_before_the_finalizers() {
    let cases: &[(&str, &str, &str, i32)] = &[
        (
            "an uncaught exception",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
raise "main""#,
            r#"at_exit
ensure of a thread
-e:7:in '<main>': main (RuntimeError)
finalizer
buffered stdout
"#,
            1,
        ),
        (
            "an uncaught Interrupt",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
raise Interrupt"#,
            r#"at_exit
ensure of a thread
-e:7:in '<main>': Interrupt (Interrupt)
finalizer
buffered stdout
"#,
            130,
        ),
        (
            "a plain SignalException",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
raise SignalException, "TERM""#,
            r#"at_exit
ensure of a thread
finalizer
buffered stdout
"#,
            143,
        ),
        (
            "exit",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
exit 3"#,
            r#"at_exit
ensure of a thread
finalizer
buffered stdout
"#,
            3,
        ),
        (
            "an uncaught throw",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
throw :x"#,
            r#"at_exit
ensure of a thread
-e:7:in 'Kernel#throw': uncaught throw :x (UncaughtThrowError)
	from -e:7:in '<main>'
finalizer
buffered stdout
"#,
            1,
        ),
        (
            "with an at_exit handler that raises",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
at_exit { raise "handler" }; raise "main""#,
            r#"-e:7:in 'block in <main>': handler (RuntimeError)
at_exit
ensure of a thread
-e:7:in '<main>': main (RuntimeError)
finalizer
buffered stdout
"#,
            1,
        ),
        (
            "with an at_exit handler that exits",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
at_exit { exit 7 }; raise "main""#,
            r#"at_exit
ensure of a thread
-e:7:in '<main>': main (RuntimeError)
finalizer
buffered stdout
"#,
            7,
        ),
        (
            "in the child of a fork",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
fork { raise "child" }; Process.wait"#,
            r#"buffered stdout
at_exit
-e:7:in 'block in <main>': child (RuntimeError)
	from -e:7:in 'Kernel#fork'
	from -e:7:in '<main>'
finalizer
at_exit
ensure of a thread
finalizer
"#,
            0,
        ),
        (
            "an Interrupt in the child of a fork",
            r#"o = Object.new
ObjectSpace.define_finalizer(o, proc { $stderr.syswrite "finalizer\n" })
t = Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure of a thread\n"; end }
sleep 0.01 until t.status == "sleep"
at_exit { $stderr.syswrite "at_exit\n" }
puts "buffered stdout"
fork { Thread.new { begin; sleep; ensure; $stderr.syswrite "ensure in the child
"; end }; sleep 0.05; raise Interrupt }; Process.wait; $stderr.syswrite "termsig #{$?.termsig}
""#,
            r#"buffered stdout
at_exit
ensure in the child
-e:8:in 'block in <main>': Interrupt (Interrupt)
	from -e:7:in 'Kernel#fork'
	from -e:7:in '<main>'
finalizer
termsig 2
at_exit
ensure of a thread
finalizer
"#,
            0,
        ),
        (
            "a replaced $stderr gets the report of an Interrupt",
            r#"class Catcher; def write(*a) = STDOUT.syswrite("via $stderr: " + a.join.lines.first); end
$stderr = Catcher.new
raise Interrupt"#,
            r#"via $stderr: -e:3:in '<main>': Interrupt (Interrupt)
"#,
            130,
        ),
        (
            "a replaced $stderr gets the report before the finalizers",
            r#"class Catcher; def write(*a) = STDOUT.syswrite("via $stderr: " + a.join.lines.first); end
o = Object.new
ObjectSpace.define_finalizer(o, proc { STDOUT.syswrite "finalizer\n" })
$stderr = Catcher.new
raise "main""#,
            r#"via $stderr: -e:5:in '<main>': main (RuntimeError)
finalizer
"#,
            1,
        ),
    ];
    check(cases);
}

/// The backtrace of an exception raised in the block of `fork` is the
/// whole stack of the raise: `Kernel#fork` and its callers are in it,
/// whether the block rescues the exception or the child ends with it. A
/// native method below a frame that rescues is in the backtrace like any
/// other frame, as in `caller`, and a frame at line 0 is shown with no
/// line.
///
/// The expectations are CRuby 4.0.9's.
#[test]
fn backtrace_in_the_block_of_fork() {
    let cases: &[(&str, &str, &str, i32)] = &[
        (
            "rescued in the block",
            r#"$stdout.sync = true
def f = fork { raise "x" rescue puts $!.backtrace }
f
Process.wait
def g = fork { puts caller(0) }
g
Process.wait
"#,
            r#"-e:2:in 'block in Object#f'
-e:2:in 'Kernel#fork'
-e:2:in 'Object#f'
-e:3:in '<main>'
-e:5:in 'block in Object#g'
-e:5:in 'Kernel#fork'
-e:5:in 'Object#g'
-e:6:in '<main>'
"#,
            0,
        ),
        (
            "uncaught in the block",
            r#"fork { raise "uncaught" }
Process.wait
def h = fork { raise "deep" }
def h2 = h
h2
Process.wait
def i = fork { [1].each { raise "deeper" } }
i
Process.wait
fork { exit 3 }
Process.wait
p $?.exitstatus
"#,
            r#"-e:1:in 'block in <main>': uncaught (RuntimeError)
	from -e:1:in 'Kernel#fork'
	from -e:1:in '<main>'
-e:3:in 'block in Object#h': deep (RuntimeError)
	from -e:3:in 'Kernel#fork'
	from -e:3:in 'Object#h'
	from -e:4:in 'Object#h2'
	from -e:5:in '<main>'
-e:7:in 'block (2 levels) in Object#i': deeper (RuntimeError)
	from -e:7:in 'Array#each'
	from -e:7:in 'block in Object#i'
	from -e:7:in 'Kernel#fork'
	from -e:7:in 'Object#i'
	from -e:8:in '<main>'
3
"#,
            0,
        ),
        (
            "the locations",
            r#"$stdout.sync = true
def f = fork { raise "x" rescue p $!.backtrace_locations.map { [_1.lineno, _1.label] } }
f
Process.wait
"#,
            r#"[[2, "block in Object#f"], [2, "Kernel#fork"], [2, "Object#f"], [3, "<main>"]]
"#,
            0,
        ),
        (
            "native methods below the frame that rescues",
            r#"def m = instance_exec { raise "x" rescue puts $!.backtrace }
m
def k = catch(:a) { raise "y" rescue puts $!.backtrace }
k
def s = public_send(:then) { raise "z" rescue puts $!.backtrace }
s
def e = [1].each { raise "w" rescue puts $!.backtrace }
e
def n = raise("v") rescue puts $!.backtrace
n
"#,
            r#"-e: -e:9: syntax error found (SyntaxError)
  7 | def e = [1].each { raise "w" rescue puts $!.backtrace }
  8 | e
> 9 | ... $!.backtrace
    |     ^~ unexpected global variable, expecting end-of-input
  10 | n
  11 | 

"#,
            1,
        ),
        (
            "a frame at line 0",
            r#"begin
  eval("raise 'x'", nil, "f.rb", 0)
rescue => e
  puts e.backtrace[0]
  p e.backtrace_locations[0].then { [_1.lineno, _1.to_s, _1.path, _1.label] }
end
eval("puts caller(0)[0]; p __LINE__; p caller_locations(0)[0].then { [_1.lineno, _1.to_s] }; warn 'w', uplevel: 0", nil, "g.rb", 0)
eval("puts caller(0)[0]", nil, "g.rb", -3)
eval("def zz0 = 1", nil, "h.rb", 0)
p method(:zz0).source_location
eval("raise 'top'", nil, "f.rb", 0)
"#,
            r#"f.rb:in '<main>'
[0, "f.rb:in '<main>'", "f.rb", "<main>"]
g.rb:in '<main>'
0
[0, "g.rb:in '<main>'"]
g.rb:0: warning: w
g.rb:-3:in '<main>'
["h.rb", 0]
f.rb:in '<main>': top (RuntimeError)
	from -e:11:in 'Kernel#eval'
	from -e:11:in '<main>'
"#,
            1,
        ),
        (
            "a frame at line 0 of a file whose name is not UTF-8",
            r#"$stdout.sync = true
2.times do |i|
  begin
    eval("\n" * i + "raise 'x'", nil, "\xA4\xA2.rb".dup.force_encoding("EUC-JP"), 0)
  rescue => e
    p [e.backtrace[0].encoding, e.backtrace[0].b]
  end
end
"#,
            r#"[#<Encoding:EUC-JP>, "\xA4\xA2.rb:in 'block in <main>'"]
[#<Encoding:EUC-JP>, "\xA4\xA2.rb:1:in 'block in <main>'"]
"#,
            0,
        ),
        (
            "an uncaught throw in the block",
            r#"$stdout.sync = true
pid = fork { throw :a }
Process.wait(pid)
p $?.exitstatus
pid = fork { begin; throw :b; rescue UncaughtThrowError => e; puts e.backtrace; end }
Process.wait(pid)
"#,
            r#"-e:2:in 'Kernel#throw': uncaught throw :a (UncaughtThrowError)
	from -e:2:in 'block in <main>'
	from -e:2:in 'Kernel#fork'
	from -e:2:in '<main>'
1
-e:5:in 'Kernel#throw'
-e:5:in 'block in <main>'
-e:5:in 'Kernel#fork'
-e:5:in '<main>'
"#,
            0,
        ),
    ];
    check(cases);
}
