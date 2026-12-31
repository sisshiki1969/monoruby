//! The backtrace of an exception that leaves the Fiber or the Thread it
//! was raised in, and the frames at the root of such a stack (#3360); the
//! frame a signal handler, the String command of a `trap` or a finalizer
//! interrupts, at the line it is stopped at (#3361); the frame of
//! `Thread#raise` and `Fiber#raise` (#3364).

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

/// An exception that leaves a Fiber or a Thread has the backtrace of
/// that stack and nothing of the code that resumed or joined it, however
/// often it is rescued and raised again on the way. The C frames at the
/// root of such a stack (`Enumerator#each` under the block of an
/// Enumerator that `next` iterates, `Kernel#sleep` as the whole body of a
/// Thread) are shown at the program's name, `$0` as it is when the line
/// is made, at no line, and their Locations have no path. The
/// functions of the core that are no method (the body of a
/// `Symbol#to_proc` or `Method#to_proc` Proc) have no frame. `next`
/// iterates by calling `each` on the Enumerator, so what a subclass or a
/// singleton defines as `each` is what it iterates. `Thread#raise` and
/// `Fiber#raise` are frames like any C function's when they raise in
/// their caller's own context.
///
/// The expectations are CRuby 4.0.9's output and status, taken by running
/// each script on it.
#[test]
fn backtrace_of_a_fiber_and_a_thread() {
    let cases: &[(&str, &str, &str, i32)] = &[
        (
            "an exception that leaves a Fiber",
            r#"$stdout.sync = true
def resumer(f) = f.resume
f = Fiber.new do
  [1].each { raise "in fiber" }
end
begin
  resumer(f)
rescue => e
  puts e.backtrace
  p e.backtrace_locations.map { [it.lineno, it.label] }
end
"#,
            r#"-e:4:in 'block (2 levels) in <main>'
-e:4:in 'Array#each'
-e:4:in 'block in <main>'
[[4, "block (2 levels) in <main>"], [4, "Array#each"], [4, "block in <main>"]]
"#,
            0,
        ),
        (
            "a Fiber resumed by a Fiber",
            r#"$stdout.sync = true
inner = Fiber.new { raise "inner" }
outer = Fiber.new do
  x = 1
  inner.resume
end
begin
  outer.resume
rescue => e
  puts e.backtrace
end
"#,
            r#"-e:2:in 'block in <main>'
"#,
            0,
        ),
        (
            "the outer Fiber rescues and raises again",
            r#"$stdout.sync = true
inner = Fiber.new { raise "inner" }
outer = Fiber.new do
  begin
    inner.resume
  rescue => e
    puts e.backtrace
    puts "--"
    raise
  end
end
begin
  outer.resume
rescue => e
  puts e.backtrace
  puts "--"
  begin
    raise e
  rescue => e2
    puts e2.backtrace
  end
end
"#,
            r#"-e:2:in 'block in <main>'
--
-e:2:in 'block in <main>'
--
-e:2:in 'block in <main>'
"#,
            0,
        ),
        (
            "a Fiber made of a Method",
            r#"$stdout.sync = true
def body = raise("from a method")
begin
  Fiber.new(&method(:body)).resume
rescue => e
  puts e.backtrace
end
def gen(x) = Fiber.yield(caller(0))
puts Fiber.new(&method(:gen)).resume(1)
"#,
            r#"-e:2:in 'Object#body'
-e:8:in 'Object#gen'
"#,
            0,
        ),
        (
            "a new exception after one that left a Fiber",
            r#"$stdout.sync = true
f = Fiber.new { raise "first" }
def again = raise("second")
begin
  f.resume
rescue => e
  begin
    again
  rescue => e2
    puts e2.backtrace
    puts e2.cause.backtrace
  end
end
"#,
            r#"-e:3:in 'Object#again'
-e:8:in '<main>'
-e:2:in 'block in <main>'
"#,
            0,
        ),
        (
            "an exception object made in a Fiber and raised outside",
            r#"$stdout.sync = true
e = Fiber.new { RuntimeError.new("made") }.resume
p e.backtrace
def r(e) = raise(e)
begin
  r(e)
rescue => x
  puts x.backtrace
end
"#,
            r#"nil
-e:4:in 'Object#r'
-e:6:in '<main>'
"#,
            0,
        ),
        (
            "Fiber#raise",
            r#"$stdout.sync = true
f = Fiber.new do
  Fiber.yield
end
f.resume
begin
  f.raise("given")
rescue => e
  puts e.backtrace
end
"#,
            r#"-e:3:in 'Fiber.yield'
-e:3:in 'block in <main>'
"#,
            0,
        ),
        (
            "throw and exit out of a Fiber",
            r#"$stdout.sync = true
begin
  Fiber.new { throw :nobody }.resume
rescue UncaughtThrowError => e
  puts e.backtrace
end
p(catch(:here) { Fiber.new { throw :here, 5 }.resume } )rescue puts($!.class, $!.backtrace)
begin
  Fiber.new { [1].each { exit 3 } }.resume
rescue SystemExit => e
  puts e.backtrace
end
"#,
            r#"-e:3:in 'Kernel#throw'
-e:3:in 'block in <main>'
UncaughtThrowError
-e:7:in 'Kernel#throw'
-e:7:in 'block (2 levels) in <main>'
-e:9:in 'Kernel#exit'
-e:9:in 'block (2 levels) in <main>'
-e:9:in 'Array#each'
-e:9:in 'block in <main>'
"#,
            0,
        ),
        (
            "an uncaught exception out of a Fiber",
            r#"$stdout.sync = true
def run = Fiber.new { [1].each { raise "uncaught" } }.resume
run
"#,
            r#"-e:2:in 'block (2 levels) in Object#run': uncaught (RuntimeError)
	from -e:2:in 'Array#each'
	from -e:2:in 'block in Object#run'
"#,
            1,
        ),
        (
            "a Thread that ends by an exception",
            r#"$stdout.sync = true
Thread.report_on_exception = false
def body = raise("from a method")
t = Thread.new(&method(:body))
begin
  t.join
rescue => e
  puts e.backtrace
end
t = Thread.new { [1].each { raise "in a block" } }
def joiner(t) = t.value
2.times do
  begin
    joiner(t)
  rescue => e
    puts e.backtrace
    p e.backtrace_locations.map(&:lineno)
  end
end
"#,
            r#"-e:3:in 'Object#body'
-e:10:in 'block (2 levels) in <main>'
-e:10:in 'Array#each'
-e:10:in 'block in <main>'
[10, 10, 10]
-e:10:in 'block (2 levels) in <main>'
-e:10:in 'Array#each'
-e:10:in 'block in <main>'
[10, 10, 10]
"#,
            0,
        ),
        (
            "a Thread's report",
            r#"$stdout.sync = true
r, w = IO.pipe
err = $stderr.dup
$stderr.reopen(w)
t = Thread.new { Thread.current.name = "w"; [1].each { raise "reported" } }
(t.join rescue 1)
t = Thread.new { Fiber.new { raise "fiber in a thread" }.resume }
begin
  t.join
rescue => e
  puts e.backtrace
end
$stderr.reopen(err)
w.close
puts r.read.gsub(/0x\h+/, "0x")
"#,
            r#"-e:7:in 'block (2 levels) in <main>'
#<Thread:0x@w -e:5 run> terminated with exception (report_on_exception is true):
-e:5:in 'block (2 levels) in <main>': reported (RuntimeError)
	from -e:5:in 'Array#each'
	from -e:5:in 'block in <main>'
#<Thread:0x -e:7 run> terminated with exception (report_on_exception is true):
-e:7:in 'block (2 levels) in <main>': fiber in a thread (RuntimeError)
"#,
            0,
        ),
        (
            "Thread#raise and Fiber#raise in the caller's own context",
            r#"$stdout.sync = true
begin; Thread.current.raise("x"); rescue => e; puts e.backtrace; end
begin; Fiber.current.raise("y"); rescue => e; puts e.backtrace; end
g = Fiber.new { 1 }
begin
  g.raise(ArgumentError, "unborn")
rescue => e
  puts e.backtrace
end
g = Fiber.new { 1 }
g.resume
begin; g.raise("dead"); rescue => e; puts e.class, e.backtrace; end
begin; raise "z"; rescue => e; puts e.backtrace; end
begin; fail "z"; rescue => e; puts e.backtrace; end
begin; Kernel.raise "z"; rescue => e; puts e.backtrace; end
begin; Object.const_missing(:Zork); rescue NameError => e; puts e.backtrace; end
begin; foo_missing; rescue NameError => e; puts e.backtrace; end
begin; method_missing(:zz); rescue NameError => e; puts e.backtrace; end
begin; send(:raise, "s"); rescue => e; puts e.backtrace; end
t = Thread.new { sleep }
sleep 0.01 until t.status == "sleep"
t.report_on_exception = false
t.raise("to t")
begin; t.join; rescue => e; puts e.backtrace; end
"#,
            r#"-e:2:in 'Thread#raise'
-e:2:in '<main>'
-e:3:in 'Fiber#raise'
-e:3:in '<main>'
-e:6:in 'Fiber#raise'
-e:6:in '<main>'
FiberError
-e:12:in 'Fiber#raise'
-e:12:in '<main>'
-e:13:in '<main>'
-e:14:in '<main>'
-e:15:in '<main>'
-e:16:in '<main>'
-e:17:in '<main>'
-e:18:in '<main>'
-e:19:in '<main>'
-e:20:in 'Kernel#sleep'
-e:20:in 'block in <main>'
"#,
            0,
        ),
        (
            "external iteration of an Enumerator",
            r#"$stdout.sync = true
e = Enumerator.new do |y|
  y << 1
  puts caller(0)
  p caller_locations(0).map { [it.path, it.lineno, it.label, it.base_label] }
  raise "in the generator"
end
def take(e) = e.next
take(e)
begin
  take(e)
rescue => x
  puts x.backtrace
  p x.backtrace_locations.map { [it.path, it.lineno, it.label] }
end
"#,
            r#"-e:4:in 'block in <main>'
-e:in 'Enumerator::Generator#each'
-e:in 'Enumerator#each'
[["-e", 5, "block in <main>", "<main>"], [nil, 0, "Enumerator::Generator#each", "each"], [nil, 0, "Enumerator#each", "each"]]
-e:6:in 'block in <main>'
-e:in 'Enumerator::Generator#each'
-e:in 'Enumerator#each'
[["-e", 6, "block in <main>"], [nil, 0, "Enumerator::Generator#each"], [nil, 0, "Enumerator#each"]]
"#,
            0,
        ),
        (
            "external iteration of a method's Enumerator",
            r#"$stdout.sync = true
class Seq
  def each_one
    return to_enum(:each_one) unless block_given?
    yield 1
    raise "from each_one"
  end
end
e = Seq.new.each_one
e.next
begin
  e.next
rescue => x
  puts x.backtrace
end
e = [3, 4].each
p e.next
e = [3, 4].each_with_index
p e.next, e.peek
z = [1].each
z.next
begin
  z.next
rescue StopIteration => x
  puts x.backtrace
end
"#,
            r#"-e:6:in 'Seq#each_one'
-e:in 'Enumerator#each'
3
[3, 0]
[4, 1]
-e:23:in 'Enumerator#next'
-e:23:in '<main>'
"#,
            0,
        ),
        (
            "next calls the each of the Enumerator",
            r#"$stdout.sync = true
e = [1, 2].each
def e.each(&b)
  puts caller(0)
  b.call(:mine)
  super
end
p e.next, e.next, e.next
class Twice < Enumerator
  def each
    super { |x| yield x; yield x }
  end
end
t = Twice.new { |y| y << 1 << 2 }
p t.next, t.next, t.next, t.take(3), t.to_a
p t.size, t.rewind.next
o = Object.new
def o.each = yield(7)
p o.to_enum.next, o.to_enum.with_index.next
"#,
            r#"-e:4:in 'each'
:mine
1
2
1
1
2
[1, 1, 2]
[1, 1, 2, 2]
nil
1
7
[7, 0]
"#,
            0,
        ),
        (
            "an Enumerator's Fiber inside a Fiber",
            r#"$stdout.sync = true
e = Enumerator.new { |y| y << 1; raise "deep" }
f = Fiber.new do
  e.next
  e.next
end
begin
  f.resume
rescue => x
  puts x.backtrace
end
ext = [1, 2].each
p Fiber.new { [ext.next, ext.next] }.resume
p((ext.next rescue $!.class))
"#,
            r#"-e:2:in 'block in <main>'
-e:in 'Enumerator::Generator#each'
-e:in 'Enumerator#each'
[1, 2]
StopIteration
"#,
            0,
        ),
        (
            "blocks made of a Symbol and of a Method",
            r#"$stdout.sync = true
class Integer
  def boom = raise("boom #{self}")
end
begin
  [1].each(&:boom)
rescue => e
  puts e.backtrace
end
def show(x) = puts(caller(0))
[1].each(&method(:show))
pr = :boom.to_proc
begin
  pr.call(2)
rescue => e
  puts e.backtrace
end
"#,
            r#"-e:3:in 'Integer#boom'
-e:6:in 'Array#each'
-e:6:in '<main>'
-e:10:in 'Object#show'
-e:11:in 'Array#each'
-e:11:in '<main>'
-e:3:in 'Integer#boom'
-e:14:in '<main>'
"#,
            0,
        ),
        (
            "a Fiber's own backtrace and transfer",
            r#"$stdout.sync = true
f = Fiber.new do
  [1].each { Fiber.yield }
end
f.resume
puts f.backtrace
p f.backtrace_locations.map(&:lineno)
g = Fiber.new { raise "transferred" }
begin
  g.transfer
rescue => e
  puts e.backtrace
end
"#,
            r#"-e:3:in 'Fiber.yield'
-e:3:in 'block (2 levels) in <main>'
-e:3:in 'Array#each'
-e:3:in 'block in <main>'
[3, 3, 3, 3]
-e:8:in 'block in <main>'
"#,
            0,
        ),
        (
            "the file of a C frame at the root is the program's name",
            r#"$stdout.sync = true
lib = "/tmp/monoruby_root_frame_#{$$}.rb"
File.write(lib, <<~RUBY)
  $e = Enumerator.new { |y| raise "in lib" }
  def lib_fiber = Fiber.new { [1].each { raise "in lib fiber" } }
RUBY
load lib
File.delete(lib)
show = ->(e) { puts e.backtrace.map { it.sub(/_\d+\.rb/, ".rb") } }
begin
  $e.next
rescue => e
  show.(e)
  # The absolute path by its file name: /tmp is a symbolic link on macOS.
  p e.backtrace_locations.map { [it.path&.sub(/_\d+\.rb/, ".rb"), it.absolute_path&.then { |a| File.basename(a).sub(/_\d+\.rb/, ".rb") }, it.lineno, it.label] }
end
begin
  lib_fiber.resume
rescue => e
  show.(e)
end
$0 = "renamed"
begin
  $e.rewind
  $e.next
rescue => e
  show.(e)
end
$PROGRAM_NAME = "again"
begin
  $e.rewind
  $e.next
rescue => e
  show.(e)
end
"#,
            r#"/tmp/monoruby_root_frame.rb:1:in 'block in <top (required)>'
-e:in 'Enumerator::Generator#each'
-e:in 'Enumerator#each'
[["/tmp/monoruby_root_frame.rb", "monoruby_root_frame.rb", 1, "block in <top (required)>"], [nil, nil, 0, "Enumerator::Generator#each"], [nil, nil, 0, "Enumerator#each"]]
/tmp/monoruby_root_frame.rb:2:in 'block (2 levels) in Object#lib_fiber'
/tmp/monoruby_root_frame.rb:2:in 'Array#each'
/tmp/monoruby_root_frame.rb:2:in 'block in Object#lib_fiber'
/tmp/monoruby_root_frame.rb:1:in 'block in <top (required)>'
renamed:in 'Enumerator::Generator#each'
renamed:in 'Enumerator#each'
/tmp/monoruby_root_frame.rb:1:in 'block in <top (required)>'
again:in 'Enumerator::Generator#each'
again:in 'Enumerator#each'
"#,
            0,
        ),
        (
            "a stack with no Ruby frame at all",
            r#"$stdout.sync = true
t = Thread.new(&method(:sleep))
Thread.pass until t.status == "sleep"
puts t.backtrace
p t.backtrace_locations.map { [it.path, it.absolute_path, it.lineno, it.label, it.base_label, it.to_s] }
$0 = "renamed"
puts t.backtrace
p t.backtrace_locations.map(&:to_s)
t.kill
t.join
p t.backtrace, t.backtrace_locations
t = Thread.new { sleep }
Thread.pass until t.status == "sleep"
p t.backtrace_locations.map { [it.path, it.absolute_path, it.lineno, it.label, it.to_s] }
p t.backtrace_locations(1).map(&:to_s), t.backtrace_locations(0, 1).map(&:to_s), t.backtrace_locations(5)
t.kill
t.join
f = Fiber.new(&method(:raise))
begin
  f.resume("by a method")
rescue => e
  p e.backtrace, e.backtrace_locations
end
t = Thread.new(&method(:raise))
t.report_on_exception = false
begin
  t.join
rescue => e
  p e.backtrace, e.backtrace_locations
end
"#,
            r#"-e:in 'Kernel#sleep'
[[nil, nil, 0, "Kernel#sleep", "sleep", "-e:in 'Kernel#sleep'"]]
renamed:in 'Kernel#sleep'
["renamed:in 'Kernel#sleep'"]
nil
nil
[["-e", nil, 12, "Kernel#sleep", "-e:12:in 'Kernel#sleep'"], ["-e", nil, 12, "block in <main>", "-e:12:in 'block in <main>'"]]
["-e:12:in 'block in <main>'"]
["-e:12:in 'Kernel#sleep'"]
nil
[]
[]
[]
[]
"#,
            0,
        ),
        (
            "a program name that is not ASCII",
            r#"$stdout.sync = true
t = Thread.new(&method(:sleep))
Thread.pass until t.status == "sleep"
e = Enumerator.new { |y| raise "x" }
names = ["bin".b, "r\u3042", "r\u3042".b, "\xff\xfe".b, "\xff\xfe".dup.force_encoding("EUC-JP")]
names.each do |name|
  $0 = name
  b = t.backtrace
  p b.map(&:b), b.map(&:encoding), b.map(&:valid_encoding?)
  p t.backtrace_locations.map { [it.to_s.b, it.to_s.encoding, it.path, it.lineno] }
  begin
    e.rewind
    e.next
  rescue => ex
    root = ex.backtrace[1..]
    p root.map(&:b), root.map(&:encoding)
    p ex.backtrace_locations.map { [it.to_s.b, it.path, it.lineno] }
  end
end
t.kill
t.join
"#,
            r#"["bin:in 'Kernel#sleep'"]
[#<Encoding:BINARY (ASCII-8BIT)>]
[true]
[["bin:in 'Kernel#sleep'", #<Encoding:BINARY (ASCII-8BIT)>, nil, 0]]
["bin:in 'Enumerator::Generator#each'", "bin:in 'Enumerator#each'"]
[#<Encoding:BINARY (ASCII-8BIT)>, #<Encoding:BINARY (ASCII-8BIT)>]
[["-e:4:in 'block in <main>'", "-e", 4], ["bin:in 'Enumerator::Generator#each'", nil, 0], ["bin:in 'Enumerator#each'", nil, 0]]
["r\xE3\x81\x82:in 'Kernel#sleep'"]
[#<Encoding:UTF-8>]
[true]
[["r\xE3\x81\x82:in 'Kernel#sleep'", #<Encoding:UTF-8>, nil, 0]]
["r\xE3\x81\x82:in 'Enumerator::Generator#each'", "r\xE3\x81\x82:in 'Enumerator#each'"]
[#<Encoding:UTF-8>, #<Encoding:UTF-8>]
[["-e:4:in 'block in <main>'", "-e", 4], ["r\xE3\x81\x82:in 'Enumerator::Generator#each'", nil, 0], ["r\xE3\x81\x82:in 'Enumerator#each'", nil, 0]]
["r\xE3\x81\x82:in 'Kernel#sleep'"]
[#<Encoding:BINARY (ASCII-8BIT)>]
[true]
[["r\xE3\x81\x82:in 'Kernel#sleep'", #<Encoding:BINARY (ASCII-8BIT)>, nil, 0]]
["r\xE3\x81\x82:in 'Enumerator::Generator#each'", "r\xE3\x81\x82:in 'Enumerator#each'"]
[#<Encoding:BINARY (ASCII-8BIT)>, #<Encoding:BINARY (ASCII-8BIT)>]
[["-e:4:in 'block in <main>'", "-e", 4], ["r\xE3\x81\x82:in 'Enumerator::Generator#each'", nil, 0], ["r\xE3\x81\x82:in 'Enumerator#each'", nil, 0]]
["\xFF\xFE:in 'Kernel#sleep'"]
[#<Encoding:BINARY (ASCII-8BIT)>]
[true]
[["\xFF\xFE:in 'Kernel#sleep'", #<Encoding:BINARY (ASCII-8BIT)>, nil, 0]]
["\xFF\xFE:in 'Enumerator::Generator#each'", "\xFF\xFE:in 'Enumerator#each'"]
[#<Encoding:BINARY (ASCII-8BIT)>, #<Encoding:BINARY (ASCII-8BIT)>]
[["-e:4:in 'block in <main>'", "-e", 4], ["\xFF\xFE:in 'Enumerator::Generator#each'", nil, 0], ["\xFF\xFE:in 'Enumerator#each'", nil, 0]]
["\xFF\xFE:in 'Kernel#sleep'"]
[#<Encoding:EUC-JP>]
[false]
[["\xFF\xFE:in 'Kernel#sleep'", #<Encoding:EUC-JP>, nil, 0]]
["\xFF\xFE:in 'Enumerator::Generator#each'", "\xFF\xFE:in 'Enumerator#each'"]
[#<Encoding:EUC-JP>, #<Encoding:EUC-JP>]
[["-e:4:in 'block in <main>'", "-e", 4], ["\xFF\xFE:in 'Enumerator::Generator#each'", nil, 0], ["\xFF\xFE:in 'Enumerator#each'", nil, 0]]
"#,
            0,
        ),
    ];
    check(cases);
}

/// What a safepoint poll runs in place — a signal handler, the String
/// command of a `trap`, a finalizer — is called from the frame that
/// polls, at the poll: `caller` there shows that frame at the line of the
/// loop it is in, not at the line of its `def`, whether the frame is
/// interpreted or compiled. A loop's poll is at its condition (the last
/// line of `begin ... end until cond`). A Thread that waits at a poll of
/// its own shows the same line in the backtrace another Thread takes of
/// it.
///
/// The loops are of one line, or their bodies have no branch: CRuby
/// checks for a signal at every branch it takes, so which line of a body
/// with branches is interrupted depends on when the signal comes.
///
/// The expectations are CRuby 4.0.9's output and status, taken by running
/// each script on it.
#[test]
fn caller_of_what_a_poll_runs() {
    let cases: &[(&str, &str, &str, i32)] = &[
        (
            "caller in a handler: a method's loop",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the handler ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }
trap("USR1") { puts caller(0); p caller_locations(0).map { [it.lineno, it.label] }; $n = 1 }
def spin
  i = 0
  i += 1 until $n
  i
end
kick
spin
"#,
            r#"-e:4:in 'block in <main>'
-e:7:in 'Object#spin'
-e:11:in '<main>'
[[4, "block in <main>"], [7, "Object#spin"], [11, "<main>"]]
"#,
            0,
        ),
        (
            "caller in a handler: loops of the top level and of a block",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the handler ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }
trap("USR1") { puts caller(0); $n = 1 }
i = 0
kick
i += 1 until $n
$n = nil
kick
[1].each { |x| i += 1 until $n }
$n = nil
class K
  def go(i) = [1].each do |x|
    i += 1 until $n
  end
end
kick
K.new.go(0)
"#,
            r#"-e:4:in 'block in <main>'
-e:7:in '<main>'
-e:4:in 'block in <main>'
-e:10:in 'block in <main>'
-e:10:in 'Array#each'
-e:10:in '<main>'
-e:4:in 'block in <main>'
-e:14:in 'block in K#go'
-e:13:in 'Array#each'
-e:13:in 'K#go'
-e:18:in '<main>'
"#,
            0,
        ),
        (
            "caller in a handler: loops of several lines",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the handler ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }
trap("USR1") { puts caller(0)[1]; $n = 1 }
i = 0
kick
while $n.nil?
  i += 1
  j = 2
end
$n = nil; kick
begin
  i += 1
  j = 4
end until $n
$n = nil; kick
until $n
  i += 1
  j = 2
end
$n = nil; kick
begin
  i += 1
  j = 4
end while (j = 5;
  $n.nil?)
$n = nil; kick
i += 1 while (j = 5;
  $n.nil?)
"#,
            r#"-e:7:in '<main>'
-e:15:in '<main>'
-e:17:in '<main>'
-e:25:in '<main>'
-e:28:in '<main>'
"#,
            0,
        ),
        (
            "caller in a trap command",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the handler ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }
trap("USR1", "puts caller(0); p caller_locations(0).map(&:lineno); $n = 1")
i = 0
kick
i += 1 until $n
$n = nil
class K
  def go = [1].each { |x| x += 1 until $n }
end
kick
K.new.go
$n = nil
kick
sleep 1 until $n
"#,
            r#"-e:7:in '<main>'
-e:7:in '<main>'
[7, 7]
-e:10:in 'block in K#go'
-e:10:in 'block in K#go'
-e:10:in 'Array#each'
-e:10:in 'K#go'
-e:13:in '<main>'
[10, 10, 10, 10, 13]
-e:16:in '<main>'
-e:16:in 'Kernel#sleep'
-e:16:in '<main>'
[16, 16, 16]
"#,
            0,
        ),
        (
            "a handler that raises",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the handler ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }
trap("USR1") { raise "from the handler" }
def spin
  i = 0
  i += 1 while true
end
kick
begin
  spin
rescue => e
  puts e.backtrace
end
def post
  i = 0
  begin
    i += 1
  end until $n
end
kick
begin
  post
rescue => e
  puts e.backtrace
end
"#,
            r#"-e:4:in 'block in <main>'
-e:7:in 'Object#spin'
-e:11:in '<main>'
-e:4:in 'block in <main>'
-e:19:in 'Object#post'
-e:23:in '<main>'
"#,
            0,
        ),
        (
            "a handler while a method waits",
            r#"$stdout.sync = true
# The signal comes while the main thread runs a loop that only the handler ends.
def kick = Thread.new { sleep 0.05; Process.kill("USR1", $$) }
trap("USR1") { puts caller(0); $n = 1 }
def nap = sleep(5)
kick
nap
"#,
            r#"-e:4:in 'block in <main>'
-e:5:in 'Kernel#sleep'
-e:5:in 'Object#nap'
-e:7:in '<main>'
"#,
            0,
        ),
        (
            "a finalizer run at a loop's safepoint",
            r#"$stdout.sync = true
FIN = proc { |id| $bt ||= caller(0) }
def mk = ObjectSpace.define_finalizer(Object.new, FIN)
def spin
  i = 0
  (mk; i += 1) until $bt
end
spin
puts $bt.grep(/spin|<main>/)
"#,
            r#"-e:2:in 'block in <main>'
-e:6:in 'Object#spin'
-e:8:in '<main>'
"#,
            0,
        ),
        (
            "the backtrace of a Thread that runs a loop",
            r#"$stdout.sync = true
def spin
  i = 0
  $in = true
  i += 1 until $n
end
t = Thread.new { spin }
sleep 0.01 until $in
puts t.backtrace
p t.backtrace_locations.map(&:lineno)
$n = 1
t.join
u = Thread.new do
  j = 0
  $in2 = true
  begin
    j += 1
  end until $m
end
sleep 0.01 until $in2
puts u.backtrace
$m = 1
u.join
"#,
            r#"-e:5:in 'Object#spin'
-e:7:in 'block in <main>'
[5, 7]
-e:18:in 'block in <main>'
"#,
            0,
        ),
    ];
    check(cases);
}
