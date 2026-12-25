use crate::tests::*;

#[test]
fn error_receiver_attributes() {
    // `NameError#receiver` / `#name` for a private-constant access
    // expose the *defining* class and the constant symbol;
    // `FrozenError#receiver` is the frozen object; `NoMethodError`
    // inherits `#receiver`.
    run_test(
        r#"
            module RcvV
              class Base; PRIV = 1; private_constant :PRIV; end
              class Child < Base; end
            end
            begin
              RcvV::Child::PRIV
            rescue NameError => e
              [e.receiver.equal?(RcvV::Base), e.name]
            end
            "#,
    );
    run_test(
        r#"
            o = Object.new
            o.freeze
            begin
              def o.x; end
            rescue FrozenError => e
              [e.receiver.equal?(o), e.message.include?("can't modify frozen Object")]
            end
            "#,
    );
    run_test(
        r#"
            obj = Object.new
            begin; obj.nope_method; rescue NoMethodError => e; e.receiver.equal?(obj); end
            "#,
    );
}

#[test]
fn exception() {
    run_test_error(
        r##"
            raise StopIteration
        "##,
    );
    run_test_error(
        r##"
            raise StopIteration "woo"
        "##,
    );
    run_test_error(
        r##"
            raise StopIteration.new
        "##,
    );
    run_test_error(
        r##"
            raise StopIteration.new "woo"
        "##,
    );
}

#[test]
fn set_backtrace() {
    run_tests(&[
        r#"
            e = RuntimeError.new("test")
            e.set_backtrace(["foo.rb:1:in `bar'", "baz.rb:2:in `qux'"])
        "#,
        r#"
            e = RuntimeError.new("test")
            e.set_backtrace("foo.rb:1:in `bar'")
        "#,
        r#"
            e = RuntimeError.new("test")
            e.set_backtrace(nil)
        "#,
    ]);
}

#[test]
fn system_exit() {
    run_test(
        r#"
         SystemExit.new(15, "woo").status
        "#,
    );
}

#[test]
fn system_exit_initialize_dispatch() {
    run_test(
        r#"
            [
              [SystemExit.new.status, SystemExit.new.message],
              [SystemExit.new(0).status, SystemExit.new(0).message],
              [SystemExit.new(7).status, SystemExit.new(7).message],
              [SystemExit.new("msg").status, SystemExit.new("msg").message],
              [SystemExit.new(true).status, SystemExit.new(true).message],
              [SystemExit.new(false).status, SystemExit.new(false).message],
              [SystemExit.new(nil).status, SystemExit.new(nil).message],
              [SystemExit.new(3, "x").status, SystemExit.new(3, "x").message],
              [SystemExit.new(true, "y").status, SystemExit.new(true, "y").message],
              [SystemExit.new(2, nil).status, SystemExit.new(2, nil).message],
            ]
            "#,
    );
}

#[test]
fn system_exit_success_p() {
    run_test(
        r#"
            [
              SystemExit.new.success?,
              SystemExit.new(0).success?,
              SystemExit.new(1).success?,
              SystemExit.new(true).success?,
              SystemExit.new(false).success?,
            ]
            "#,
    );
}

#[test]
fn cause() {
    run_test(
        r#"
            begin
              raise "original"
            rescue => e
              e.cause
            end
            "#,
    );
}

#[test]
fn reraise_preserves_identity() {
    // `raise exc` re-raises the same object: identity and instance
    // variables survive being caught.
    run_test(
        r#"
            class MyErr < StandardError
              attr_accessor :data
            end
            e = MyErr.new("boom")
            e.data = 42
            begin
              raise e
            rescue MyErr => x
              [x.equal?(e), x.data, x.message]
            end
            "#,
    );
    // `raise ClassWithCustomState` keeps the freshly-built instance.
    run_test(
        r#"
            class Built < StandardError
              def initialize(n); super("n=#{n}"); @n = n; end
              attr_reader :n
            end
            begin
              raise Built.new(7)
            rescue => e
              [e.n, e.message]
            end
            "#,
    );
    // Re-raise does not overwrite an existing backtrace.
    run_test(
        r#"
            first = nil
            begin; raise "a"; rescue => first; end
            bt = first.backtrace
            begin; raise first; rescue => second; end
            [second.equal?(first), second.backtrace == bt]
            "#,
    );
    // A re-raised object is its successor's implicit cause by identity.
    run_test(
        r#"
            cause = RuntimeError.new("cause")
            begin
              raise cause
            rescue
              begin
                1 / 0
              rescue ZeroDivisionError => z
                z.cause.equal?(cause)
              end
            end
            "#,
    );
    // Re-raising the active exception itself records no self-cause.
    run_test(
        r#"
            begin
              raise RuntimeError, "x"
            rescue RuntimeError => e
              begin; raise e; rescue => f; [f.equal?(e), f.cause.inspect]; end
            end
            "#,
    );
    // Bare `raise` re-raises `$!` by identity, with no self-cause.
    run_test(
        r#"
            begin
              raise "x"
            rescue => e
              begin; raise; rescue => f; [f.equal?(e), f.cause.inspect]; end
            end
            "#,
    );
}

#[test]
fn explicit_cause() {
    run_tests(&[
        // `cause:` sets the cause explicitly.
        r#"
            c = StandardError.new("orig")
            begin; raise "new", cause: c; rescue => e; e.cause.equal?(c); end
            "#,
        // `cause: nil` on a fresh exception ⇒ nil cause.
        r#"begin; raise "x", cause: nil; rescue => e; e.cause.inspect; end"#,
        // `cause:` overrides the implicit `$!` cause.
        r#"
            custom = StandardError.new("custom")
            begin
              raise "first"
            rescue
              begin; raise "second", cause: custom; rescue => e; e.cause.equal?(custom); end
            end
            "#,
        // `cause: nil` inside a rescue suppresses implicit chaining.
        r#"
            begin
              raise "first"
            rescue
              begin; raise "second", cause: nil; rescue => e; e.cause.inspect; end
            end
            "#,
        // Exception class with message and explicit cause.
        r#"
            cm = StandardError.new("cm")
            begin; raise ArgumentError, "am", cause: cm; rescue => e; [e.class.name, e.message, e.cause.equal?(cm)]; end
            "#,
        // A cause equal to the raised exception is ignored.
        r#"
            ce = StandardError.new("cause")
            begin; raise ce, cause: ce; rescue => e; [e.equal?(ce), e.cause.inspect]; end
            "#,
        // `cause: nil` does not overwrite an existing cause.
        r#"
            e1 = nil; e2 = nil
            begin
              begin; raise "1"; rescue => e1; raise "2"; end
            rescue => e2
            end
            begin; raise e2, cause: nil; rescue => e; e.cause.equal?(e1); end
            "#,
    ]);
    // Non-exception cause ⇒ TypeError.
    run_test(
        r#"
            begin; raise "m", cause: Object.new; rescue TypeError => e; e.message; end
            "#,
    );
    // A circular cause ⇒ ArgumentError "circular causes".
    run_test(
        r#"
            begin
              begin
                raise "Error 1"
              rescue => e1
                begin
                  raise "Error 2"
                rescue => e2
                  begin
                    raise "Error 3"
                  rescue => e3
                    raise(e1, cause: e3)
                  end
                end
              end
            rescue ArgumentError => e
              e.message
            end
            "#,
    );
    // Only `cause:` with no positional argument ⇒ ArgumentError.
    run_test(r#"begin; raise(cause: nil); rescue ArgumentError => e; e.message; end"#);
}

#[test]
fn message_keeps_its_encoding() {
    // CRuby hands `#message` back the String it was given, so a
    // BINARY or US-ASCII message must not come back as UTF-8.
    run_tests(&[
        r#"s = "foo".b; e = Exception.new(s); [s.encoding.to_s, e.message.encoding.to_s, e.to_s.encoding.to_s, e.message == s]"#,
        r#"RuntimeError.new("bar".encode("US-ASCII")).message.encoding.to_s"#,
        r#"(begin; raise("x".b); rescue => e; e.message.encoding.to_s; end)"#,
        r#"e = Exception.new("\u00e9"); [e.message.encoding.to_s, e.message.bytes]"#,
        // A non-String message still stringifies through `#to_s`.
        r#"o = Object.new; def o.to_s; "S".b; end; e = Exception.new(o); [e.message, e.message.encoding.to_s]"#,
        r#"Exception.new.message"#,
    ]);
}

#[test]
fn message_calls_to_s() {
    run_tests(&[
        // Default: message == stored string.
        r#"RuntimeError.new("hi").message"#,
        // No-arg: message == class name.
        r#"RuntimeError.new.message"#,
        // A subclass overriding #to_s changes #message (CRuby:
        // `Exception#message` is `self.to_s`).
        r#"
            class MsgToS < StandardError
              def to_s; "from to_s"; end
            end
            MsgToS.new("orig").message
            "#,
    ]);
}

#[test]
fn implicit_cause_chaining() {
    // An exception raised while handling another records that
    // exception as its #cause.
    run_test(
        r#"
            begin
              begin
                raise "the cause"
              rescue
                raise "the consequence"
              end
            rescue => e
              [e.message, e.cause&.message]
            end
            "#,
    );
    // VM-raised error (1/0) during a rescue is chained too.
    run_test(
        r#"
            begin
              raise "user"
            rescue
              begin
                1 / 0
              rescue ZeroDivisionError => z
                [z.class.name, z.cause&.message]
              end
            end
            "#,
    );
    // No spurious chaining once a rescue has completed.
    run_test(
        r#"
            begin; raise "a"; rescue; end
            begin; raise "b"; rescue => e; e.cause.inspect; end
            "#,
    );
}

#[test]
fn nomethoderror_receiver() {
    run_test(
        r#"
            begin
              nil.foo
            rescue NoMethodError => e
              e.receiver
            end
            "#,
    );
}

#[test]
fn nomethoderror_name() {
    // `NoMethodError#name` (inherited from NameError) returns the missing
    // method's name — for an ordinary missing method, an operator, a
    // private/protected call, and a failed `super`.
    run_tests(&[
        r#"begin; nil.foobar; rescue NoMethodError => e; e.name; end"#,
        r#"begin; nil + 3; rescue NoMethodError => e; e.name; end"#,
        r#"
            class C; private def sec; end; end
            begin; C.new.sec; rescue NoMethodError => e; e.name; end
            "#,
        r#"
            class A; end
            class B < A; def m; super; end; end
            begin; B.new.m; rescue NoMethodError => e; e.name; end
            "#,
        // `name` and `receiver` are both populated.
        r#"
            o = Object.new
            begin; o.nope; rescue NoMethodError => e; [e.name, e.receiver.equal?(o)]; end
            "#,
    ]);
}

#[test]
fn nomethoderror_class() {
    run_test(
        r#"
            begin
              nil.foo
            rescue => e
              e.class
            end
            "#,
    );
}

#[test]
fn full_message() {
    run_tests(&[
        r#"
            begin
              raise "test error"
            rescue => e
              e.full_message(order: :top).include?("test error")
            end
            "#,
        r#"
            begin
              raise "test error"
            rescue => e
              e.full_message(order: :top).include?("RuntimeError")
            end
            "#,
    ]);
}

#[test]
fn detailed_message() {
    run_test(
        r#"
            [RuntimeError.new("boom").detailed_message,
             RuntimeError.new("").detailed_message,
             ArgumentError.new("").detailed_message,
             RuntimeError.new("x").detailed_message(highlight: true),
             ArgumentError.new("bad").detailed_message(highlight: true),
             RuntimeError.new("a\nb").detailed_message,
             Class.new(StandardError).new("m").detailed_message,
             RuntimeError.new("").detailed_message(highlight: true),
             ArgumentError.new("z").detailed_message(foo: 1)]
            "#,
    );
}

#[test]
fn warning_module() {
    run_tests(&[
        r#"Warning.categories.sort"#,
        r#"Warning[:strict_unused_block]"#,
        r#"Warning.singleton_class.ancestors.include?(Warning)"#,
    ]);
    run_test_error(r#"Warning[42]"#);
    run_test_error(r#"Warning["noop"]"#);
    run_test_error(r#"Warning[:nope]"#);
    run_test_error(r#"Warning[:deprecated] = "x"; Warning[1] = false"#);
}

// -- Exception#== ------------------------------------------------------
// -- Exception#exception ----------------------------------------------

#[test]
fn exception_eq_and_method_merged() {
    run_tests(&[
        // Identity-equal exceptions are equal.
        r#"
            e = ArgumentError.new
            e == e
            "#,
        // Exceptions of the same class with the same nil message and no
        // backtrace are equal.
        r#"RuntimeError.new == RuntimeError.new"#,
        // Exceptions of the same class with the same explicit message are
        // equal.
        r#"TypeError.new("message") == TypeError.new("message")"#,
        // Different classes are not equal even with the same message.
        r#"RuntimeError.new("m") == TypeError.new("m")"#,
        // Different messages, same class — not equal.
        r#"RuntimeError.new("a") == RuntimeError.new("b")"#,
        // Identical user-set backtraces produce equal exceptions.
        r#"
            one = TypeError.new("m"); one.set_backtrace(["here.rb:1"])
            two = TypeError.new("m"); two.set_backtrace(["here.rb:1"])
            one == two
            "#,
        // Differing user-set backtraces make exceptions unequal.
        r#"
            one = RuntimeError.new("m"); one.set_backtrace(["a.rb:1"])
            two = RuntimeError.new("m"); two.set_backtrace(["b.rb:2"])
            one == two
            "#,
        // Comparing an exception against a non-Exception returns false
        // without raising.
        r#"RuntimeError.new("m") == "m""#,
        // `e.exception` with no argument returns self.
        r#"
            e = RuntimeError.new("m")
            e.exception.equal?(e)
            "#,
        // `e.exception(self)` returns self.
        r#"
            e = RuntimeError.new("m")
            e.exception(e).equal?(e)
            "#,
        // `e.exception("new")` returns a fresh same-class exception with
        // the new message.
        r#"
            e = RuntimeError.new("m")
            e2 = e.exception("new")
            [e2.class, e2.message, e2.equal?(e)]
            "#,
    ]);
}

/// `e.exception("new")` is created via #dup so subclass-defined
/// instance variables (here `@val`) are preserved without
/// re-running #initialize.
#[test]
fn exception_subclass_initialize_with_keywords() {
    // `Exception.new` routes through the generic `Class#new`, so a
    // subclass-overridden `initialize` — including keyword
    // parameters — must be dispatched (the shape of Rails'
    // `StatementInvalid.new(message, sql:, binds:, connection_pool:)`).
    run_test_once(
        r#"
            class KwErr < StandardError
              attr_reader :extra
              def initialize(msg = nil, extra: nil)
                super(msg)
                @extra = extra
              end
            end
            e = KwErr.new("boom", extra: 1)
            [e.message, e.extra, e.class.name, KwErr.new.message]
            "#,
    );
    // `Exception.exception` stays an alias of `.new`, inherited by
    // subclasses through the singleton-class chain.
    run_test_once(
        r#"
            [Exception.exception("z").class.name, RuntimeError.exception.message,
             ArgumentError.exception("m").message]
            "#,
    );
    // Real keyword arguments on the builtin initializers.
    run_test_once(
        r#"
            k = KeyError.new("m", receiver: :r, key: :k)
            n = NameError.new("m", :nm, receiver: 42)
            f = FrozenError.new("m", receiver: :frozen_recv)
            nm = NoMethodError.new("m", :meth, [1, 2], receiver: :nm_recv)
            [k.message, k.receiver, k.key, n.message, n.name, n.receiver,
             f.receiver, nm.name, nm.args, nm.receiver]
            "#,
    );
    // Error-kind → Ruby-class mapping arms for the base Exception and
    // NotImplementedError.
    run_test_once(
        r#"
            a = (begin; raise Exception, "top"; rescue Exception => e; [e.class.to_s, e.message]; end)
            b = (begin; raise NotImplementedError, "todo"; rescue NotImplementedError => e; [e.class.to_s, e.message]; end)
            a + b
            "#,
    );
}

#[test]
fn exception_method_preserves_subclass_ivars() {
    run_test(
        r#"
            class MonoRubyExceptionTestErr < StandardError
              attr_reader :val
              def initialize(val)
                @val = val
              end
            end
            e  = MonoRubyExceptionTestErr.new(:boom)
            e2 = e.exception("new message")
            [e2.class, e2.message, e2.val]
            "#,
    );
}

// -- Exception#backtrace / set_backtrace -------------------------------

#[test]
fn backtrace_set_backtrace_merged() {
    run_tests(&[
        // A fresh, never-raised exception has nil backtrace.
        r#"Exception.new.backtrace"#,
        // `set_backtrace(nil)` clears any stored backtrace; subsequent
        // `backtrace` returns nil.
        r#"
            e = RuntimeError.new("m")
            e.set_backtrace(["x.rb:1"])
            e.set_backtrace(nil)
            e.backtrace
            "#,
        // `set_backtrace(String)` stores it as a single-element array.
        r#"
            e = RuntimeError.new("m")
            e.set_backtrace("here.rb:1")
            e.backtrace
            "#,
        // An Array of Strings is stored as-is and reflected in #backtrace.
        r#"
            e = RuntimeError.new("m")
            e.set_backtrace(["a.rb:1", "b.rb:2"])
            e.backtrace
            "#,
    ]);
}

/// Bad inputs to set_backtrace raise TypeError.
#[test]
fn set_backtrace_typeerror() {
    run_test_error(r#"RuntimeError.new.set_backtrace(:not_a_string)"#);
    run_test_error(r#"RuntimeError.new.set_backtrace([1, 2])"#);
    run_test_error(r#"RuntimeError.new.set_backtrace(["ok", nil])"#);
    run_test_error(r#"RuntimeError.new.set_backtrace([["nested"]])"#);
}

/// `Exception#backtrace_locations` returns nil when backtrace is
/// nil (regression: previously raised NoMethodError on nil#map).
#[test]
fn backtrace_locations_nil_when_unset() {
    run_test(r#"Exception.new.backtrace_locations"#);
}

/// `Interrupt < SignalException` (A4 in doc/signal.md): the
/// SIGINT path raises a real `Interrupt`, caught by
/// `rescue SignalException` and `rescue Exception`, with the
/// conventional default message. Only assertions that agree with
/// CRuby are checked here (SignalException's own superclass differs).
#[test]
fn interrupt_class_hierarchy() {
    run_test(
        r##"
            [
              Interrupt.superclass.name,
              Interrupt < SignalException,
              Interrupt < Exception,
              Interrupt.new("boom").message,
              Interrupt.new.message,
              (begin; raise Interrupt, "interrupted"; rescue SignalException => e; "#{e.class}: #{e.message}"; end),
              (begin; raise Interrupt; rescue SignalException => e; e.class.name; end),
              (begin; raise Interrupt; rescue Exception => e; e.class.name; end),
            ]
            "##,
    );
}

#[test]
fn non_standard_error_hierarchy() {
    // These classes inherit directly from `Exception`, not
    // `StandardError`, so a bare `rescue` must not catch them.
    run_test(
        r#"
            [
              NoMemoryError, ScriptError, SecurityError, SignalException,
              SystemStackError, LoadError, SyntaxError, NotImplementedError
            ].map { |k| [k.name, k < StandardError, k < Exception] }
            "#,
    );
}

#[test]
fn bare_rescue_only_catches_standard_error() {
    // A bare `rescue` (== `rescue StandardError`) catches StandardError
    // and its subclasses, but a non-StandardError propagates.
    run_test(
        r#"
            def caught?(k)
              begin
                begin
                  raise k
                rescue
                  :caught
                end
              rescue Exception
                :propagated
              end
            end
            [
              caught?(StandardError), caught?(RuntimeError), caught?(ArgumentError),
              caught?(Exception), caught?(NoMemoryError), caught?(ScriptError),
              caught?(SecurityError), caught?(SystemStackError), caught?(NotImplementedError)
            ]
            "#,
    );
    // Inline (modifier) `rescue` also only rescues StandardError.
    run_test(r#"raise(StandardError) rescue 1"#);
    run_test(
        r#"
            begin
              raise(Exception) rescue 1
              :not_reached
            rescue Exception
              :reraised
            end
            "#,
    );
    // A bare `rescue` with a non-local capture target (regression: the
    // capture target's scratch temps must not corrupt the match stack).
    run_test(
        r#"
            class C
              def initialize; @h = {}; end
              def []=(k, v); @h[k] = v; end
              def [](k); @h[k]; end
              def capture(msg)
                raise msg
              rescue => self[:error]
                :caught
              end
            end
            c = C.new
            [c.capture("boom"), c[:error].message]
            "#,
    );
}

/// A NoMethodError's message renders the class and the name on every
/// read. The class's text — a fresh String from the class's own
/// `name` here — stays reachable while a redefined `Symbol#to_s`
/// renders the name and collects.
#[test]
fn message_rendering_survives_collection_in_symbol_to_s() {
    run_test_once(
        r##"
            class ExcGcFoo
              def self.name = "ExcGcFoo" + "Custom"
            end
            class Symbol
              alias __exc_gc_orig_to_s to_s
              def to_s
                if $exc_gc_in_to_s
                  GC.start
                  $exc_gc_junk = [1, 2].map { _1 }
                end
                __exc_gc_orig_to_s
              end
            end
            begin
              ExcGcFoo.new.exc_gc_missing
            rescue NoMethodError => e
              $exc_gc_in_to_s = true
              m = e.message
              $exc_gc_in_to_s = false
              m
            end
            "##,
    );
}

/// `Exception#==` keeps the first `#backtrace` — a fresh Array from a
/// `#backtrace` that collects, here — reachable while the second one
/// runs.
#[test]
fn exception_eq_survives_collection_in_backtrace() {
    run_test_once(
        r##"
            class ExcGcErr < StandardError
              def backtrace
                GC.start
                $exc_gc_junk = Array.new(2000) { Object.new }
                ["a:1", "b:2"].map { |s| s + "" }
              end
            end
            r = []
            10.times { r << (ExcGcErr.new("x") == ExcGcErr.new("x")) }
            r.uniq
            "##,
    );
}

#[test]
fn stack_overflow_is_system_stack_error() {
    // Running out of Ruby stack raises CRuby's SystemStackError (#2516).
    run_test_once(
        r##"
        def f(n) = 1 + f(n + 1)
        r = []
        begin
          f(0)
        rescue SystemStackError => e
          r << e.class << e.message << SystemStackError.ancestors.take(3)
        end
        r << (begin; f(0); rescue => e; :standard_error; rescue Exception => e; e.class; end)
        r << Fiber.new { begin; f(0); rescue SystemStackError => e; e.message; end }.resume
        r
        "##,
    );
}

// #2743: a builtin that recurses in Rust over nested data pushes no Ruby
// frame on the way, so nothing compared the stack pointer with a limit
// and the first thing to stop it was the guard page: the process died
// where CRuby raises SystemStackError. Depths are far past what either
// stack holds, and what both hold.

#[test]
fn nested_data_overflows_into_system_stack_error() {
    run_test_once(
        r##"
        def nested(n) = (a = []; n.times { a = [a] }; a)
        def nested_hash(n) = (h = {}; n.times { h = {1 => h} }; h)
        def outcome
          yield
          :ok
        rescue SystemStackError => e
          [e.class, e.message]
        end
        deep = nested(200_000)
        deep2 = nested(200_000)
        deep_hash = nested_hash(200_000)
        stream = "\x04\b" + "[\x06" * 200_000 + "[\x00"
        r = []
        r << outcome { Marshal.dump(deep) }
        r << outcome { Marshal.load(stream) }
        r << outcome { deep.hash }
        r << outcome { deep_hash.hash }
        r << outcome { deep.eql?(deep2) }
        r << outcome { deep.join }
        r << outcome { [deep, deep2].uniq }
        r << outcome { {deep => 1}[deep2] }
        # The interpreter is as it was.
        r << Marshal.load(Marshal.dump(nested(50))).flatten.size
        r << (nested(50).hash == nested(50).hash)
        r << nested(50).eql?(nested(50))
        r << nested(50).join("-")
        r
        "##,
    );
}

#[test]
fn nested_data_overflows_into_system_stack_error_in_a_fiber() {
    run_test_once(
        r##"
        def nested(n) = (a = []; n.times { a = [a] }; a)
        def nested_hash(n) = (h = {}; n.times { h = {1 => h} }; h)
        def outcome
          Fiber.new {
            begin
              yield
              :ok
            rescue SystemStackError => e
              [e.class, e.message]
            end
          }.resume
        end
        deep = nested(20_000)
        deep2 = nested(20_000)
        deep_hash = nested_hash(20_000)
        stream = "\x04\b" + "[\x06" * 20_000 + "[\x00"
        r = []
        r << outcome { Marshal.dump(deep) }
        r << outcome { Marshal.load(stream) }
        r << outcome { deep.hash }
        r << outcome { deep_hash.hash }
        r << outcome { deep.eql?(deep2) }
        r << outcome { deep.join }
        r << outcome { [deep, deep2].uniq }
        # What a fiber's stack holds on both.
        r << outcome { Marshal.load(Marshal.dump(nested(50))).flatten.size }
        r << outcome { nested(50).hash == nested(50).hash }
        r << outcome { nested(50).join("-") }
        r
        "##,
    );
}

// #2865: `Array#flatten` keeps its own stack, as CRuby's does, and takes
// any depth; so does `JSON.parse` (below).
#[test]
fn flatten_is_not_limited_by_the_machine_stack() {
    run_test_once(
        r##"
        def nested(n, leaf = []) = (a = leaf; n.times { a = [a] }; a)
        r = []
        deep = nested(200_000, [1, [2], 3])
        r << deep.flatten << deep.flatten(200_000) << deep.flatten(199_999).size
        r << deep.flatten!.size << deep
        r << Fiber.new { nested(20_000, [:a, [:b]]).flatten }.resume
        r << Fiber.new { a = nested(20_000, [:a, [:b]]); [a.flatten!(20_000), a.flatten!] }.resume
        r
        "##,
    );
}

#[test]
fn json_parse_is_not_limited_by_the_machine_stack() {
    // The json gem's parser has kept the open containers off the machine
    // stack since 3.0; 2.18.0, the one CRuby 4.0.9 comes with, recursed
    // and gave out between 30,000 and 100,000 levels. What the host
    // answers depends on the json it loads, so nothing is compared.
    let v = run_test_no_result_check(
        r##"
        require "json"
        v = JSON.parse('[{"a":' * 100_000 + "[1, 2]" + "}]" * 100_000, max_nesting: 0)
        depth = 0
        while v.is_a?(Array) || v.is_a?(Hash)
          v = v.is_a?(Array) ? v[0] : v["a"]
          depth += 1
        end
        r = [depth, v]
        r << Fiber.new { JSON.parse("[" * 20_000 + "7" + "]" * 20_000, max_nesting: 0).flatten }.resume
        # An error that deep is reported from there (json 2.18.0 counts
        # the line of a character that starts one from 0).
        r << (JSON.parse("[" * 200_000 + "]" * 199_999, max_nesting: 0) rescue $!.class)
        r << (JSON.parse("[\n" * 1_000 + "x", max_nesting: 0) rescue $!.message)
        # `max_nesting` is the limit there is.
        r << (JSON.parse("[" * 101 + "1" + "]" * 101) rescue $!.message)
        r << (JSON.parse('{"a":' * 5 + "[[1]]" + "}" * 5, max_nesting: 6) rescue $!.message)
        r.inspect
        "##,
    );
    assert_eq!(
        "[200001, 1, [7], JSON::ParserError, \"unexpected character: 'x' at line 1000 column 1\", \
         \"nesting of 101 is too deep\", \"nesting of 7 is too deep\"]",
        v.as_str()
    );
}

// #2930: `JSON.generate` keeps the Arrays and Hashes it is inside of in
// a list of its own, so `max_nesting: 0` leaves memory as the only
// limit. (The json gem's generator recurses: some 70,000 levels of
// Arrays on an 8 MiB stack, so nothing is compared with the host.)
#[test]
fn json_generate_is_not_limited_by_the_machine_stack() {
    let v = run_test_no_result_check(
        r##"
        require "json"
        a = [1, "s"]
        100_000.times { |i| a = i.odd? ? {"k" => a, "n" => nil} : [1, a, "s"] }
        s = JSON.generate(a, max_nesting: 0)
        r = [s.size, s[0, 24], s[-24, 24]]
        r << Fiber.new { b = [7]; 20_000.times { b = [b] }; JSON.generate(b, max_nesting: 0).size }.resume
        r << Fiber.new { b = {"a" => 7}; 20_000.times { b = {"a" => b} }; b.to_json(max_nesting: 0).size }.resume
        r << JSON.pretty_generate([[{"a" => [[], {}]}]])
        # `max_nesting` is the limit there is.
        r << (JSON.generate(a) rescue $!.message)
        r << (JSON.generate([[[1]]], max_nesting: 2) rescue $!.message)
        # An error that deep: the Hashes on the way are not left as
        # being iterated.
        bad = Object.new
        def bad.to_json(*) = raise("boom")
        inner = {"a" => bad}
        top = inner
        1_000.times { top = {"x" => top} }
        r << (JSON.generate(top, max_nesting: 0) rescue $!.message)
        inner["new"] = 1
        top["new"] = 2
        r << inner.size << top.size
        r.inspect
        "##,
    );
    assert_eq!(
        r###"[1150007, "{\"k\":[1,{\"k\":[1,{\"k\":[1,", "\"n\":null},\"s\"],\"n\":null}", 40003, 120007, "[\n  [\n    {\n      \"a\": [\n        [],\n        {}\n      ]\n    }\n  ]\n]", "nesting of 100 is too deep. Did you try to serialize objects with circular references?", "nesting of 2 is too deep. Did you try to serialize objects with circular references?", "boom", 2, 2]"###,
        v.as_str()
    );
}

// #2930: `==`, `<=>` and `inspect` of an Array or a Hash enter the ones
// nested in it without a call, a small frame per level, where they used
// 2 to 3 KB of machine stack per level (CRuby: some 400 bytes). The
// depths are ones CRuby holds, on a thread's stack and on a fiber's
// (and ones this harness's 2 MiB threads hold: three times as deep on
// the main thread).
#[test]
fn nested_eq_cmp_inspect_hold_the_nesting_cruby_holds() {
    run_test_once(
        r##"
        def array(n) = (a = [1, "s", :t, 2.5, nil]; n.times { a = [1, "s", a, :t] }; a)
        def hash(n) = (h = {a: 1}; n.times { |i| h = i.odd? ? {"k" => 1, b: h} : {"k" => 1, 3 => [h]} }; h)
        def checks(n)
          a, b, c = array(n), array(n), array(n - 1)
          h, g, f = hash(n), hash(n), hash(n - 1)
          r = [a == b, a == c, a <=> b, a <=> c, c <=> a, h == g, h == f]
          r << a.inspect.size << h.inspect.size << [a, {k: h}].to_s.size
          a, b = array(n / 4), array(n / 4)
          h, g = hash(n / 4), hash(n / 4)
          r << a.eql?(b) << h.eql?(g) << (a.hash == b.hash) << (h.hash == g.hash)
        end
        r = [checks(1_200)]
        r << Fiber.new { checks(200) }.resume
        r
        "##,
    );
}

// #2865: `Marshal` recurses, as CRuby's does, and used some 2 KB of
// machine stack per nesting level where CRuby uses 200 bytes: a few
// thousand levels on an 8 MiB stack, a few hundred in a fiber. The
// depths are ones CRuby holds, on a thread's stack and on a fiber's.
#[test]
fn marshal_holds_the_nesting_cruby_holds() {
    run_test_once(
        r##"
        S = Struct.new(:a, :b)
        class Link
          def initialize(v) = @v = v
          def depth = (d = 0; o = self; (d += 1; o = o.instance_variable_get(:@v)) while o; d)
        end
        def array(n) = (a = [:leaf]; n.times { a = [a] }; a)
        def hash(n) = (h = {leaf: 1}; n.times { h = {"k" => h} }; h)
        def struct(n) = (s = nil; n.times { s = S.new(s, 1) }; s)
        def links(n) = (o = nil; n.times { o = Link.new(o) }; o)
        def round_trip(obj) = Marshal.load(Marshal.dump(obj))
        def depth(obj)
          d = 0
          loop do
            obj = case obj
                  when Array then obj[0]
                  when Hash then obj["k"]
                  when S then obj.a
                  else break
                  end
            d += 1
          end
          d
        end
        r = []
        n = 2_500
        r << depth(round_trip(array(n))) << depth(round_trip(hash(n))) << depth(round_trip(struct(n)))
        r << round_trip(links(n)).depth
        r << round_trip(array(n)).flatten << Marshal.dump(hash(n)).bytesize
        n = 800
        r << Fiber.new {
          [depth(round_trip(array(n))), depth(round_trip(hash(n))), depth(round_trip(struct(n))),
           round_trip(links(n)).depth]
        }.resume
        r
        "##,
    );
}

#[test]
fn nested_source_overflows_into_system_stack_error() {
    // Lowering and compiling recurse per nesting level of the source.
    // Inside a fiber, where CRuby's stack runs out at these depths too.
    run_test_once(
        r##"
        def outcome(src)
          Fiber.new {
            begin
              eval(src)
              :ok
            rescue SystemStackError => e
              [e.class, e.message]
            end
          }.resume
        end
        r = []
        r << outcome("[" * 5000 + "]" * 5000)
        r << outcome("(" * 5000 + "1" + ")" * 5000)
        r << outcome("!" * 5000 + "1")
        r << outcome("[1].each { " * 1000 + "1" + " }" * 1000)
        r << outcome("if true then " * 1500 + "1" + " end" * 1500)
        r << outcome("{a: " * 1500 + "1" + "}" * 1500)
        r << outcome("a = 1; a" + " || a" * 50_000)
        r << outcome("a = 1; a" + ".itself" * 50_000)
        r << outcome("[" * 30 + "]" * 30)
        r
        "##,
    );
}

#[test]
fn source_nested_past_prism_s_limit_is_a_syntax_error() {
    // prism counts nested expressions and gives up at 10,000 ("nesting
    // too deep"); CRuby 4.0's prism has no such count and its stack runs
    // out first. A fiber's stack is far too small for prism at that
    // depth: the parse runs on one mapped for it
    // (`parser::with_prism_stack`).
    let v = run_test_no_result_check(
        r##"
        def outcome(src)
          eval(src)
          :ok
        rescue SystemStackError
          :stack_error
        rescue SyntaxError => e
          e.message[/nesting too deep/]
        end
        src = "[" * 10_010 + "]" * 10_010
        [outcome(src), Fiber.new { outcome(src) }.resume].inspect
        "##,
    );
    assert_eq!(r#"["nesting too deep", "nesting too deep"]"#, v.as_str());
}

#[test]
fn nested_regexp_is_compiled_or_refused_within_a_fiber_s_stack() {
    // naraku's parser recurses per group up to the parse depth limit
    // (4,096), megabytes deep: on a stack mapped for the compile when the
    // one at hand is a fiber's (`compile_regex`). CRuby's fiber stack
    // runs out at the first depth already.
    let v = run_test_no_result_check(
        r##"
        def outcome(n)
          Regexp.new("(?:" * n + "a" + ")" * n).match?("a")
        rescue RegexpError => e
          e.message[0, 22]
        end
        [3000, 5000].flat_map { |n| [outcome(n), Fiber.new { outcome(n) }.resume] }.inspect
        "##,
    );
    assert_eq!(
        r#"[true, true, "parse depth limit over", "parse depth limit over"]"#,
        v.as_str()
    );
}

/// #3034: a message with a newline is shown by its `inspect`.
#[test]
fn inspect_of_a_message_with_a_newline() {
    run_test_once(
        r##"
        with_to_s = Class.new(StandardError) { def self.name = "WithToS"; def to_s = "x\ny" }
        errs = ["a\nb", "ab", "\n", "", "a\rb", "\u3044\n\"q\"", "\xff\n", :sym, "\u3044\n".encode("EUC-JP")].map { |m| RuntimeError.new(m) }
        errs << KeyError.new("k\n") << with_to_s.new
        r = errs.map { |e| s = e.inspect; [s.sub(/0x\h+/, "X"), s.encoding.to_s] }
        r << [RuntimeError.new("a\nb")].inspect << "#{{ e: RuntimeError.new("a\nb") }}"
        r << begin; RuntimeError.new("\n".encode("UTF-16LE")).inspect; rescue => e; [e.class.to_s, e.message]; end
        r
        "##,
    );
}

/// A message that shows a class name in another encoding than UTF-8
/// keeps its bytes and takes its encoding; inside an `inspect` form it
/// is escaped (#3084).
#[test]
fn message_with_a_class_name_not_in_utf8() {
    run_test_once(
        r##"
        $VERBOSE = nil
        Encoding.default_external = "UTF-8"
        def msg
          yield
          "no error"
        rescue Exception => e
          m = e.message
          [e.class.to_s, m.encoding.to_s, m.b.gsub(/0x\h{8,}/n, "0x").inspect]
        end
        name = "Ａあ".encode("EUC-JP")
        klass = Object.const_set(name, Class.new)
        wide = Object.const_set("Ａあ", Class.new { def to_str() = 1 })
        conv = Object.const_set("Ｂい".encode("EUC-JP"), Class.new do
          def to_str() = Object.const_get("Ａあ".encode("EUC-JP")).new
          def to_int() = to_str
          def to_ary() = 1
          def to_hash() = 1
          def to_proc() = 1
          def coerce(_) = 1
        end)
        o = klass.new
        c = conv.new
        res = [
          msg { Integer(o) }, msg { Float(o) }, msg { Rational(o) }, msg { Complex(o) },
          msg { [1][o] }, msg { "a" + o }, msg { [1] + o }, msg { {a: 1}.merge(o) },
          msg { 1 + o }, msg { 1.0 * o }, msg { [1, 2].first(o) }, msg { [3, o].max },
          msg { [3, o].sort }, msg { [o, 3].sort }, msg { 1 < o }, msg { (o..1) },
          msg { Class.new(o) }, msg { o.extend(klass) }, msg { Module.new.include(klass) },
          msg { klass.const_get(:Zz) }, msg { klass::Zz }, msg { klass.const_get("Zq") },
          msg { klass.const_get("あ".encode("EUC-JP")) rescue raise },
          msg { klass.const_missing("え".encode("EUC-JP")) },
          msg { o.freeze.instance_variable_set(:@a, 1) },
          msg { o.send(o) }, msg { o.singleton_method(:q) },
          msg { klass.instance_method(:zz).bind(1) },
          msg { klass.class_eval { def zz = 1 }; klass.instance_method(:zz).bind(1) },
          msg { [o].to_h }, msg { [[o]].to_h }, msg { [o].pack("C") }, msg { format("%d", o) },
          msg { Process.kill(o, 1) }, msg { trap(o) {} }, msg { SignalException.new(o) },
          msg { Time.at(o) }, msg { sleep(o) }, msg { Hash[[o]] }, msg { o.method_missing(o) },
          msg { "a" + c }, msg { [1][c] }, msg { [1] + c }, msg { [1].map(&c) }, msg { 1 + c },
          msg { {a: 1}.merge(c) }, msg { "a" + wide.new },
          # Another result encoding.
          (Encoding.default_external = "EUC-JP"; msg { klass.new.freeze.instance_variable_set(:@a, 1) }),
          (Encoding.default_external = "US-ASCII"; msg { wide.new.freeze.instance_variable_set(:@a, 1) }),
          msg { wide.new.send(wide.new) }, msg { wide.new.singleton_method(:q) },
        ]
        Encoding.default_external = "UTF-8"
        res
        "##,
    );
}

/// The same of a name given as a String: its bytes in its encoding,
/// also where they would be UTF-8 text (#3084).
#[test]
fn message_with_a_string_not_in_utf8() {
    run_test_once(
        r##"
        $VERBOSE = nil
        Encoding.default_external = "UTF-8"
        def msg
          yield
          "no error"
        rescue Exception => e
          m = e.message
          [e.class.to_s, m.encoding.to_s, m.b.gsub(/0x\h{8,}/n, "0x").inspect]
        end
        names = ["a\0é".b, "Qé".b, "あx".encode("EUC-JP"), "é1".encode("ISO-8859-1"), "Qé"]
        names.map do |n|
          [
            msg { Object.const_get(n) }, msg { Object.new.instance_variable_get(n) },
            msg { Object.class_variable_get(n) }, msg { Object.new.public_send(n) },
            msg { Object.new.method(n) }, msg { Struct.new(n) }, msg { Object.const_set(n, 1) },
            msg { Object.new.remove_instance_variable("@".b + n) },
            msg { Object.send(:remove_const, n) }, msg { Object.send(:remove_method, n) },
            msg { {}.fetch(n) }, msg { Module.new.autoload(n, "x") },
            msg { Integer(n) }, msg { Integer(n, 16) }, msg { Integer("1".b + n) },
            msg { Float(n) }, msg { Float("1".b + n) }, msg { Rational(n) }, msg { Complex(n) },
            msg { Rational(n, 2) }, msg { format("%d", n) }, msg { format("%f", n) },
            Integer(n, exception: false).inspect, Float(n, exception: false).inspect,
            msg { ENV.fetch(n) }, msg { throw n }, msg { Encoding.find(n) },
            msg { "a".force_encoding(n) }, msg { Encoding.default_external = n },
            msg { "a".unicode_normalize(n) },
            msg { Struct.new(:a).new(1)[n] }, msg { Class.new.remove_class_variable(n) },
            msg { def self.kw(a:) = a; kw(a: 1, n.to_sym => 2) },
            msg { kw(**{a: 1, n.to_sym => 2}) },
            msg { Process.kill(n, 0) }, msg { trap(n) {} }, msg { SignalException.new(n) },
          ]
        end
        "##,
    );
}

/// `X#to_y` answering another class, and arguments of a wrong class, where
/// the names are not in UTF-8 (#3084).
#[test]
fn conversion_message_with_a_class_name_not_in_utf8() {
    run_test_once(
        r##"
        $VERBOSE = nil
        require "json"
        def msg
          yield
          "no error"
        rescue Exception => e
          m = e.message
          [e.class.to_s, m.encoding.to_s, m.b.inspect]
        end
        klass = Object.const_set("Ａあ".encode("EUC-JP"), Class.new)
        strs = Object.const_set("Ｂい".encode("EUC-JP"), Class.new { def to_str() = $ret; def to_s() = $ret })
        nums = Object.const_set("Ｃう".encode("EUC-JP"), Class.new { def to_int() = $ret; def to_r() = $ret })
        ios = Object.const_set("Ｄえ".encode("EUC-JP"), Class.new { def to_io() = $ret })
        o = $ret = klass.new
        [
          msg { Rational(nums.new) }, msg { Rational(nums.new, 2) }, msg { Rational(1, nums.new) },
          msg { format("%c", strs.new) }, msg { format("%c", nums.new) }, msg { format("%c", o) },
          msg { $stdout.putc(nums.new) },
          msg { Class.new { define_method(:a, o) } }, msg { o.define_singleton_method(:a, o) },
          msg { o.define_singleton_method(:a, nil) },
          msg { spawn("true", out: ios.new) }, msg { spawn("true", 1 => ios.new) },
          msg { JSON.generate({ strs.new => 1 }) }, msg { Encoding.default_external = strs.new },
          msg { Object.const_get("a::B\xE3\x81") }, msg { Object.const_get("B\xE3\x81::a") },
        ]
        "##,
    );
}

/// `signm2signo`, shared by `Process.kill`, `trap` and
/// `SignalException.new`.
#[test]
fn signal_name_messages() {
    run_test(
        r##"
        def msg
          yield.class.to_s
        rescue Exception => e
          [e.class.to_s, e.message.encoding.to_s, e.message]
        end
        named = Object.new
        def named.to_str() = "FOO"
        ["FOO", :FOO, "SIGFOO", "-FOO", "-SIGFOO", "", "SIG", "-", "SIGSIGINT", "int", "EXIT",
         "a\0b", "FOO".encode("UTF-16LE"), named].map do |s|
          [msg { Process.kill(s, 0) }, msg { SignalException.new(s) }, s == "EXIT" ? 0 : msg { trap(s) {} }]
        end + [SignalException.new("INT"), SignalException.new(:SIGTERM)].map { |e| [e.message, e.signo] } +
          [Process.kill("-CONT", Process.getpgrp)]
        "##,
    );
}
