//! `$!` after an exception has left a `rescue` clause or an `ensure`
//! body (#2913).
//!
//! A clause sets `$!` when it takes an exception and puts it back when
//! it is left. Left by an exception — the clause re-raised, or raised
//! another one — that used to be skipped, on the grounds that whoever
//! catches the exception sets `$!` anyway. A builtin that takes the
//! error and goes on (`Integer(obj, exception: false)`) does not, and
//! the stale `$!` then survived every later `rescue`, each of which puts
//! back what it found.
//!
//! The implicit `cause` of an exception is `$!` at the raise, and is
//! read only when the exception object is made, at the catch: the tests
//! below look at both.

use monoruby::tests::*;

const PRELUDE: &str = r#"
    # What the block answered or the messages of what it raised and of
    # its causes, and `$!` once all of it is over.
    def probe
      v = begin
        yield
      rescue Exception => e
        chain = []
        while e
          chain << e.message
          e = e.cause
        end
        [:raised, chain, $!.message]
      end
      [v, $!.inspect]
    end

    # `to_int` only, so that `Integer(obj, exception: false)` asks
    # nothing else.
    class Conv
      def initialize(&b) = @b = b
      def to_int = @b.call
    end

    BODIES = {
      plain: -> { raise "a" },
      reraise: -> { begin; raise "a"; rescue; raise; end },
      other: -> { begin; raise "a"; rescue; raise "b"; end },
      nested: -> { begin; raise "a"; rescue; begin; raise "b"; rescue; raise "c"; end; end },
      no_match: -> { begin; raise "a"; rescue TypeError; 1; end },
      ensure_only: -> { begin; raise "a"; ensure; 1; end },
      ensure_raise: -> { begin; raise "a"; ensure; raise "b" if true; end },
      rescue_ensure: -> { begin; raise "a"; rescue; raise "b"; ensure; 1; end },
      ensure_rescue: -> { begin; begin; raise "a"; ensure; 1; end; rescue; raise "b"; end },
      native_in_clause: -> { begin; raise "a"; rescue; [1].fetch(9); end },
      block_in_clause: -> { begin; raise "a"; rescue; [1].each { raise "b" }; end },
      method_in_clause: -> { begin; raise "a"; rescue; Integer("zz"); end },
      cause_nil: -> { begin; raise "a"; rescue; raise "b", cause: nil; end },
      modifier: -> { (raise "a" rescue raise "b") },
      retried: -> { n = 0; begin; n += 1; raise "a#{n}"; rescue; retry if n < 2; raise "b"; end },
      set_nil: -> { begin; raise "a"; rescue; $! = nil; raise "b"; end },
      rescued: -> { begin; raise "a"; rescue; 5; end },
    }
"#;

/// The report: a builtin swallows an exception that went through a
/// `rescue` clause on its way up.
#[test]
fn builtin_swallows_what_a_clause_re_raised() {
    run_test_with_prelude(
        r#"
        o = Object.new
        def o.to_int = (begin; raise "a"; rescue; raise; end)
        r = [Integer(o, exception: false), $!]
        def o.to_ary = (begin; raise "c"; rescue; raise; end)
        r << ([[1], o].flatten rescue :rescued) << $!
        r
        "#,
        PRELUDE,
    );
}

#[test]
fn errinfo_after_a_builtin_took_the_error() {
    run_test_with_prelude(
        r#"
        BODIES.map do |name, body|
          c = Conv.new(&body)
          [
            name,
            probe { Integer(c, exception: false) },
            probe { defined?(body.call.foo) },
            probe { catch(:x) { body.call } },
            probe { begin; raise "outer"; rescue; [Integer(c, exception: false), $!.message]; end },
            probe { begin; raise "outer"; ensure; Integer(c, exception: false); end },
          ]
        end
        "#,
        PRELUDE,
    );
}

/// Where the exception is caught in Ruby after all: its cause is what
/// `$!` was at the raise, whatever was put back on the way.
#[test]
fn cause_of_what_left_a_clause() {
    run_test_with_prelude(
        r#"
        BODIES.map do |name, body|
          c = Conv.new(&body)
          [
            name,
            probe { body.call },
            probe { Integer(c) },
            probe { begin; raise "outer"; rescue; Integer(c); end },
            probe { begin; raise "outer"; ensure; Integer(c); end },
            probe { (Integer(c) rescue $!.message) },
            probe { [1].each { body.call } },
            probe { begin; body.call; rescue => e; [e.message, e.cause&.message, $!.message]; end },
          ]
        end
        "#,
        PRELUDE,
    );
}

/// The same across a Thread, a Fiber and an Enumerator's fiber, which
/// each have a `$!` of their own.
#[test]
fn cause_across_threads_and_fibers() {
    run_test_with_prelude(
        r#"
        BODIES.map do |name, body|
          [
            name,
            probe { Thread.new { Thread.current.report_on_exception = false; body.call }.value },
            probe { Fiber.new { body.call }.resume },
            probe { Enumerator.new { |y| y << body.call }.next },
          ]
        end
        "#,
        PRELUDE,
    );
}

/// A frame left some other way from inside the exception path's copy of
/// an `ensure` body puts `$!` back too.
#[test]
fn errinfo_after_leaving_an_ensure_body() {
    run_test_with_prelude(
        r#"
        o = Object.new
        def o.ret = (begin; raise "a"; ensure; [1].each { return 8 }; end)
        def o.brk = [1].each { begin; raise "a"; ensure; break 9; end }
        def o.thr = catch(:t) { begin; raise "a"; ensure; throw :t, 7; end }
        def o.nxt = [1].map { begin; raise "a"; rescue; next 6; end }
        [
          probe { o.ret },
          probe { o.brk },
          probe { o.thr },
          probe { o.nxt },
          probe { begin; raise "outer"; rescue; [o.ret, $!.message]; end },
          probe { begin; raise "outer"; rescue; [o.brk, $!.message]; end },
          probe { begin; raise "outer"; rescue; [o.thr, $!.message]; end },
        ]
        "#,
        PRELUDE,
    );
}
