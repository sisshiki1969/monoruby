extern crate monoruby;
use monoruby::tests::*;

/// `defined?(yield)` is what `block_given?` is, as syntax: the JIT folds it
/// where the call site is known and tests the block slot in line elsewhere.
#[test]
fn defined_yield_shapes() {
    run_test_with_prelude(
        r##"
        o = DyShapes.new
        r = nil
        60.times do
          r = %i[a b f fw bl ev be lam ie dm paren args argbad nested expr].map do |m|
            [m, o.send(m) { 1 }, o.send(m), o.send(m, &nil), o.send(m, &:x)]
          end
          r << [o.a { 1 }, o.a, o.b { 1 }, o.b, o.fw { 1 }, o.fw, o.bl { 1 }, o.bl]
          r << [o.dm { 1 }, o.dm, o.lam { 1 }, o.lam, o.ie { 1 }, o.ie, o.f { 1 }, o.f]
        end
        r
        "##,
        r##"
        class DyShapes
          def a; defined?(yield); end
          def b; [1].map { defined?(yield) }[0]; end
          def f(&b); defined?(yield); end
          def fw(...) = a(...)
          def bl(&b) = a(&b)
          def ev; eval("defined?(yield)"); end
          def be; binding.eval("defined?(yield)"); end
          def lam; -> { defined?(yield) }.call; end
          def ie; instance_eval { defined?(yield) }; end
          define_method(:dm) { defined?(yield) }
          def paren; defined?((yield)); end
          def args; defined?(yield(1)); end
          def argbad; defined?(yield(nosuch)); end
          def nested; defined?(yield + 1); end
          def expr; defined?(yield.foo); end
        end
        "##,
    );
}

/// As the condition of a guard: the branch folds, and the body may run
/// without a frame.
#[test]
fn defined_yield_guards() {
    run_test_with_prelude(
        r##"
        o = DyGuards.new
        pr = proc { |x| x + 10 }
        none = nil
        sum = 0
        i = 0
        while i < 400
          sum += o.guard { |x| x + i }
          sum += o.guard
          sum += o.guard(&pr)
          sum += o.guard(&none)
          sum += o.tern { 1 } + o.tern
          sum += o.tern(&pr) + o.tern(&none)
          sum += o.outer { |x| x * 2 } + o.outer
          sum += o.twice { |x| x } + o.twice + o.twice(&pr) + o.twice(&none)
          sum += o.count { } + o.count + o.count(&pr) + o.count(&none)
          sum += o.opt(1) + o.opt { |x| x } + o.opt(3) { |x| x + 1 }
          i += 1
        end
        [sum, o.each { }, o.each.class, o.each.to_a]
        "##,
        r##"
        class DyGuards
          def guard; return 0 unless defined?(yield); yield 1; end
          def tern; defined?(yield) ? 1 : 0; end
          def outer(&b); guard(&b) + tern(&b); end
          def twice
            r = 0
            2.times { |i| r += defined?(yield) ? yield(i) : 100 }
            r
          end
          def count
            r = 0
            3.times { r += defined?(yield) ? 1 : 10 }
            r
          end
          def opt(a = defined?(yield) ? 5 : 7)
            defined?(yield) ? yield(a) : a
          end
          def each
            return to_enum(:each) unless defined?(yield)
            yield 1
            yield 2
            self.class
          end
        end
        "##,
    );
}

/// The block of a frame that has moved to the heap, and of a method that has
/// returned.
#[test]
fn defined_yield_in_captured_frames() {
    run_test_with_prelude(
        r##"
        o = DyCaptured.new
        r = nil
        60.times do
          a, b = o.pr { 1 }, o.pr
          c, d = o.bi { 1 }, o.bi
          r = [a.call, b.call, a.call { 2 }, b.call { 2 }, c, d, o.lp { 1 }, o.lp]
        end
        r
        "##,
        r##"
        class DyCaptured
          def pr; proc { defined?(yield) }; end
          def bi; b = binding; [defined?(yield), b.eval("defined?(yield)")]; end
          def lp
            x = 0
            keep = proc { x }
            n = 0
            30.times { x += 1; n += 1 if defined?(yield) }
            [n, keep.call]
          end
        end
        "##,
    );
}

/// `defined?` answers with one frozen US-ASCII String per answer.
#[test]
fn defined_answers_are_shared() {
    run_test_with_prelude(
        r##"
        o = DyAnswers.new
        r = nil
        60.times do
          r = %i[sup iv gv nth cv const meth lv asgn slf nl t f ex].map do |m|
            s = o.send(m)
            [m, s, s.encoding.to_s, s.frozen?, s.equal?(o.send(m))]
          end
          y = o.yi { 1 }
          pr = proc { 1 }
          r << [y, y.encoding.to_s, y.frozen?, y.equal?(o.yi { 2 }), y.equal?(o.yi(&pr)), y.equal?(o.yi2 { 3 })]
          r << [o.gv.equal?(o.gv2), (o.yi { 1 } << "x" rescue $!.class)]
        end
        r
        "##,
        r##"
        class DyBase; def sup; end; end
        class DyAnswers < DyBase
          @@cv = 1
          $dy_gv = 1
          def initialize; @iv = 1; end
          def sup; defined?(super); end
          def yi; defined?(yield); end
          def yi2; defined?(yield); end
          def iv; defined?(@iv); end
          def gv; defined?($dy_gv); end
          def gv2; defined?($stdout); end
          def nth; "a" =~ /(a)/; defined?($1); end
          def cv; defined?(@@cv); end
          def const; defined?(String); end
          def meth; defined?(puts); end
          def lv; x = 1; defined?(x); end
          def asgn; defined?(x = 1); end
          def slf; defined?(self); end
          def nl; defined?(nil); end
          def t; defined?(true); end
          def f; defined?(false); end
          def ex; defined?(1); end
        end
        "##,
    );
}

/// The source encoding does not reach the answer.
#[test]
fn defined_answer_ignores_source_encoding() {
    run_test_once(
        r##"
        ["UTF-8", "EUC-JP", "ASCII-8BIT", "US-ASCII"].map { |e|
          eval("# encoding: #{e}\ndefined?(String)").encoding.to_s
        }
        "##,
    );
}
