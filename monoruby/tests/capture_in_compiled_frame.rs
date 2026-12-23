use monoruby::tests::*;

// `binding` / `eval` reaching a *compiled* frame in place, through a call
// the JIT did not see as a capture (#2069): the frame's elided objects,
// unboxed Floats and constant-folded locals must be visible to the capture,
// and what `eval` writes must be visible to the frame afterwards. Each
// method runs enough times to be compiled.

const EV: &str = r##"
class Ev
  alias_method :+, :eval
  alias_method :==, :eval
  alias_method :===, :eval
  alias_method :[], :eval
  public :+, :==, :===, :[]
end
O = Ev.new
"##;

/// A registered call site: `send` with a literal name, and a native method
/// calling back (`Array#include?` -> `==`).
#[test]
fn capture_through_a_registered_call_site() {
    run_test_with_prelude(
        r##"
        [by_send(7), by_native(7), float_send(7), const_native(7)]
        "##,
        &format!(
            r##"{EV}
        def by_send(i)
          x = [i, i + 1]
          r = send(:eval, "x")
          [r, x[0]]
        end
        def by_native(i)
          x = [i, i + 1]
          r = [O].include?("x")
          [r, x[0]]
        end
        def float_send(i)
          y = i * 0.5
          y = y + 1.0
          r = send(:eval, "y")
          [r, y]
        end
        def const_native(i)
          k = 3
          y = i * 0.5
          [O].include?("k = 5; y = 1.25")
          [k, y + 1.0]
        end
        "##
        ),
    );
}

/// A call the JIT emits inline: `send` with a dynamic name, and
/// `Method#call`.
#[test]
fn capture_through_an_inline_send() {
    run_test_with_prelude(
        r##"
        [dyn_send(7), method_call(7)]
        "##,
        r##"
        def dyn_send(i)
          k = 3
          y = i * 0.5
          x = [i, i + 1]
          m = :eval
          r = send(m, "k = 5; y = 1.25; x")
          [k, y + 1.0, r, x[0]]
        end
        def method_call(i)
          x = [i, i + 1]
          m = method(:send)
          r = m.call(:eval, "x")
          [r, x[0]]
        end
        "##,
    );
}

/// A frameless runtime helper: a polymorphic operator, `==`, `[]` and
/// `case`/`when` reaching `eval`. The instruction is given back to the
/// interpreter and run again there.
#[test]
fn capture_through_a_frameless_helper() {
    run_test_with_prelude(
        r##"
        r = [O, "s", 1].map do |o|
          [(op(o, 7) rescue nil), eq(o, 7), (idx(o, 7) rescue nil)]
        end
        [r, teq(O, 7), arr_teq(O, 7)]
        "##,
        &format!(
            r##"{EV}
        def op(o, i)
          x = [i, i + 1]
          y = i * 0.5 + 1.0
          r = o + "[x, y]"
          [r, x[0], y]
        end
        def eq(o, i)
          x = [i, i + 1]
          r = (o == "x")
          [r, x[0]]
        end
        def idx(o, i)
          x = [i, i + 1]
          r = o["x"]
          [r, x[0]]
        end
        def teq(o, i)
          x = [i, i + 1]
          r = case "x" when o then :hit else :miss end
          [r, x[0]]
        end
        def arr_teq(o, i)
          x = [i, i + 1]
          r = case "x" when *[o] then :hit else :miss end
          [r, x[0]]
        end
        "##
        ),
    );
}

/// `eval` writes locals of the compiled frame through a frameless helper,
/// and the frame goes on with them; objects stored after the capture
/// survive a GC.
#[test]
fn eval_writes_through_a_frameless_helper() {
    run_test_with_prelude(
        r##"
        write_back(O, 7)
        "##,
        &format!(
            r##"{EV}
        def write_back(o, i)
          x = [i, i + 1]
          y = i * 0.5
          o == "x = [7, 8]; y = 2.5"
          h = {{a: x}}
          GC.start
          [x, y + 1.0, h]
        end
        "##
        ),
    );
}

const SYM: &str = r##"
class Ev
  alias_method :get, :binding
  alias_method :ev, :eval
  alias_method :iev, :instance_eval
  public :get, :ev, :iev
end
S = Ev.new
class Relay
  def initialize(*a) = @a = a
  def each
    i = 0
    while i < @a.size
      yield @a[i], i
      i += 1
    end
    self
  end
end
"##;

/// A `yield` to `&:name` with `name` an alias of `binding` (#2762). The
/// method is called from the yielding frame, with no block frame between,
/// through a runtime helper: `yield x` goes through one, a Proc made by
/// `Symbol#to_proc` or several values through the other. The `yield` is
/// given back to the interpreter and run again there, so what the frame
/// writes after it is in the Binding.
#[test]
fn binding_through_a_yield_to_a_symbol() {
    run_test_with_prelude(
        r##"
        pr = :get.to_proc
        g = Relay.new(S, S)
        out = []
        40.times do
          out << [late(7, &:get), late(7, &pr), by_send(7, &:send), float(7, &:get),
                  elided(7, &:get), literal(7, &:get), in_loop(5, &:get),
                  in_block(7, &:get), g.late(&:get), g.lit(&:get) == [S, "0"],
                  late(7) { 1 }, elided(7, &:itself)]
        end
        out.uniq
        "##,
        &format!(
            r##"{SYM}
        def late(i)
          b = yield(S)
          s = i + 5
          b.is_a?(Binding) ? b.local_variable_get(:s) : s
        end
        def by_send(i)
          b = yield(S, :binding)
          s = i + 1
          b.local_variable_get(:s)
        end
        def float(i)
          y = i * 0.5
          y = y + 1.0
          b = yield(S)
          z = y + 1.0
          [b.local_variable_get(:y), z]
        end
        def elided(i)
          x = [i, i + 1]
          b = yield(S)
          [b.is_a?(Binding) ? b.local_variable_get(:x) : 0, x[0]]
        end
        def literal(i)
          b = yield(S)
          s = i.to_s
          a = [b.local_variable_get(:s), s, i]
          [a, b.local_variable_get(:a)]
        end
        def in_loop(n)
          i = 0
          r = []
          while i < n
            b = yield(S)
            t = i * 2
            r << b.local_variable_get(:t)
            i += 1
          end
          r
        end
        def each2 = (yield 1; yield 2; self)
        def in_block(i)
          t = i
          each2 do |x|
            b = yield(S)
            t += x
            u = t
            return [b.local_variable_get(:t), b.local_variable_get(:u)] if x == 2
          end
        end
        class Relay
          # The binding is of the block's frame.
          def late = each {{ |x, y| b = yield(x); s = 5; return b.local_variable_get(:s) }}
          def lit = each {{ |x, y| s = y.to_s; b = yield(x); return [b.local_variable_get(:x), s] }}
        end
        "##
        ),
    );
}

/// The same `yield`, to an alias of `eval` or `instance_eval`: what the
/// evaluated String writes is what the compiled frame goes on with.
#[test]
fn eval_through_a_yield_to_a_symbol() {
    run_test_with_prelude(
        r##"
        out = []
        40.times do
          out << [write(7, &:ev), write_float(7, &:ev), by_instance_eval(7, &:iev),
                  by_splat(7, &:ev), read(7, &:ev), write(7) { |*| 1 }]
        end
        out.uniq
        "##,
        &format!(
            r##"{SYM}
        def write(i)
          s = i
          k = 3
          yield(S, "s = 42; k = 7")
          [s, k]
        end
        def write_float(i)
          y = i * 0.5
          yield(S, "y = 1.25")
          y + 1.0
        end
        def by_instance_eval(i)
          s = i
          yield(S, "s = 9")
          s
        end
        def by_splat(i)
          s = i
          a = [S, "s = 11"]
          yield(*a)
          s
        end
        def read(i)
          x = [i, i + 1]
          y = i * 0.5
          r = yield(S, "[x, y]")
          [r, x[0], y + 1.0]
        end
        "##
        ),
    );
}

/// Objects still elided at the `yield` (an Array, a Range, a Hash and an
/// instance in locals, a block's `*rest`): nothing builds them in front
/// of a `yield`, so the capture does, through the `yield`'s error exit
/// for `&:name` and at the registered call site for the Proc of a Method
/// object of `eval`.
#[test]
fn elided_objects_at_a_yield_to_a_symbol() {
    run_test_with_prelude(
        r##"
        e = Relay.new(:a, :b)
        g = Relay.new(S, S)
        m = S.method(:ev)
        pr = m.to_proc
        id = proc { |x| x }
        out = []
        40.times do
          out << [range(7, &:get), hash(7, &:get), object(7, &:get), nested(7, &:get),
                  grown(7, &:ev), g.rest_get(&:get).size, g.rest_read(&:get).size,
                  e.rest_ev(&:ev), e.rest_write(&:ev), e.rest_method(&m),
                  e.rest_method(&pr), by_method(7, &m), e.rest_plain(&id),
                  e.rest_plain(&:to_s), e.rest_plain { |x| x }]
        end
        out.uniq
        "##,
        &format!(
            r##"{SYM}
        class P2762
          attr_accessor :x
          def initialize(x) = @x = x
        end
        def range(i) = (r = (i..i + 3); b = yield(S); [b.local_variable_get(:r), r.size])
        def hash(i) = (h = {{a: i, b: i + 1}}; b = yield(S); [b.local_variable_get(:h), h[:a]])
        def object(i) = (pt = P2762.new(i); b = yield(S); [b.local_variable_get(:pt).x, pt.x])
        def nested(i) = (x = [i, i + 1]; y = [x, 2]; b = yield(S); [b.local_variable_get(:y), y[0][1], x[0]])
        def grown(i) = (x = [i, i + 1]; r = yield(S, "x << 3; x"); [r, x])
        def by_method(i) = (pt = P2762.new(i); r = yield("pt.x += 1; pt"); [r.x, pt.x])
        class Relay
          def rest_get = each {{ |*a| b = yield(a.first); return b.local_variable_get(:a) if b }}
          def rest_read = each {{ |*a| s = a.size; b = yield(a.first); return b.local_variable_get(:a) << s << a if b }}
          def rest_ev = (r = []; each {{ |*a| s = a.last; r << yield(S, "a") << s << a.size }}; r)
          def rest_write = (r = []; each {{ |*a| yield(S, "a = [9]"); r << a }}; r)
          def rest_method = (r = []; each {{ |*a| s = a.size; r << yield("a << 1; a") << a << s }}; r)
          def rest_plain = (r = []; each {{ |*a| r << yield(a.first) << a.size }}; r)
        end
        "##
        ),
    );
}
