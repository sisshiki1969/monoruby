extern crate monoruby;
use monoruby::tests::*;

// How keywords reach a callee in three places where the binding differed
// from CRuby's: an implicit `super` of a method with keyword parameters
// and a `**kwrest` (#2818), a lone Array passed together with keywords to
// a block (#2798), a `ruby2_keywords` Hash splatted into `Proc#call`
// of a `**nil` block (#2851), which mistake a call through `send`,
// `Proc#call` or `Method#call` reports when it makes several (#2875), and
// the keywords of `instance_exec` / `class_exec` / `module_exec` (#2873).

/// #2818: an implicit `super` passes a copy of the `**kwrest` with the
/// keyword parameters stored into it, so the `**kwrest`'s keys come
/// first, and a key that is in both keeps its place there and takes the
/// parameter's value.
#[test]
fn implicit_super_passes_the_kwrest_then_the_keyword_parameters() {
    run_test(
        r##"
        class ZsA
          def n(*r, **kw) = [r, kw]
          def pos(*r) = r
          def named(*r, k: 0, **o) = [r, k, o]
          ruby2_keywords def fl(*r) = [r, Hash.ruby2_keywords_hash?(r.last)]
        end
        class ZsB < ZsA
          def n(*a, k: 1, **o) = super
          def pos(*a, k: 1, **o) = super
          def named(*a, k: 1, **o) = super
          def fl(*a, k: 1, **o) = super
        end
        # The `**kwrest` reassigned to a Hash that has the parameters' keys.
        class ZsC < ZsA
          def n(*a, k: 1, j: 2, **o)
            o = {j: 7, y: 1, k: 5}
            super
          end
          def pos(*a, k: 1, j: 2, **o)
            o[:k] = 99
            o[:zz] = 1
            super
          end
        end
        # A parameter reassigned, a required keyword, an anonymous `**`.
        class ZsD < ZsA
          def n(*a, k:, j: k, **o)
            k = 10
            super
          end
          def pos(*a, k: 1, **) = super
          def named(a = 0, k: 1, **o) = super
        end
        res = []
        [ZsB, ZsC, ZsD].each do |c|
          o = c.new
          res << (o.n(1, z: 3) rescue $!.message) << o.n(1, k: 2, z: 3) << o.n(1, z: 3, k: 2)
          res << o.n(k: 4) << o.n(1, j: 5, z: 3, k: 2) << o.n(1, **{"s" => 1}, k: 6)
          res << o.n(1, {z: 3}, k: 7)
          res << o.pos(1, z: 3) << o.pos(1, k: 2, z: 3) << o.pos(z: 3, k: 2)
        end
        o = ZsB.new
        res << o.named(1, z: 3) << o.named(1, z: 3, k: 2) << o.fl(1, z: 3, k: 2) << o.fl(1)
        res << ZsD.new.named(1, z: 3) << ZsD.new.named(z: 3, k: 2)
        res
        "##,
    );
}

/// The same from inside blocks of the method, where the parameters are
/// read through the outer frames, and with only one of the two kinds of
/// keyword parameter, where the window is the method's own locals.
#[test]
fn implicit_super_keywords_from_a_block_and_of_one_kind() {
    run_test(
        r##"
        class ZsE
          def n(*r, **kw) = [r, kw]
        end
        class ZsF < ZsE
          def n(*a, k: 1, j: 2, **o)
            [1].each { o[:q] = 1; return super }
          end
        end
        class ZsG < ZsE
          def n(*a, k: 1, j: 2, **o)
            [1].each { [2].each { k = 11; return super } }
          end
        end
        class ZsH < ZsE
          def n(*a, k: 1, j: 2) = super
        end
        class ZsI < ZsE
          def n(*a, **o) = super
        end
        class ZsJ < ZsE
          def n(*a, k: 1, j: 2)
            [1].each { return super }
          end
        end
        class ZsK < ZsE
          def n(*a, **o)
            [1].each { return super }
          end
        end
        res = []
        [ZsF, ZsG, ZsH, ZsI, ZsJ, ZsK].each do |c|
          o = c.new
          res << o.n(1, j: 3) << o.n(1, j: 5, k: 2) << o.n(k: 4)
          res << (o.n(1, z: 3) rescue [$!.class, $!.message])
          res << (o.n(1, z: 3, k: 2, y: 0) rescue [$!.class, $!.message])
        end
        res
        "##,
    );
}

/// #2798: a call written with keywords spreads no lone Array over a
/// block's parameters, unless the block has required parameters only
/// (which gets the keywords as a trailing Hash, and one value when there
/// is nothing in them).
#[test]
fn a_lone_array_yielded_with_keywords_is_not_spread() {
    run_test(
        r##"
        class KbAry; def to_ary = [1, 2]; def inspect = "KbAry"; end
        def yk(a) = yield(a, k: 2)
        def yh(a, h) = yield(a, **h)
        def ys(a) = yield(*[a], k: 2)
        def ysh(a, h) = yield(*[a], **h)
        def yn(a) = yield(a, **nil)
        def y1(a) = yield(a)
        blocks = [
          proc { |a, b| [a, b] }, proc { |a, | [a] }, proc { |a, (b, c), d| [a, b, c, d] },
          proc { |a, b, &blk| [a, b] }, proc { |a, b = 5| [a, b] }, proc { |a, *r| [a, r] },
          proc { |*r, z| [r, z] }, proc { |a = 1, b = 2| [a, b] },
          proc { |a, b, k: 0| [a, b, k] }, proc { |a, b, **o| [a, b, o] },
          proc { |a = 1, b = 2, k: 0| [a, b, k] }, proc { |a, *r, k: 0| [a, r, k] },
          proc { |a, k: 0| [a, k] }, proc { |a, **o| [a, o] }, proc { |a| [a] },
        ]
        res = []
        [[1, 2], KbAry.new, [[1, 2]], [1], [], 7].each do |x|
          blocks.each do |b|
            res << yk(x, &b) << yh(x, {k: 2}, &b) << yh(x, {}, &b) << ys(x, &b)
            res << ysh(x, {k: 2}, &b) << ysh(x, {}, &b) << yn(x, &b) << y1(x, &b)
          end
        end
        res.inspect
        "##,
    );
}

/// The same through `Proc#call` and its aliases, `send(:call, ..)`, and
/// a `...` forward, which is a call written with keywords. Each is in a
/// method, so that the interpreter (which enters the native `Proc#call`)
/// and the JIT (which compiles the call as a `yield`) are compared.
#[test]
fn a_lone_array_passed_to_proc_call_with_keywords_is_not_spread() {
    run_test(
        r##"
        def ck(pr, a) = pr.call(a, k: 2)
        def ch(pr, a, h) = pr.call(a, **h)
        def cy(pr, a, h) = pr.yield(a, **h)
        def cp(pr, a, h) = pr.(*[a], **h)
        def cs(pr, a, h) = pr.send(:call, a, **h)
        def cf(pr, ...) = pr.call(...)
        def cb(pr, a, h) = pr.call(a, **h) { 1 }
        def c1(pr, a) = pr.call(a)
        blocks = [
          proc { |a, b| [a, b] }, proc { |a, b, &blk| [a, b] }, proc { |a, b = 5| [a, b] },
          proc { |a, *r| [a, r] }, proc { |*r, z| [r, z] },
          proc { |a, b, k: 0| [a, b, k] }, proc { |a, b, **o| [a, b, o] },
          proc { |a = 1, b = 2, k: 0| [a, b, k] }, proc { |a, k: 0| [a, k] },
          lambda { |a, b = 5, k: 0| [a, b, k] },
        ]
        res = []
        [[1, 2], [[1, 2]], [], 7].each do |x|
          blocks.each do |b|
            res << ck(b, x) << ch(b, x, {k: 2}) << ch(b, x, {}) << cy(b, x, {k: 2}) << cy(b, x, {})
            res << cp(b, x, {k: 2}) << cp(b, x, {}) << cs(b, x, {k: 2}) << cs(b, x, {})
            res << cf(b, x) << cf(b, x, k: 2) << cb(b, x, {k: 2}) << cb(b, x, {}) << c1(b, x)
          end
        end
        res
        "##,
    );
}

/// #2851: `Proc#call` of a `**nil` block. A Hash that a `ruby2_keywords`
/// method flagged and a splat passes on stays a positional argument when
/// the block has no rest parameter, and is refused when it has one;
/// keywords written at the call are refused either way. (Called from the
/// top level, so through the native `Proc#call`: a compiled one binds as
/// a `yield` does.)
#[test]
fn proc_call_of_a_nokey_block_with_a_flagged_hash_in_a_splat() {
    run_test_once(
        r##"
        ruby2_keywords def r2k(*a) = a
        fl = r2k(1, k: 9)
        f3 = r2k(1, 2, k: 9)
        cases = [
          -> { proc { |a, **nil| a }.call(*fl) },
          -> { proc { |a, **nil| a }.yield(*fl) },
          -> { proc { |a, **nil| a }.(*fl) },
          -> { proc { |a, **nil| a }[*fl] },
          -> { proc { |a, **nil| a }.send(:call, *fl) },
          -> { proc { |a, b, **nil| [a, b, Hash.ruby2_keywords_hash?(b)] }.call(*fl) },
          -> { proc { |a, b = 5, **nil| [a, b] }.call(*fl) },
          -> { proc { |a, b = 5, **nil| [a, b] }.call(*f3) },
          -> { proc { |a, *r, **nil| [a, r] }.call(*fl) },
          -> { proc { |*r, **nil| r }.call(*fl) },
          -> { lambda { |a, **nil| a }.call(*fl) },
          -> { lambda { |a, b, **nil| [a, b] }.call(*fl) },
          -> { lambda { |a, b, **nil| [a, b] }.send(:call, *fl) },
          -> { lambda { |a, *r, **nil| [a, r] }.call(*fl) },
          -> { proc { |a, b, **nil| [a, b] }.call(1, k: 9) },
          -> { proc { |a, b, **nil| [a, b] }.call(1, **{k: 9}) },
          -> { proc { |a, b, **nil| [a, b] }.call(*[1], k: 9) },
          -> { proc { |a, b, **nil| [a, b] }.call(1, **{}) },
          -> { proc { |a, b, **nil| [a, b] }.call(1, {k: 9}) },
          -> { lambda { |a, b, **nil| [a, b] }.call(1, k: 9) },
        ]
        res = cases.map { |c| (c.call rescue [$!.class, $!.message]) }
        res << fl << Hash.ruby2_keywords_hash?(fl.last)
        "##,
    );
}

/// #2875: a call that reaches its callee through `Proc#call`, `send` or
/// `Method#call` names an unknown keyword last, after a wrong number of
/// positional arguments and after a missing required keyword, as a
/// direct call does.
#[test]
fn an_unknown_keyword_is_reported_after_the_other_argument_errors() {
    run_test(
        r##"
        class KbOrder
          def m0(a, b, k: 0) = [a, b, k]
          def mk(a, b, k:) = [a, b, k]
          def run
            pr = proc { |a, b, k:| [a, b, k] }
            p0 = proc { |a, b, k: 0| [a, b, k] }
            l0 = lambda { |a, b, k: 0| [a, b, k] }
            l1 = lambda { |a, b, k:| [a, b, k] }
            [
              -> { pr.call(1, z: 1) },
              -> { pr.call(1, "s" => 1) },
              -> { pr.call(1, k: 2, z: 1) },
              -> { pr.call(1, z: 1, y: 2, k: 3) },
              -> { p0.call(1, z: 1) },
              -> { p0.call([1, 2], z: 1) },
              -> { l0.call(1, z: 1) },
              -> { l0.call(1, 2, z: 1) },
              -> { l0.call(1, 2, 3, z: 1) },
              -> { l1.call(1, z: 1) },
              -> { l1.call(1, 2, z: 1) },
              -> { l1.call(1, 2, k: 3, z: 1) },
              -> { m0(1, z: 1) },
              -> { mk(1, z: 1) },
              -> { mk(1, 2, z: 1) },
              -> { send(:m0, 1, z: 1) },
              -> { send(:m0, 1, 2, z: 1) },
              -> { send(:mk, 1, z: 1) },
              -> { send(:mk, 1, 2, z: 1) },
              -> { send(:mk, 1, 2, k: 3, z: 1, "s" => 2) },
              -> { method(:mk).call(1, z: 1) },
              -> { method(:mk).call(1, 2, z: 1) },
              -> { method(:m0).to_proc.call(1, z: 1) },
            ].map { |c| (c.call rescue [$!.class, $!.message]) }
          end
        end
        KbOrder.new.run
        "##,
    );
}

/// #2873: `instance_exec`, `class_exec` and `module_exec` pass their
/// keywords on to the block as keywords, for its own parameters to take,
/// refuse or fold into a trailing Hash. A `ruby2_keywords` Hash out of a
/// splat counts as keywords, an empty `**{}` as none.
#[test]
fn exec_methods_pass_their_keywords_to_the_block() {
    run_test(
        r##"
        class KbExec
          def mk(a, k: 0) = [a, k]
          def mr(*a, **o) = [a, o]
          ruby2_keywords def r2k(*a) = a
          def run
            fl = r2k(1, k: 9)
            blocks = [
              proc { |a, k: 0| [self.class, a, k] },
              proc { |a, k:| [a, k] },
              proc { |a, **kw| [a, kw] },
              proc { |a, b| [a, b] },
              proc { |a, b = 5| [a, b] },
              proc { |*r| r },
              proc { |a, **nil| a },
              proc { |a, b = 5, k: 0| [a, b, k] },
              proc { |k: 0| k },
              lambda { |a, k: 0| [self.class, a, k] },
              lambda { |a, k:| [a, k] },
              lambda { |a, b| [a, b] },
              lambda { |*r, **kw| [r, kw] },
              method(:mk).to_proc,
              method(:mr).to_proc,
            ]
            calls = [
              ->(o, m, b) { o.send(m, 1, k: 2, &b) },
              ->(o, m, b) { o.send(m, 1, &b) },
              ->(o, m, b) { o.send(m, 1, z: 3, &b) },
              ->(o, m, b) { o.send(m, k: 2, &b) },
              ->(o, m, b) { o.send(m, 1, {k: 2}, &b) },
              ->(o, m, b) { o.send(m, 1, **{}, &b) },
              ->(o, m, b) { o.send(m, 1, "s" => 2, k: 3, &b) },
              ->(o, m, b) { o.send(m, [1, 2], &b) },
              ->(o, m, b) { o.send(m, [1, 2], k: 2, &b) },
              ->(o, m, b) { o.send(m, [1, 2], **{}, &b) },
              ->(o, m, b) { o.send(m, *fl, &b) },
              ->(o, m, b) { o.instance_exec(1, k: 2, &b) },
              ->(o, m, b) { o.instance_exec(*fl, &b) },
              ->(o, m, b) { o.instance_exec([1, 2], k: 2, &b) },
              ->(o, m, b) { String.class_exec(1, k: 2, &b) },
              ->(o, m, b) { String.module_exec([1, 2], k: 2, &b) },
            ]
            out = []
            blocks.each do |b|
              calls.each do |c|
                [[self, :instance_exec], [KbExec, :class_exec], [KbExec, :module_exec]].each do |o, m|
                  out << (c.call(o, m, b) rescue [$!.class, $!.message])
                end
              end
            end
            out << instance_exec(1, k: 2) { |a, k: 0| [equal?(self), a, k] }
            out << KbExec.class_exec(1, k: 2) { |a, k: 0| [self, a, k] }
            out << KbExec.module_exec(k: 3) { |**kw| kw }
            out << 1.instance_exec(2, k: 3) { |a, k:| self + a + k }
            out << (instance_exec(1, k: 2) rescue [$!.class, $!.message])
            out << (KbExec.class_exec(1, k: 2) rescue [$!.class, $!.message])
            out << (KbExec.module_exec rescue [$!.class, $!.message])
            out << fl << Hash.ruby2_keywords_hash?(fl.last)
            out.inspect
          end
        end
        KbExec.new.run
        "##,
    );
}
