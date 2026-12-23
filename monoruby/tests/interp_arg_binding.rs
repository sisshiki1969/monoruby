//! Argument binding of a call made by the interpreter.
//!
//! A call site in interpreted code binds its arguments in one of three
//! places:
//!
//! - in line, when the site passes positional arguments only and the
//!   callee takes required parameters only, as many as there are values;
//! - in line again (`JitModule::vm_bind_args`), when such a site calls a
//!   method or a native function with optional parameters, keyword
//!   parameters that all have a default, or a `&block` parameter, or
//!   yields another count of values to a block with required parameters
//!   only;
//! - in `runtime::args::set_frame_arguments`, whose first two shapes
//!   (positional arguments only; positional arguments and literal `k: v`
//!   pairs) go straight to the slots.
//!
//! These tests pin each of those for the counts on both sides of every
//! limit, and the errors of the calls none of them binds. The call sites
//! are at the top level of the script, which stays interpreted.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
    def o1(a, b = 1) = [a, b]
    def o2(a, b = a + 1, c = b * 2) = [a, b, c]
    def o0(a = :x, b = :y) = [a, b]
    def po(a, b = 1, c) = [a, b, c]
    def rs(a, *r) = [a, r]
    def k1(a, k: 1) = [a, k]
    def k2(a, b = 2, k: a + b, l: k.to_s) = [a, b, k, l]
    def konly(k: 1, l: 2) = [k, l]
    def kreq(a, k:, l: 5) = [a, k, l]
    def krest(a, k: 1, **r) = [a, k, r]
    def knil(a, b = 2, **nil) = [a, b]
    def bp(a, &b) = [a, b.nil?]
    def bpo(a, b = 7, k: 8, &c) = [a, b, k, c ? c.call : nil]
    def err
      yield
    rescue ArgumentError, TypeError => e
      [e.class.to_s, e.message]
    end
    def y0 = yield
    def y1 = yield(1)
    def y2 = yield(1, 2)
    def y3 = yield(1, 2, 3)
    def ya = yield([4, 5])
    def yk = yield(1, k: 2)
    class C
      def initialize(a, b = 2, k: 3)
        @v = [a, b, k]
      end
      attr_reader :v
    end
"##;

/// Optional parameters: every count from the required one up to the
/// last optional one, defaults that read the parameters before them.
#[test]
fn optional_parameters() {
    run_test_with_prelude(
        r##"
        [o1(1), o1(1, 2), o2(1), o2(1, 5), o2(1, 5, 6), o0, o0(1), o0(1, 2),
         po(1, 2), po(1, 2, 3), rs(1), rs(1, 2, 3), knil(1), knil(1, 3),
         C.new(1).v, C.new(1, 5).v]
        "##,
        PRELUDE,
    );
}

/// A count outside the accepted range is the runtime binder's to report.
#[test]
fn optional_parameters_wrong_count() {
    run_test_with_prelude(
        r##"
        [err { o1 }, err { o1(1, 2, 3) }, err { o0(1, 2, 3) }, err { o2 },
         err { o2(1, 2, 3, 4) }, err { po(1) }, err { po(1, 2, 3, 4) },
         err { k1 }, err { k1(1, 2) }, err { bp }, err { bp(1, 2) },
         err { knil }, err { knil(1, 2, 3) }, err { C.new }, err { C.new(1, 2, 3) }]
        "##,
        PRELUDE,
    );
}

/// Keyword parameters handed no keyword, and a `&block` parameter with
/// and without a block.
#[test]
fn keyword_and_block_parameters_left_out() {
    run_test_with_prelude(
        r##"
        [k1(1), k2(1), k2(1, 3), konly, krest(1), bp(3), bpo(1), bpo(1, 2),
         (bp(3) { }), (bpo(1) { 9 }), (bpo(1, 2) { 9 }), bp(4, &nil),
         bpo(1, &-> { 5 })]
        "##,
        PRELUDE,
    );
}

/// Literal keywords: all of them, some, in another order, into a
/// `**rest`, with no parameter to take them.
#[test]
fn literal_keywords() {
    run_test_with_prelude(
        r##"
        [k1(1, k: 2), k2(1, k: 3), k2(1, l: "x"), k2(1, 4, l: "x", k: 9),
         konly(l: 1), konly(l: 1, k: 2), konly(k: 5),
         kreq(1, k: 2), kreq(1, l: 3, k: 2),
         krest(1, k: 2), krest(1, z: 3), krest(1, z: 3, k: 4, y: 5),
         bpo(1, k: 2), bpo(1, 3, k: 2), (bpo(1, k: 2) { 9 }),
         o1(1, k: 2), rs(1, k: 2), o0(k: 1), C.new(1, k: 9).v, C.new(1, 4, k: 9).v]
        "##,
        PRELUDE,
    );
}

/// The errors of a call with literal keywords: a missing one comes
/// before an unknown one, and the unknown ones are all named.
#[test]
fn literal_keywords_errors() {
    run_test_with_prelude(
        r##"
        [err { kreq(1) }, err { kreq(1, l: 3) }, err { kreq(1, m: 1) },
         err { kreq(1, k: 1, m: 2, n: 3) }, err { k1(1, z: 2) },
         err { k1(1, z: 2, k: 3, y: 4) }, err { konly(1) }, err { konly(1, k: 2) },
         err { bp(1, k: 2) }, err { knil(1, k: 2) }, err { k1(k: 2) },
         err { C.new(1, z: 2) }, err { krest(k: 2) }]
        "##,
        PRELUDE,
    );
}

/// A key written twice: the later pair is the one passed, to a keyword
/// parameter and to a `**rest` alike.
#[test]
fn literal_keywords_repeated() {
    run_test_with_prelude(
        r##"
        $VERBOSE = nil
        [eval("k1(1, k: 2, k: 3)"), eval("konly(l: 1, k: 2, l: 3)"),
         eval("krest(1, z: 1, k: 2, z: 3, k: 4)"), eval("krest(1, z: 1, y: 2, z: 3)")]
        "##,
        PRELUDE,
    );
}

/// Native functions with optional arguments, the shape most calls that
/// miss the first in-line binding have.
#[test]
fn native_optional_arguments() {
    run_test_with_prelude(
        r##"
        [[1, 2, 3].first, [1, 2, 3].first(2), [1, 2, 3].last, [1, 2, 3].last(2),
         1.5.round, 1.25.round(1), 15.round(-1), Integer("12"), Integer("12", 8),
         "a b".split, "a,b".split(","), "a,b,c".split(",", 2),
         "abc".center(7), "abc".center(7, "*"), "abc".ljust(5), "abc".ljust(5, "."),
         [3, 1, 2].max, [3, 1, 2].max(2), 10.digits, 10.digits(2),
         [1, 2, 3].sum, [1, 2, 3].sum(10), [1, [2, [3]]].flatten, [1, [2, [3]]].flatten(1),
         "abc".start_with?, "abc".start_with?("a"), [1, 2].join, [1, 2].join("-"),
         Integer("z", exception: false), 1.5.round(half: :even), 2.5.round(half: :even),
         err { [1].first(1, 2) }, err { 1.5.round(1, 2) }, err { "a".center },
         err { Integer() }, err { [1].first("a") }]
        "##,
        PRELUDE,
    );
}

/// A block with required parameters only handed another count of
/// values: the excess is dropped, the parameters left over are nil. One
/// value for several parameters is spread when it is an Array.
#[test]
fn block_handed_another_count() {
    run_test_with_prelude(
        r##"
        [y0 { |a| a }, y0 { |a, b| [a, b] }, y1 { |a| a }, y2 { |a| a },
         y3 { |a| a }, y3 { |a, b| [a, b] }, y2 { |a, b, c| [a, b, c] },
         y2 { |a, b, c, d| [a, b, c, d] }, y1 { |a, b| [a, b] },
         ya { |a, b| [a, b] }, ya { |a| a }, ya { |a, b, c| [a, b, c] },
         y3 { |a, b = 9| [a, b] }, y1 { |a, b = 9| [a, b] }, y2 { |a, *r| [a, r] },
         y0 { |a, k: 3| [a, k] }, y2 { |a, k: 3| [a, k] }, yk { |a, k: 0| [a, k] },
         yk { |a, b| [a, b] }, yk { |a| a }, y2 { 7 }, y0 { 8 }]
        "##,
        PRELUDE,
    );
}

/// What a `yield` reaches that is not a block literal: a lambda keeps
/// its arity, a Method its own parameters.
#[test]
fn yield_to_lambdas_and_methods() {
    run_test_with_prelude(
        r##"
        l1 = ->(a) { a }
        l2 = ->(a, b) { a + b }
        lo = ->(a, b = 5) { [a, b] }
        [y1(&l1), y2(&l2), y1(&lo), y2(&lo), err { y2(&l1) }, err { y0(&l1) },
         err { y3(&l2) }, err { y3(&lo) }, y2(&method(:o1)), y1(&method(:o1)),
         err { y3(&method(:o1)) }, err { y0(&method(:o1)) }, y1(&method(:k1)),
         y1(&:to_s), y2(&proc { |a| a }), y1(&proc { |a, b| [a, b] })]
        "##,
        PRELUDE,
    );
}

/// The slots the in-line binding leaves unset are marked by a collection
/// that the callee's defaults run into.
#[test]
fn unset_slots_survive_a_collection() {
    run_test_with_prelude(
        r##"
        def g1(a, b = (GC.start; a + "b"), k: b + "k") = [a, b, k]
        def g2(a, b = "x" * 3, c = (GC.start; b + a), &d) = [a, b, c]
        r = []
        3.times do |i|
          r << g1(i.to_s) << g1(i.to_s, "c") << g1(i.to_s, k: "z") << g2(i.to_s) << g2(i.to_s, "y")
        end
        r
        "##,
        PRELUDE,
    );
}

/// A method redefined with another shape is bound by its new shape at
/// the same call site.
#[test]
fn redefined_with_another_shape() {
    run_test_with_prelude(
        r##"
        r = []
        eval("def rd(a) = [:req, a]")
        3.times { r << rd(1) }
        eval("def rd(a, b = 2) = [:opt, a, b]")
        3.times { r << rd(1) }
        eval("def rd(a, k: 3) = [:kw, a, k]")
        3.times { r << rd(1) << rd(1, k: 4) }
        eval("def rd(a, k:) = [:kwreq, a, k]")
        3.times { r << err { rd(1) } << rd(1, k: 4) }
        eval("def rd(a, *b) = [:rest, a, b]")
        3.times { r << rd(1) << rd(1, k: 4) }
        r
        "##,
        PRELUDE,
    );
}
