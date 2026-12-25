//! #3159: `$~` in the block of `String#split` with a Regexp is the match
//! that ended the field, whatever the block matches itself; after the
//! walk it is the last search's outcome.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
# Strings in any encoding, as text the harness can hand over.
def plain(x)
  case x
  when Array then x.map { plain(_1) }
  when String then x.encoding == Encoding::UTF_8 ? x : [x.encoding.name, x.b.dump]
  else x
  end
end
# `$~` at each yield, after the split, and after one cut short.
def walk(s, *sep, &inner)
  "q" =~ /q/
  seen = []
  res = s.split(*sep) do |f|
    seen << [f, $~ && [$~[0], $~.pre_match, $~.post_match, $~.captures], $&, $1]
    inner&.call(f)
    "zzz" =~ /z/ if inner
  end
  after = $&
  "q" =~ /q/
  s.split(*sep) { |f| break }
  cut = $&
  "q" =~ /q/
  s.split(*sep) { |f| raise "x" } rescue 0
  raised = $&
  "q" =~ /q/
  fields = s.split(*sep)
  [seen, res.equal?(s), after, cut, raised, fields, $~ && [$~[0], $~.pre_match]]
end
"##;

/// The issue's script.
#[test]
fn a_match_in_the_block_does_not_leak() {
    run_test(
        r##"
        re = /\d/
        seen = []
        "a1b2c".split(re) do |field|
          seen << [field, $&]
          "x3y".split(re, 2) if field == "a"
        end
        [seen, $&]
        "##,
    );
}

#[test]
fn backref_at_each_yield() {
    run_test_with_prelude(
        r##"
        args = [
          ["a1b2c", /\d/], ["a1b2c", /\d/, 2], ["a1b2c", /\d/, -1], ["a1b2c", /\d/, 1],
          ["a1b2c1", /\d/], ["a1b2c1", /\d/, -1], ["1a", /\d/], ["111", /1/],
          ["a11b", /1/], ["a11", /1/], ["a11b", /1/, -1], ["abc", /z/], ["", /z/],
          ["a12b", /(\d)(\d)/], ["a1b2c", /(\d)|(z)/], ["a(1)b(2)c", /\((\d)\)/],
          ["abc", /x*/], ["abc", /x*/, 2], ["abc", /x*/, -1], ["a, b,c", /,\s*/],
          ["あ1い2う", /\d/], ["あいう", /(?=い)/],
          ["あ1い2う".encode("EUC-JP"), /\d/], ["\xff1\xfe2".b, /\d/],
        ]
        args.map { |a| plain([walk(*a), walk(*a) { "x3y".split(/3/, 2) }]) }
        "##,
        PRELUDE,
    );
}

/// These separators are not searched for as a Regexp: `$~` is left alone.
#[test]
fn separators_that_do_not_match() {
    run_test_with_prelude(
        r##"
        args = [
          ["a1b2c", "1"], ["a b c"], ["a b c", / /], ["a b c", " "], ["abc", ""], ["abc", //],
          ["a1b".encode("UTF-16LE"), "1".encode("UTF-16LE")], ["a b".encode("UTF-16LE")],
        ]
        args.map { |a| plain([walk(*a), walk(*a) { "x3y".split(/3/, 2) }]) }
        "##,
        PRELUDE,
    );
}

/// The block of another method has its own `$~`.
#[test]
fn a_block_from_elsewhere() {
    run_test_with_prelude(
        r##"
        def pass(s, &b) = [s.split(/\d/, &b).equal?(s), $&]
        "q" =~ /q/
        seen = []
        passed = pass("a1b2c", &->(f) { seen << [f, $&] })
        [passed, seen, $&, "a1b2c".split(/\d/, &:upcase), $&]
        "##,
        PRELUDE,
    );
}
