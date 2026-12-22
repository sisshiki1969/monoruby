extern crate monoruby;
use monoruby::tests::*;

// `String#gsub` with a block (#2680). The walk keeps one MatchData for
// all of its matches while the block takes none as an object (CRuby's
// `MATCH_BUSY`), a String pattern is searched for literally as CRuby's
// `rb_pat_search0` searches for it, and the search resumes after a
// match the way `str_gsub` resumes it.

/// A block that reads `$~` gets a MatchData of its own for that match:
/// the ones it kept are not rewritten by the matches that follow, and
/// `$~` after the walk is the last match, in an object of its own.
#[test]
fn a_match_data_the_block_took_is_not_rewritten() {
    run_test(
        r##"
        md = ->(m) { m && [m[0], m.pre_match, m.post_match, m.begin(0), m.end(0), m.to_a, m.regexp.inspect, m.string] }
        res = []
        ["b", /b/, /(b)(c)?/].each do |pat|
          a = []
          r = "abcabxab".gsub(pat) { a << $~; "-" }
          res << [r, a.map(&md), a.map(&:object_id).uniq.size, md.($~), a.any? { _1.equal?($~) }]
          a = []
          "abcabxab".gsub(pat) { a << Regexp.last_match; "-" }
          res << [a.map(&md), a.map(&:object_id).uniq.size]
        end
        res
        "##,
    );
}

/// Taken in some turns only: the kept ones stay what they were, whether
/// the turn before or after reused its MatchData.
#[test]
fn a_match_data_taken_in_some_turns_only() {
    run_test(
        r##"
        res = []
        ["ab", /a(b)/].each do |pat|
          [->(i) { i.odd? }, ->(i) { i.even? }, ->(i) { i % 3 == 0 }, ->(i) { i == 1 }, ->(i) { i == 6 }].each do |take|
            a = []
            i = 0
            r = "ab.ab.ab.ab.ab.ab".gsub(pat) { i += 1; a << $~ if take.(i); $& + $`.size.to_s }
            res << [r, a.map { [_1.begin(0), _1.pre_match, _1.post_match, _1.to_a] }, a.map(&:object_id).uniq.size, $~.begin(0), $~.to_a]
          end
        end
        res
        "##,
    );
}

/// Reading groups and offsets takes no MatchData, and every turn reads
/// its own match — also the character offsets a multibyte subject
/// caches per MatchData.
#[test]
fn groups_and_offsets_of_every_turn() {
    run_test(
        r##"
        res = []
        a = []
        r = "k1=v1;k2=v2;k3=".gsub(/(?<k>\w)(\d)=(\w\d)?/) {
          a << [$&, $`, $', $1, $2, $3, $+, $~[:k], Regexp.last_match(1), Regexp.last_match(-1), Regexp.last_match(9), Regexp.last_match(:k)]
          "#$3#$1"
        }
        res << [r, a]
        a = []
        r = "あいあいあい".gsub(/い/) { a << [$~.begin(0), $~.end(0), $~.offset(0), $~.byteoffset(0), $`]; "イ" }
        res << [r, a]
        a = []
        r = "あいあいあい".gsub("い") { a << [$~.begin(0), $~.end(0), $~.offset(0), $~.byteoffset(0), $', $~.regexp.inspect]; "イ" }
        res << [r, a, $~.begin(0)]
        res
        "##,
    );
}

/// The block's own matches replace `$~` for the rest of its turn; the
/// next turn's `$~` is the walk's again, and so is `$~` afterwards.
#[test]
fn the_block_matches_something_of_its_own() {
    run_test(
        r##"
        res = []
        ["-", /-/].each do |pat|
          res << ["a-b-c".gsub(pat) { "xyz" =~ /y/; $~[0] + $` }, $~[0], $~.pre_match]
          i = 0
          a = []
          res << ["a-b-c-d".gsub(pat) { i += 1; "xyz" =~ /y/ if i == 2; a << $~[0] << $`; "+" }, a, $~.pre_match]
          res << ["a,b;c,d;e".gsub(pat == "-" ? ";" : /;/) { "<" + "p,q".gsub(",") { $& + $` } + $& + $` + ">" }, $~.pre_match]
          s = "aXbXc"
          res << [s.gsub("X") { s.gsub(/X/) { $` } + $` }, $~.pre_match]
          a = []
          "a-b-c".gsub(pat) { a << $~; "p.q".gsub(".") { a << $~; "!" }; a << $~; "" }
          res << a.map { [_1[0], _1.pre_match] } << a.map(&:object_id).uniq.size
        end
        res
        "##,
    );
}

/// Leaving the walk early: `$~` is the match the block was called for.
#[test]
fn break_and_raise_out_of_the_walk() {
    run_test(
        r##"
        res = []
        ["b", /b/].each do |pat|
          res << ["abcabc".gsub(pat) { break 42 }, $~.pre_match]
          i = 0
          r = "abcabc".gsub(pat) { i += 1; break $~ if i == 2; "x" }
          res << [r.pre_match, $~.pre_match, r.equal?($~)]
          begin
            i = 0
            "abcabc".gsub(pat) { i += 1; raise "boom" if i == 2; "x" }
          rescue => e
            res << [e.message, $~.pre_match]
          end
          res << "abcabc".gsub(pat) { next "N" }
        end
        res
        "##,
    );
}

/// `ObjectSpace.each_object` hands MatchData out too, and one it handed
/// out is the walk's no longer. (CRuby rewrites the object it handed
/// out, so this is not compared with it.)
#[test]
fn each_object_takes_the_match_data() {
    let res = run_test_no_result_check(
        r##"
        kept = []
        "a-b-c-d".gsub("-") {
          ObjectSpace.each_object(MatchData) { |m| kept << m if m.string == "a-b-c-d" && !kept.any? { _1.equal?(m) } }
          ""
        }
        r = kept.map { _1.pre_match }.sort
        ok = r == ["a", "a-b", "a-b-c"]
        $stderr.puts r.inspect unless ok
        ok ? 0 : 1
        "##,
    );
    assert_eq!(res.try_fixnum(), Some(0));
}

/// A String pattern is looked for literally: only at a character head
/// of the receiver (the `A` inside Shift_JIS `"\x83A"` is no match), in
/// a receiver that is broken in its encoding too, and the result takes
/// its encoding from the pieces as they come.
#[test]
fn a_string_pattern_is_searched_for_literally() {
    run_test(
        r##"
        d = ->(s) { [s.b, s.encoding.to_s, s.valid_encoding?] }
        t = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
        sj = "\x83A\x83A A\x82\xa0".dup.force_encoding("Shift_JIS")
        eu = "\xa4\xa2a\xa4\xa2".dup.force_encoding("EUC-JP")
        bi = "a\xffb\xff".b
        l1 = "a\xe9b\xe9".dup.force_encoding("ISO-8859-1")
        res = []
        [sj, eu, bi, l1, "a\xffb-c", "あaいa", "a-b".dup.force_encoding("US-ASCII")].each do |s|
          ["", "A", "a", "-", "\xff".b, s[0], s[-1], s, s + s].each do |pat|
            res << t.() {
              a = []
              r = s.gsub(pat) { a << [$~.begin(0), $~.byteoffset(0), d.($&), d.($`), d.($')]; "." }
              [d.(r), a, $~ && [$~.byteoffset(0), d.($~.string), $~.regexp.source.b]]
            }
          end
        end
        res
        "##,
    );
}

/// What the block answers is appended under its own encoding, and a
/// non-String through its `to_s`.
#[test]
fn the_result_settles_its_encoding_from_the_pieces() {
    run_test(
        r##"
        d = ->(s) { [s.b, s.encoding.to_s, s.valid_encoding?, s.ascii_only?] }
        t = ->(&b) { begin; d.(b.call); rescue => e; [e.class, e.message]; end }
        o = Object.new
        def o.to_s = "OBJ"
        res = []
        ["a-b", "あ-い", "a-b".b, "a\xffb-".b, "a-b".encode("UTF-16LE"), "a-b".dup.force_encoding("US-ASCII"), "a-b".dup.force_encoding("EUC-JP")].each do |s|
          ["-", "-".b, "-".encode("UTF-16LE")].each do |pat|
            ["+", "＋", "\xff".b, "+".encode("UTF-16LE"), "\xe9".dup.force_encoding("ISO-8859-1"), "", 1, nil, :sym, o].each do |rep|
              res << t.() { s.gsub(pat) { rep } }
            end
          end
        end
        res
        "##,
    );
}

/// The receiver and the pattern while the walk is on: a receiver the
/// block changed is `RuntimeError`, `gsub!` writes the result back, and
/// a miss leaves `$~` nil.
#[test]
fn the_receiver_during_and_after_the_walk() {
    run_test(
        r##"
        t = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
        res = []
        ["o", /o/].each do |pat|
          res << t.() { s = +"hello world"; s.gsub(pat) { s << "x"; "0" } }
          res << t.() { s = "hello world " * 20; s.gsub(pat) { s << "x"; "0" } }
          res << t.() { s = +"hello world"; s.gsub!(pat) { s.clear; "0" } }
          res << t.() { s = +"hello world"; r = s.gsub!(pat) { "0" }; [s, r.equal?(s), $~.pre_match] }
          res << t.() { s = +"hello"; "zz" =~ /z/; [s.gsub!("q") { "0" }, s, $~] }
          res << t.() { s = "hello"; "zz" =~ /z/; r = s.gsub("q") { "0" }; [r, r.equal?(s), r.frozen?, $~] }
          res << t.() { "a.b".freeze.gsub!(pat == "o" ? "." : /\./) { "-" } }
          res << t.() { r = "a.b.c".freeze.gsub(".") { $` }; [r, r.frozen?] }
          res << t.() { c = Class.new(String); r = c.new("foo").gsub(pat) { "0" }; [r, r.class] }
        end
        res
        "##,
    );
}

/// Where the search resumes (`str_gsub`): at the end of a match, and
/// one character past an empty one — so an empty match right after a
/// match that took something is a match. The block form and the Hash
/// form with a default proc used to skip it.
#[test]
fn an_empty_match_right_after_a_match() {
    run_test(
        r##"
        h = Hash.new { |_, k| "<#{k}>" }
        res = []
        ["ab a b", "aaa", "abc", "", "あaいa", "ba", "a\nb\n"].each do |s|
          [/(a)?(b)?/, /a*/, /b?/, /x*/, //, /^/, /$/, /(?=a)/, /a|/, /あ?/, /(?<=a)/].each do |re|
            a = []
            r = s.gsub(re) { a << [$~.begin(0), $~.end(0), $`]; "[#{$&}]" }
            res << [r, a, $~ && $~.begin(0), s.gsub(re, h), s.gsub(re, "-")]
            x = s.dup
            res << [x.gsub!(re) { "." }, x]
          end
        end
        sj = "\x83A\x83A A".dup.force_encoding("Shift_JIS")
        [/A?/, /./, //].each do |re|
          a = []
          r = sj.gsub(re) { a << $~.byteoffset(0); "." }
          res << [r.b, a, sj.gsub(re, Hash.new { |_, k| "<#{k.bytesize}>" }).b]
        end
        res
        "##,
    );
}

/// Walks long enough for the collector to run while the walk holds its
/// MatchData only in its own slot (the block has replaced `$~`).
#[test]
fn the_walk_keeps_its_match_data_alive() {
    run_test_once(
        r##"
        res = []
        ["b", /b/].each do |pat|
          s = "ab" * 400
          junk = []
          i = 0
          r = s.gsub(pat) {
            i += 1
            "xyz" =~ /y/ if i.odd?
            junk << ("j" * 200)
            GC.start if i % 100 == 0
            i.odd? ? $~[0] : $`[-1]
          }
          res << [r.size, r[0, 12], $~.begin(0), $~.pre_match.size, $~.string.size]
        end
        res
        "##,
    );
}
