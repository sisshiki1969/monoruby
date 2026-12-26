//! The crate's tests: those onigmo-regex had (less `\G` pinned apart
//! from the search start, which naraku does not have), and naraku's own.

use super::*;

fn assert_regex(expected: Option<&[&'static str]>, heystack: &str, pattern: &str) {
    assert_regex_with_mode(expected, heystack, pattern, OnigmoOption::None);
}

fn assert_regex_with_mode<'h>(
    expected: Option<&[&'static str]>,
    heystack: &'h str,
    pattern: &str,
    option: u32,
) {
    let actual: Option<Vec<String>> = Regex::new_with_option(pattern, option)
        .unwrap()
        .captures(heystack)
        .unwrap()
        .map(|c| c.iter().flat_map(|s| s.map(|s| s.to_string())).collect());
    assert_eq!(
        expected.map(|s| s.into_iter().map(|c| c.to_string()).collect::<Vec<_>>()),
        actual
    );
}

#[test]
fn test_match() {
    let _ = unsafe { onig_init() };
    // /[a-z[0-9]]/.match("y") # => #<MatchData "y">
    assert_regex(Some(&["y"]), "y", r#"[a-z[0-9]]"#);
    // /[a-z[0-9]]/.match("[") # => nil
    assert_regex(None, "[", r#"[a-z[0-9]]"#);
    // r = /[a-w&&[^c-g]e]/ # ([a-w] かつ ([^c-g] もしくは e)) つまり [abeh-w] と同じ
}

#[test]
fn char_class() {
    let pat = r#"[a-w&&[^c-g]e]"#;
    // r.match("b") # => #<MatchData "b">
    assert_regex(Some(&["b"]), "b", pat);
    // r.match("c") # => nil
    assert_regex(None, "c", pat);
    // r.match("e") # => #<MatchData "e">
    assert_regex(Some(&["e"]), "e", pat);
    // r.match("g") # => nil
    assert_regex(None, "g", pat);
    // r.match("h") # => #<MatchData "h">
    assert_regex(Some(&["h"]), "h", pat);
    // r.match("w") # => #<MatchData "w">
    assert_regex(Some(&["w"]), "w", pat);
    // r.match("z") # => nil
    assert_regex(None, "z", pat);
}

#[test]
fn back_reference() {
    // /(.)(.)\k<-2>\k<-1>/.match("xyzyz") # => #<MatchData "yzyz" 1:"y" 2:"z">
    assert_regex(Some(&["yzyz", "y", "z"]), "xyzyz", r#"(.)(.)\k<-2>\k<-1>"#);
}

#[test]
fn grouping() {
    // /([aeiou]\w){2}/.match("Caenorhabditis elegans") #=> #<MatchData "enor" 1:"or">
    assert_regex(
        Some(&["enor", "or"]),
        "Caenorhabditis elegans",
        r#"([aeiou]\w){2}"#,
    );
    // /[aeiou]\w{2}/.match("Caenorhabditis elegans") #=> #<MatchData "aen">
    assert_regex(Some(&["aen"]), "Caenorhabditis elegans", r#"[aeiou]\w{2}"#);
    // /I(n)ves(ti)ga\2ons/.match("Investigations") # => #<MatchData "Investigations" 1:"n" 2:"ti">
    assert_regex(
        Some(&["Investigations", "n", "ti"]),
        "Investigations",
        r#"I(n)ves(ti)ga\2ons"#,
    );
    // /I(?:n)ves(ti)ga\1ons/.match("Investigations") # => #<MatchData "Investigations" 1:"ti">
    assert_regex(
        Some(&["Investigations", "ti"]),
        "Investigations",
        r#"I(?:n)ves(ti)ga\1ons"#,
    );
}

#[test]
fn subexpression() {
    // /\A(?<a>|.|(?:(?<b>.)\g<a>\k<b+0>))\z/.match("rekxker") # => #<MatchData "rekxker" a:"rekxker" b:"k">
    assert_regex(
        Some(&["rekxker", "rekxker", "k"]),
        "rekxker",
        r#"\A(?<a>|.|(?:(?<b>.)\g<a>\k<b+0>))\z"#,
    );
}

#[test]
fn lookahead() {
    // /(?<=<b>)\w+(?=<\/b>)/.match("Fortune favours the <b>bold</b>") # => #<MatchData "bold">
    assert_regex(
        Some(&["bold"]),
        "Fortune favours the <b>bold</b>",
        r#"(?<=<b>)\w+(?=<\/b>)"#,
    );
    // /<b>\K\w+(?=<\/b>)/.match("Fortune favours the <b>bold</b>") # => #<MatchData "bold">
    assert_regex(
        Some(&["bold"]),
        "Fortune favours the <b>bold</b>",
        r#"<b>\K\w+(?=<\/b>)"#,
    );
}

#[test]
fn options() {
    // /a(?i:b)c/.match("aBc") # => #<MatchData "aBc">
    assert_regex(Some(&["aBc"]), "aBc", r#"a(?i:b)c"#);
    // /a(?i:b)c/.match("abc") # => #<MatchData "abc">
    assert_regex(Some(&["abc"]), "abc", r#"a(?i:b)c"#);
    // /a(?i)bc/.match("aBc") # => #<MatchData "aBc">
    assert_regex(Some(&["aBc"]), "aBc", r#"a(?i)bc"#);
    // /a(?i)bc/.match("aBC") # => #<MatchData "aBC">
    assert_regex(Some(&["aBc"]), "aBc", r#"a(?i)bc"#);
    // /a(?:(?i)bc)d/.match("aBCd") # => #<MatchData "aBCd">
    assert_regex(Some(&["aBCd"]), "aBCd", r#"a(?:(?i)bc)d"#);
    // /a(?:(?i)bc)d/.match("aBCD") # => nil
    assert_regex(None, "aBCD", r#"a(?:(?i)bc)d"#);
    //float_pat = /\A
    //  \d+ # 整数部
    //  (\. # 小数点
    //    \d+ # 小数部
    //  )?  # 小数点 + 小数部 はなくともよい
    //\z/x
    //float_pat.match("3.14") # => #<MatchData "3.14" 1:".14">
    assert_regex_with_mode(
        Some(&["3.14", ".14"]),
        "3.14",
        r##"\A
      \d+   # 整数部
      (\.   # 小数点
        \d+ # 小数部
      )?    # 小数点 + 小数部 はなくともよい
    \z"##,
        OnigmoOption::FreeFormat,
    );
    assert_regex_with_mode(
        Some(&["a3.14", ".14"]),
        "a3.14",
        r##"\A
      A
      \d+   # 整数部
      (\.   # 小数点
        \d+ # 小数部
      )?    # 小数点 + 小数部 はなくともよい
    \z"##,
        OnigmoOption::FreeFormat | OnigmoOption::IgnoreCase,
    );
}

#[test]
fn search_walks_every_match() {
    let text = "Retroactively relinquishing remunerations is reprehensible.";
    let re = Regex::new(r"\b\w{13}\b").unwrap();
    let mut region = Region::new();
    let mut found = vec![];
    let mut pos = 0;
    while let Some(start) = re
        .search_with_region(text.as_bytes(), pos, &mut region)
        .unwrap()
    {
        let (s, e) = region.pos(0).unwrap();
        assert_eq!(start, s);
        found.push((s, e));
        pos = e;
    }
    assert_eq!(vec![(0, 13), (14, 27), (28, 41), (45, 58)], found);
}

#[test]
fn windows_31j_dot_matches_one_char() {
    // /./ compiled under Windows-31J, matched against
    // "\xc3\xe9" (Windows-31J bytes): 0xC3 is a single-byte char
    // (it's outside the 0x81-0x9F / 0xE0-0xFC lead-byte range),
    // so `/./` should match just the first byte `\xc3`.
    let re = Regex::new_bytes_with_encoding(b".", OnigmoOption::None, OnigmoEncoding::Windows_31J)
        .unwrap();
    let caps = re.captures_bytes(b"\xc3\xe9").unwrap().unwrap();
    assert_eq!(caps.at(0), Some(&b"\xc3"[..]));
}

#[test]
fn cjk_code_pages_compiled_but_undeclared_by_onigmo_h() {
    // GBK, CP949, Big5-HKSCS, Big5-UAO and Emacs-Mule are defined in
    // Onigmo's `enc/` but not declared in `onigmo.h`, so they reach
    // the enum through the crate's own `extern` block. `/./` under
    // each takes one whole double-byte character.
    for (enc, bytes) in [
        (OnigmoEncoding::GBK, &b"\xd6\xd0\xce\xc4"[..]),
        (OnigmoEncoding::CP949, &b"\x8c\x63abc"[..]),
        (OnigmoEncoding::Big5_HKSCS, &b"\xa4\xa4\xa4\xe5"[..]),
        (OnigmoEncoding::Big5_UAO, &b"\xa4\xa4\xa4\xe5"[..]),
    ] {
        let re = Regex::new_bytes_with_encoding(b".", OnigmoOption::None, enc).unwrap();
        let caps = re.captures_bytes(bytes).unwrap().unwrap();
        assert_eq!(caps.at(0), Some(&bytes[..2]), "{enc:?}");
    }
    // Emacs-Mule: `0x92` leads a three-byte JIS X 0208 character.
    let re = Regex::new_bytes_with_encoding(b".", OnigmoOption::None, OnigmoEncoding::Emacs_Mule)
        .unwrap();
    let caps = re.captures_bytes(b"\x92\xa4\xa2a").unwrap().unwrap();
    assert_eq!(caps.at(0), Some(&b"\x92\xa4\xa2"[..]));
}

#[test]
fn cesu_8_surrogate_pair_is_one_character() {
    // CESU-8 spells U+1F600 as its two UTF-16 surrogates, each in
    // UTF-8's three-byte form. The pair is one character: `/./`
    // takes all six bytes, and a Unicode property sees the scalar.
    let pair = b"\xed\xa0\xbd\xed\xb8\x80";
    let subject = b"a\xc3\xa9\xed\xa0\xbd\xed\xb8\x80b";
    let enc = OnigmoEncoding::CESU_8;
    let re = Regex::new_bytes_with_encoding(b"\\A..(.)(.)", OnigmoOption::None, enc).unwrap();
    let caps = re.captures_bytes(subject).unwrap().unwrap();
    assert_eq!(caps.at(1), Some(&pair[..]));
    assert_eq!(caps.at(2), Some(&b"b"[..]));
    let re = Regex::new_bytes_with_encoding(b"\\p{Emoji}", OnigmoOption::None, enc).unwrap();
    let caps = re.captures_bytes(subject).unwrap().unwrap();
    assert_eq!(caps.at(0), Some(&pair[..]));
    // The pattern's own bytes are CESU-8 too, and the BMP folds as
    // in UTF-8.
    let re = Regex::new_bytes_with_encoding(
        b"\xc3\x89[\xed\xa0\xbd\xed\xb8\x80]+",
        OnigmoOption::IgnoreCase,
        enc,
    )
    .unwrap();
    let caps = re.captures_bytes(subject).unwrap().unwrap();
    assert_eq!(caps.at(0), Some(&subject[1..9]));
}

#[test]
fn euc_jp_pattern_matches_multibyte() {
    // A single EUC-JP two-byte char (`あ` = 0xa4 0xa2) should be
    // matched by `/./` compiled under EUC-JP as one character
    // (two bytes).
    let re =
        Regex::new_bytes_with_encoding(b".", OnigmoOption::None, OnigmoEncoding::EUC_JP).unwrap();
    let caps = re.captures_bytes(b"\xa4\xa2").unwrap().unwrap();
    assert_eq!(caps.at(0), Some(&b"\xa4\xa2"[..]));
}

#[test]
fn iso_8859_1_matches_bytewise() {
    let re = Regex::new_bytes_with_encoding(b".", OnigmoOption::None, OnigmoEncoding::ISO_8859_1)
        .unwrap();
    // Latin-1 "é" is a single byte 0xE9.
    let caps = re.captures_bytes(b"\xe9x").unwrap().unwrap();
    assert_eq!(caps.at(0), Some(&b"\xe9"[..]));
}

#[test]
fn nested_quantifier_not_reduced() {
    // Bug #17341 (ported from CRuby): a+?* must behave as (a+?)*,
    // not be reduced away. Before the ReduceTypeTable fix the
    // match against "aa" stopped at "a".
    let re = Regex::new("a+?*").unwrap();
    let caps = re.captures("aa").unwrap().unwrap();
    assert_eq!(caps.at(0), Some("aa"));
    let caps = re.captures("").unwrap().unwrap();
    assert_eq!(caps.at(0), Some(""));
    // a+?+ likewise stays unreduced.
    let re = Regex::new("a+?+").unwrap();
    let caps = re.captures("aa").unwrap().unwrap();
    assert_eq!(caps.at(0), Some("aa"));
}

#[test]
fn word_class_matches_join_control() {
    // CRuby >= 3.4 includes Join_Control (U+200C/U+200D) in the
    // word ctype per UTS #18; CR_Word carries the same range now.
    let re = Regex::new("[[:word:]]").unwrap();
    assert!(re.captures("\u{200C}").unwrap().is_some());
    assert!(re.captures("\u{200D}").unwrap().is_some());
    let re = Regex::new(r"\p{Word}").unwrap();
    assert!(re.captures("\u{200C}").unwrap().is_some());
    // Ruby's \w is ASCII-only (OP_ASCII_WORD) — it must NOT be
    // affected by the CR_Word change.
    let re = Regex::new(r"\w").unwrap();
    assert!(re.captures("\u{200C}").unwrap().is_none());
    assert!(re.captures("\u{3042}").unwrap().is_none());
}

#[test]
fn compile_warnings_are_collected() {
    // A{0,1}+ triggers "nested repeat operator '?' and '+' was
    // replaced with '*' in regular expression".
    let re = Regex::new("foo(A{0,1}+)Abar").unwrap();
    assert_eq!(re.warnings().len(), 1, "warnings: {:?}", re.warnings());
    assert!(
        re.warnings()[0].contains("nested repeat operator"),
        "unexpected warning: {:?}",
        re.warnings()
    );
    // The match semantics agree with CRuby.
    let caps = re.captures("fooAAAbar").unwrap().unwrap();
    assert_eq!(caps.at(0), Some("fooAAAbar"));
    assert_eq!(caps.at(1), Some("AA"));
    // A clean pattern collects nothing (and drains stale state).
    let re = Regex::new("abc").unwrap();
    assert!(re.warnings().is_empty());
}

#[test]
fn encoding_is_preserved() {
    let re = Regex::new_bytes_with_encoding(b"a", OnigmoOption::None, OnigmoEncoding::Shift_JIS)
        .unwrap();
    assert_eq!(re.encoding(), OnigmoEncoding::Shift_JIS);
    assert_eq!(re.as_bytes(), b"a");
}

/// `is_linear_time` reads the compiled program, so it answers for the
/// constructs the cache cannot memoize across rather than for how the
/// source happens to be spelled.
#[test]
fn is_linear_time_reports_what_the_cache_can_bound() {
    for pattern in [
        r"abc",
        r"^(a*)*$",
        r"^(a|a)*$",
        // Look-around and atomic groups are memoized, nested or not.
        r"a*(?:(?=a*)a)*b",
        r"a*(?:(?<=a)a*)*b",
        r"(?>a*)*b",
        // A capture inside a *positive look-behind* does not turn it
        // off: only the look-arounds that compile to a push are
        // walked as nested, and this one does not. CRuby answers the
        // same for the same reason.
        r".(?<=(a))",
        // naraku memoizes these too, where Onigmo gave up: a capture
        // inside a look-ahead, and a call that does not recurse.
        r".(?=(a))",
        r"(?<a>a){0}\g<a>",
    ] {
        assert!(
            Regex::new(pattern).unwrap().is_linear_time(),
            "{pattern} should be bounded by the match cache"
        );
    }
    for pattern in [
        // A back-reference: the cache cannot key on it.
        r"(a)\1",
        r"(a+)+\1b",
        r"(?<x>a)\k<x>",
        // A recursive subexpression call.
        r"(a|b\g<1>)c",
        // The absent operator.
        r"(?~abc)",
    ] {
        assert!(
            !Regex::new(pattern).unwrap().is_linear_time(),
            "{pattern} should defeat the match cache"
        );
    }
}

/// The point of the cache: a pattern that used to backtrack
/// exponentially now finishes. Without it, 40 `a` takes longer than
/// any test timeout — the search is one `onig_search` call, so there
/// is nothing to interrupt it either.
#[test]
fn catastrophic_backtracking_is_bounded_by_the_cache() {
    let re = Regex::new(r"^(a*)*$").unwrap();
    for n in [20usize, 40, 100] {
        let subject = "a".repeat(n) + "b";
        assert_eq!(re.search(&subject, 0, subject.len(), None).unwrap(), None);
    }
    // And the same pattern still matches what it should.
    let subject = "a".repeat(100);
    assert_eq!(
        re.search(&subject, 0, subject.len(), None).unwrap(),
        Some(0)
    );
}

/// Turning the cache on must not change an answer. Each of these
/// backtracks enough to cross the threshold that enables it, and the
/// captures still have to come out as they would without it.
#[test]
fn the_cache_does_not_change_captures() {
    let long = "a".repeat(60);
    let cases: &[(&str, &str, Option<&[&str]>)] = &[
        // Exhausts every split of the run before failing, then
        // matches once a `b` is there.
        (r"^(a*)*$", &long, Some(&[&long, ""])),
        (
            r"^(a*)*b$",
            &format!("{long}b"),
            Some(&[&format!("{long}b"), ""]),
        ),
        // A look-around inside the loop, which the cache treats with
        // its extended (two-bit) points.
        (r"^(?:(?=a*)a)*$", &long, Some(&[&long])),
        // An atomic group inside the loop.
        (r"^(?>a*)*$", &long, Some(&[&long])),
        // No match, with a trailing character that cannot match.
        (r"^(a|aa)*$", &format!("{long}b"), None),
    ];
    for (pattern, subject, expected) in cases {
        let re = Regex::new(pattern).unwrap();
        let actual: Option<Vec<String>> = re
            .captures(subject)
            .unwrap()
            .map(|c| c.iter().flat_map(|s| s.map(|s| s.to_string())).collect());
        assert_eq!(
            expected.map(|e| e.iter().map(|s| s.to_string()).collect::<Vec<_>>()),
            actual,
            "{pattern} against {} chars",
            subject.len()
        );
    }
}

#[test]
fn unicode_tables() {
    // naraku's tables are Unicode 18.0 (CRuby 4.0.9's are 17.0).
    assert_eq!("18.0.0", UNICODE_VERSION);
    assert_eq!("18.0", UNICODE_EMOJI_VERSION);
    // CJK Extension G (Unicode 13.0) and H (15.0).
    assert_regex(Some(&["\u{30000}"]), "\u{30000}", r"\p{Han}");
    assert_regex(Some(&["\u{30000}"]), "\u{30000}", r"\p{Age=13.0}");
    assert_regex(Some(&["\u{31350}"]), "\u{31350}", r"\p{Han}");
    assert_regex(Some(&["\u{31350}"]), "\u{31350}", r"\p{Age=15.0}");
    assert_regex(None, "\u{31350}", r"\p{Age=14.0}");
    // U+1FAD0 BLUEBERRIES (13.0), U+1FAE9 (16.0), U+1FAEA (17.0).
    assert_regex(Some(&["\u{1FAD0}"]), "\u{1FAD0}", r"\p{Assigned}");
    assert_regex(Some(&["\u{1FAEA}"]), "\u{1FAEA}", r"\p{Age=17.0}");
    assert_regex(None, "\u{1FAEA}", r"\p{Age=16.0}");
    // Scripts added after 12.1.
    assert_regex(Some(&["\u{10F70}"]), "\u{10F70}", r"\p{Old_Uyghur}");
    assert_regex(Some(&["\u{11F00}"]), "\u{11F00}", r"\p{Kawi}");
    // Emoji property aliases the 12.1 tables did not know.
    assert!(Regex::new(r"\p{EPres}").is_ok());
    assert!(Regex::new(r"\p{ExtPict}").is_ok());
    // Case folding of a pair added in 14.0: U+2C2F / U+2C5F.
    assert_regex_with_mode(
        Some(&["\u{2C5F}"]),
        "\u{2C5F}",
        "\u{2C2F}",
        OnigmoOption::IgnoreCase,
    );
}

/// Unicode 15.1's GB9c: an Indic conjunct (consonant, virama, consonant)
/// is one extended grapheme cluster, as CRuby 4.0.9's `\X` has it.
#[test]
fn extended_grapheme_cluster_joins_indic_conjuncts() {
    let first = |s: &str| {
        Regex::new(r"\A\X")
            .unwrap()
            .find(s)
            .unwrap()
            .map(|(b, e)| s[b..e].to_string())
    };
    // क्ष: KA, VIRAMA (InCB=Linker), SSA.
    assert_eq!(Some("क्ष".to_string()), first("क्ष"));
    // A chain of them, and one followed by a dependent vowel sign.
    assert_eq!(Some("क्क्क".to_string()), first("क्क्कx"));
    assert_eq!(Some("क्षि".to_string()), first("क्षि"));
    // InCB=Extend (a nukta, ZWJ) on either side of the linker.
    assert_eq!(Some("क़्\u{200D}ष".to_string()), first("क़्\u{200D}ष"));
    // Without a linker, or with no consonant after it, nothing joins.
    assert_eq!(Some("क".to_string()), first("कष"));
    assert_eq!(Some("क्".to_string()), first("क्a"));
    // Bengali and Gujarati conjuncts too; a Tamil virama is not a
    // linker (InCB=Extend), so க்ஷ stays two clusters.
    assert_eq!(Some("ক্ষ".to_string()), first("ক্ষ"));
    assert_eq!(Some("ક્ષ".to_string()), first("ક્ષ"));
    assert_eq!(Some("க்".to_string()), first("க்ஷ"));

    // The same in UTF-16LE, whose `[^Control CR LF]` is built by
    // inverting a code-range buffer.
    let utf16 = |s: &str| {
        s.encode_utf16()
            .flat_map(u16::to_le_bytes)
            .collect::<Vec<u8>>()
    };
    let re = |pattern: &str| {
        Regex::new_bytes_with_encoding(&utf16(pattern), OnigmoOption::None, OnigmoEncoding::UTF16LE)
            .unwrap()
    };
    let subject = utf16("क्षa");
    let search = |re: Regex| re.search_bytes(&subject, 0, subject.len(), None).unwrap();
    assert_eq!(Some(0), search(re(r"\A\Xa")));
    assert_eq!(None, search(re(r"\A\X\Xa")));
}

/// `String#rindex`: the start positions are tried from `start` down to 0,
/// and `\G` is at `start`.
#[test]
fn backward_search_is_rindex() {
    let rindex = |pat: &str, s: &str, start: usize| {
        let re = Regex::new(pat).unwrap();
        let mut region = Region::new();
        re.search_backward_with_region(s.as_bytes(), start, &mut region)
            .unwrap()
            .map(|at| (at, region.pos(0).unwrap()))
    };
    // "abcabc".rindex(/b/) => 4, .rindex(/b/, 3) => 1
    assert_eq!(Some((4, (4, 5))), rindex("b", "abcabc", 6));
    assert_eq!(Some((1, (1, 2))), rindex("b", "abcabc", 3));
    assert_eq!(None, rindex("x", "abcabc", 6));
    // The match may run past `start`: "abcabc".rindex(/bca/, 2) => 1
    assert_eq!(Some((1, (1, 4))), rindex("bca", "abcabc", 2));
    // "abcabc".rindex(/\Gc/, 5) => 5, .rindex(/\Gc/, 4) => nil
    assert_eq!(Some((5, (5, 6))), rindex(r"\Gc", "abcabc", 5));
    assert_eq!(None, rindex(r"\Gc", "abcabc", 4));
    // Only character boundaries are tried: "あいあ".rindex(/い/, 7) => 1 (byte 3)
    assert_eq!(Some((3, (3, 6))), rindex("い", "あいあ", 7));
    // An empty match at the end: "abc".rindex(//) => 3
    assert_eq!(Some((3, (3, 3))), rindex("", "abc", 3));
    // search_bytes with to < from goes backward and stops at `to`.
    let re = Regex::new("b").unwrap();
    assert_eq!(Some(4), re.search("abcabc", 6, 0, None).unwrap());
    assert_eq!(None, re.search("abcabc", 3, 2, None).unwrap());
}

#[test]
fn is_match_from_skips_the_groups() {
    let re = Regex::new(r"(b)(c)?").unwrap();
    assert!(re.is_match_from(b"abc", 0).unwrap());
    assert!(re.is_match_from(b"abc", 1).unwrap());
    assert!(!re.is_match_from(b"abc", 2).unwrap());
    assert!(!re.is_match_from(b"abc", 4).unwrap());
    let re = Regex::new(r"\Ab").unwrap();
    assert!(!re.is_match_from(b"ab", 1).unwrap());
}

/// `Regexp.timeout`: the deadline is checked at naraku's interrupt
/// points and the search fails with Onigmo's timeout error.
#[test]
fn deadline_interrupts_a_search() {
    // A back-reference keeps naraku from memoizing this one.
    let re = Regex::new(r"\A(a*)*\1b").unwrap();
    let subject = "a".repeat(5000);
    let _guard = set_timeout(Some(std::time::Duration::from_millis(20)));
    let t = std::time::Instant::now();
    let err = re.find(&subject).unwrap_err();
    assert!(err.is_timeout(), "{err:?}");
    assert_eq!("regexp match timeout", err.message());
    assert!(t.elapsed() < std::time::Duration::from_secs(5));
    drop(_guard);
    // Without a deadline the same matcher still works.
    assert_eq!(Some((0, 1)), re.find("b").unwrap());
}

/// naraku's error codes, said the way CRuby says them.
#[test]
fn compile_errors_use_onigmo_wording() {
    for (pat, msg) in [
        ("(", "end pattern with unmatched parenthesis"),
        ("(?", "end pattern in group"),
        (")", "unmatched close parenthesis"),
        ("*", "target of repeat operator is not specified"),
        ("[b-a]", "empty range in char class"),
        (r"\k<x>", "undefined name <x> reference"),
        (r"\g<2>", "undefined group <2> reference"),
        (r"\p{Foo}", "invalid character property name {Foo}"),
        ("[a-", "premature end of char-class"),
    ] {
        let err = Regex::new(pat).unwrap_err();
        assert_eq!(msg, err.message(), "{pat}");
    }
}

#[test]
fn warnings_use_onigmo_wording() {
    let w = |pat: &str| Regex::new(pat).unwrap().warnings().to_vec();
    assert_eq!(
        vec!["character class has '-' without escape: /[a-b-c]/"],
        w("[a-b-c]")
    );
    assert_eq!(
        vec!["regular expression has ']' without escape: /a]/"],
        w("a]")
    );
    assert_eq!(
        vec!["regular expression has redundant nested repeat operator '*': /(?:a*)+/"],
        w("(?:a*)+")
    );
    assert_eq!(vec!["Unknown escape \\y is ignored: /\\y/"], w(r"\y"));
    assert_eq!(
        vec!["character class has duplicated range: /[-a-]/"],
        w("[-a-]")
    );
    assert!(w("[a-]").is_empty());
}
/// Patterns and the compile error CRuby 4.0.9 gives for each.
const COMPILE_ERRORS: &[(&str, &str)] = &[
    (r##"\x"##, r##"invalid hex escape"##),
    (r##"\xZ"##, r##"invalid hex escape"##),
    (r##"\u"##, r##"too short escape sequence"##),
    (r##"\u{"##, r##"invalid Unicode list"##),
    (r##"\uZZ"##, r##"invalid Unicode escape"##),
    (r##"\u{110000}"##, r##"invalid Unicode range"##),
    (r##"\u{}"##, r##"invalid Unicode list"##),
    (r##"\u{zz}"##, r##"invalid Unicode list"##),
    (r##"\u{41"##, r##"invalid Unicode list"##),
    (r##"\x{110000}"##, r##"invalid hex escape"##),
    (r##"\x{41"##, r##"invalid hex escape"##),
    (r##"\x{}"##, r##"invalid hex escape"##),
    (r##"\M"##, r##"too short meta escape"##),
    (r##"\M-"##, r##"too short meta escape"##),
    (r##"\Mx"##, r##"too short meta escape"##),
    (r##"\C"##, r##"too short control escape"##),
    (r##"\C-"##, r##"too short control escape"##),
    (r##"\cx\c"##, r##"too short control escape"##),
    (r##"\M-\M-a"##, r##"duplicate meta escape"##),
    (r##"\C-\C-a"##, r##"duplicate control escape"##),
    (r##"\777"##, r##"invalid escape code"##),
    (r##"\p{"##, r##"invalid character property name {}"##),
    (r##"\p{Foo"##, r##"invalid character property name {Fo}"##),
    (r##"\p{}"##, r##"invalid character property name {}"##),
    (r##"\p{Foo}"##, r##"invalid character property name {Foo}"##),
    (
        r##"\P{^Foo}"##,
        r##"invalid character property name {Foo}"##,
    ),
    (
        r##"a{2,1}"##,
        r##"upper is smaller than lower in repeat range"##,
    ),
    (r##"*"##, r##"target of repeat operator is not specified"##),
    (r##"?"##, r##"target of repeat operator is not specified"##),
    (r##"+"##, r##"target of repeat operator is not specified"##),
    (r##")"##, r##"unmatched close parenthesis"##),
    (r##"(?z)"##, r##"undefined group option"##),
    (r##"(?i"##, r##"end pattern in group"##),
    (r##"(?"##, r##"end pattern in group"##),
    (r##"(?#abc"##, r##"end pattern in group"##),
    (r##"(?im"##, r##"end pattern in group"##),
    (r##"(?<n>a)(?(n"##, r##"invalid conditional pattern"##),
    (r##"(?(x)a)"##, r##"invalid conditional pattern"##),
    (r##"\g<1a>"##, r##"invalid group name <1a>>"##),
    (r##"\k<1a>"##, r##"invalid group name <1a>"##),
    (r##"(?<1a>x)"##, r##"invalid group name <1a>"##),
    (r##"(?<>x)"##, r##"group name is empty"##),
    (r##"(?<abc"##, r##"invalid group name <abc>"##),
    (r##"(?<"##, r##"end pattern with unmatched parenthesis"##),
    (r##"\k<x>"##, r##"undefined name <x> reference"##),
    (r##"\g<x>"##, r##"undefined name <x> reference"##),
    (r##"\g<2>"##, r##"undefined group <2> reference"##),
    (r##"\k<2>"##, r##"invalid backref number/name"##),
    (r##"\1"##, r##"invalid backref number/name"##),
    (r##"(?(<x>)a)"##, r##"undefined name <x> reference"##),
    (r##"(?(2)a)"##, r##"invalid backref number/name"##),
    (
        r##"(?<n>a)\1"##,
        r##"numbered backref/call is not allowed. (use name)"##,
    ),
    (
        r##"(?<n>a)(?<n>b)\g<n>"##,
        r##"multiplex definition name <n> call"##,
    ),
    (r##"[a-"##, r##"premature end of char-class"##),
    (r##"[b-a]"##, r##"empty range in char class"##),
    (
        r##"[\w-a]"##,
        r##"unmatched range specifier in char-class"##,
    ),
    (r##"[a-\w]"##, r##"char-class value at end of range"##),
    (r##"[]"##, r##"empty char-class"##),
    (r##"[[:foo:]]"##, r##"invalid POSIX bracket type"##),
    (r##"[[:^foo:]]"##, r##"invalid POSIX bracket type"##),
    (r##"a{100001}"##, r##"too big number for repeat range"##),
    (r##"[[:alpha:]"##, r##"premature end of char-class"##),
    (r##"\k<-1>"##, r##"invalid backref number/name"##),
    (r##"\g<-5>"##, r##"invalid backref number/name"##),
    (r##"\g<+1>"##, r##"undefined group <1> reference"##),
    (r##"\g'1"##, r##"invalid group name <1>"##),
    (r##"\k'x'"##, r##"undefined name <x> reference"##),
    (r##"\g'x'"##, r##"undefined name <x> reference"##),
    (r##"\k<"##, r##"group name is empty"##),
    (r##"\k'1a'"##, r##"invalid group name <1a>"##),
    (r##"\g'1a'"##, r##"invalid group name <1a'>"##),
    (r##"\g<+12>"##, r##"undefined group <12> reference"##),
    (r##"(?('x')a)"##, r##"undefined name <x> reference"##),
    (
        r##"(?<n>a)(?(<n>)b|c|d)"##,
        r##"invalid conditional pattern"##,
    ),
    (r##"(a)(?(1)a|b|c)"##, r##"invalid conditional pattern"##),
    (r##"[[:x:]"##, r##"invalid POSIX bracket type"##),
];

/// Patterns and the warnings CRuby 4.0.9 gives for each (with `-W`), joined by ` | `.
const WARNINGS: &[(&str, &str)] = &[
    (
        r##"a**"##,
        r##"regular expression has redundant nested repeat operator '*'"##,
    ),
    (
        r##"a+*"##,
        r##"nested repeat operator '+' and '*' was replaced with '*' in regular expression"##,
    ),
    (
        r##"(?:a+)?"##,
        r##"nested repeat operator '+' and '?' was replaced with '*' in regular expression"##,
    ),
    (
        r##"(?:a?)*"##,
        r##"nested repeat operator '?' and '*' was replaced with '*' in regular expression"##,
    ),
    (
        r##"(?:a??)+"##,
        r##"nested repeat operator '??' and '+' was replaced with '*?' in regular expression"##,
    ),
    (
        r##"(?:a*?)+"##,
        r##"regular expression has redundant nested repeat operator '*?'"##,
    ),
    (
        r##"(?:a{0,1})+"##,
        r##"nested repeat operator '?' and '+' was replaced with '*' in regular expression"##,
    ),
    (
        r##"(?:a{,1})*"##,
        r##"nested repeat operator '?' and '*' was replaced with '*' in regular expression"##,
    ),
    (
        r##"(?:a{1,})?"##,
        r##"nested repeat operator '+' and '?' was replaced with '*' in regular expression"##,
    ),
    (
        r##"[a-b-c]"##,
        r##"character class has '-' without escape"##,
    ),
    (r##"[--a]"##, r##"character class has '-' without escape"##),
    (r##"a]"##, r##"regular expression has ']' without escape"##),
    (r##"\y"##, r##"Unknown escape \y is ignored"##),
    (r##"[\y]"##, r##"Unknown escape \y is ignored"##),
    (r##"[\Q]"##, r##"Unknown escape \Q is ignored"##),
    (r##"[\g]"##, r##"Unknown escape \g is ignored"##),
    (r##"[\k]"##, r##"Unknown escape \k is ignored"##),
    (r##"[\k<]"##, r##"Unknown escape \k is ignored"##),
    (
        r##"[[:alpha:]\g]"##,
        r##"Unknown escape \g is ignored | character class has duplicated range"##,
    ),
    (
        r##"[]\g]"##,
        r##"character class has ']' without escape | Unknown escape \g is ignored"##,
    ),
    (
        r##"[^]\k]"##,
        r##"character class has ']' without escape | Unknown escape \k is ignored"##,
    ),
    (r##"\p"##, r##"invalid Unicode Property \p"##),
    (r##"[\P]"##, r##"invalid Unicode Property \P"##),
    (
        r##"(?:a??)?"##,
        r##"regular expression has redundant nested repeat operator '??'"##,
    ),
    (
        r##"(?:a?){0,}"##,
        r##"nested repeat operator '?' and '*' was replaced with '*' in regular expression"##,
    ),
];

/// Patterns CRuby 4.0.9 compiles without a word.
const QUIET: &[&str] = &[
    r##"^*"##,
    r##"\b*"##,
    r##"[[:]]"##,
    r##"\99999999"##,
    r##"(?<n>a)\g<n>"##,
    r##"(?<a>.)\k<a+1>"##,
    r##"(?:a+?)*"##,
    r##"\Q"##,
    r##"\o"##,
    r##"[\o]"##,
    r##"\g"##,
    r##"\k"##,
    r##"[a[b]\o]"##,
    r##"[a[b]]\Q"##,
    r##"\[\Q"##,
    r##"(?:a+?)?"##,
    r##"[[:alpha:]-]"##,
    r##"a{,2}"##,
];

#[test]
fn compile_errors_match_cruby() {
    for (pat, msg) in COMPILE_ERRORS {
        let err = Regex::new(pat).unwrap_err();
        assert_eq!(*msg, err.message(), "{pat}");
        // The span, when there is one, lies within the pattern.
        if let Some((s, e)) = err.span() {
            assert!(s <= e && e <= pat.len(), "{pat}");
        }
        assert!(err.naraku_code().is_some(), "{pat}");
        assert!(err.naraku_message().is_some(), "{pat}");
        assert!(!err.is_timeout(), "{pat}");
        assert_eq!(*msg, err.to_string(), "{pat}");
    }
    // The few messages a caller looks at by code.
    assert_eq!(
        Some(ONIGERR_END_PATTERN_IN_GROUP as isize),
        Regex::new("(?").unwrap_err().code()
    );
    assert_eq!(None, Regex::new("[[:foo:]]").unwrap_err().code());
}

#[test]
fn warnings_match_cruby() {
    let strip = |w: &String| {
        w.rsplit_once(": /")
            .map_or(w.clone(), |(m, _)| m.to_string())
    };
    for (pat, msg) in WARNINGS {
        let re = Regex::new(pat).unwrap();
        let got: Vec<_> = re.warnings().iter().map(strip).collect();
        assert_eq!(*msg, got.join(" | "), "{pat}");
    }
    for pat in QUIET {
        assert_eq!(0, Regex::new(pat).unwrap().warnings().len(), "{pat}");
    }
}

#[test]
fn onigmo_error_code_texts_cover_the_table() {
    let texts: Vec<_> = (-1300..=0)
        .filter_map(|c| messages::onigmo_error_code_text(c))
        .collect();
    assert!(texts.len() > 50, "{}", texts.len());
    assert_eq!(
        Some("failed to allocate memory"),
        messages::onigmo_error_code_text(ONIGERR_MEMORY as isize)
    );
    assert_eq!(None, messages::onigmo_error_code_text(1));
}

#[test]
fn captures_accessors() {
    let re = Regex::new(r"(\d+)-(x)?(\d+)").unwrap();
    let caps = re.captures("ab 12-34 cd").unwrap().unwrap();
    assert_eq!(4, caps.len());
    let m = caps.get(0).unwrap();
    assert_eq!(
        ("12-34", " cd", 3, 8),
        (m.as_str(), m.post(), m.start(), m.end())
    );
    assert_eq!("12-34", m.to_string());
    assert_eq!(3..8, m.range());
    assert_eq!(Some("12"), caps.at(1));
    assert!(caps.get(2).is_none());
    let mut it = caps.iter();
    assert_eq!((4, Some(4)), it.size_hint());
    it.next();
    assert_eq!(3, it.count());
    assert_eq!(2, caps.iter().filter(|m| m.is_none()).count() + 1);

    let bytes = b"xx 7-8";
    let caps = re.captures_bytes(bytes).unwrap().unwrap();
    assert_eq!(3, caps.offset());
    assert_eq!(4, caps.len());
    assert_eq!(Some(&b"7"[..]), caps.at(1));
    assert_eq!(None, caps.at(2));
    assert_eq!(&bytes[..], caps.heystack());
    let caps = re.captures_bytes_from_pos(b"1-2 3-4", 1).unwrap().unwrap();
    assert_eq!(Some((4, 7)), caps.pos(0));
    let caps = re.rcaptures_bytes_from_pos(b"1-2 3-4", 3).unwrap().unwrap();
    assert_eq!(Some((0, 3)), caps.pos(0));
    let caps = re.rcaptures_from_pos("1-2 3-4", 7).unwrap().unwrap();
    assert_eq!(Some((4, 7)), caps.pos(0));
    assert!(re.rcaptures_from_pos("nothing", 7).unwrap().is_none());
}

#[test]
fn regex_and_region_details() {
    let re = Regex::new_with_option("a(b)", ONIG_OPTION_IGNORECASE).unwrap();
    assert!(format!("{re:?}").contains("pattern: \"a(b)\""));
    assert_eq!(b"a(b)", re.as_bytes());
    assert_eq!(ONIG_OPTION_IGNORECASE, re.option());
    assert_eq!(OnigmoEncoding::UTF8, re.encoding());
    assert_eq!(Some((1, 3)), re.find("xAB").unwrap());
    let mut region = Region::new();
    assert!(region.is_empty());
    assert_eq!(
        Some(1),
        re.search_with_region(b"xab", 0, &mut region).unwrap()
    );
    assert_eq!("Region( [1..3] [2..3] )", format!("{region:?}"));
    region.clear();
    assert_eq!("Region( [] [] )", format!("{region:?}"));
    // Positions past the subject.
    assert!(re.search_bytes(b"ab", 3, 2, None).is_err());
    assert!(re.search_bytes(b"ab", 0, 3, None).is_err());
    assert!(!re.is_match_from(b"ab", 3).unwrap());
    assert_eq!(
        None,
        re.match_at_with_region(b"ab", 3, &mut region).unwrap()
    );
    assert!(re.captures_from_pos("ab", 3).unwrap().is_none());
    // A pattern with more groups than the stack buffer of a search
    // without a region.
    let many = Regex::new(&"(a)".repeat(12)).unwrap();
    assert_eq!(Some(0), many.search(&"a".repeat(12), 0, 12, None).unwrap());
    // Names, including a pattern without any.
    let named = Regex::new("(?<x>a)(b)?(?<x>c)").unwrap();
    assert_eq!(
        vec![b"x".to_vec(), b"x".to_vec()],
        named.capture_name_bytes()
    );
    assert!(re.capture_name_bytes().is_empty());
}

#[test]
fn every_encoding_compiles() {
    use OnigmoEncoding::*;
    for enc in [
        UTF8,
        ASCII,
        UTF16BE,
        UTF16LE,
        UTF32BE,
        UTF32LE,
        EUC_JP,
        EUC_CN,
        EUC_KR,
        EUC_TW,
        Shift_JIS,
        Windows_31J,
        Big5,
        GB18030,
        KOI8_R,
        KOI8_U,
        ISO_8859_1,
        ISO_8859_2,
        ISO_8859_3,
        ISO_8859_4,
        ISO_8859_5,
        ISO_8859_6,
        ISO_8859_7,
        ISO_8859_8,
        ISO_8859_9,
        ISO_8859_10,
        ISO_8859_11,
        ISO_8859_13,
        ISO_8859_14,
        ISO_8859_15,
        ISO_8859_16,
        Windows_1250,
        Windows_1251,
        Windows_1252,
        Windows_1253,
        Windows_1254,
        Windows_1257,
        GBK,
        CP949,
        Big5_HKSCS,
        Big5_UAO,
        Emacs_Mule,
        CESU_8,
    ] {
        let pat: Vec<u8> = if enc.is_ascii_compatible() {
            b"a".to_vec()
        } else {
            match enc {
                UTF16BE => vec![0, b'a'],
                UTF16LE => vec![b'a', 0],
                UTF32BE => vec![0, 0, 0, b'a'],
                _ => vec![b'a', 0, 0, 0],
            }
        };
        let re = Regex::new_bytes_with_encoding(&pat, 0, enc).unwrap();
        assert_eq!(enc, re.encoding());
        assert_eq!(
            Some(0),
            re.search_bytes(&pat, 0, pat.len(), None).unwrap(),
            "{enc:?}"
        );
        // A character length asked past the end is 1.
        assert_eq!(1, enc.char_len(&pat, pat.len()));
    }
}

#[test]
fn match_errors_and_timeout_switch() {
    // A `(*timeout=...)` switch in the pattern reads naraku's clock.
    let re = Regex::new(r"(*timeout=0.000001)\A(a*)*\1b").unwrap();
    let subject = "a".repeat(5000);
    let err = re.search_bytes(subject.as_bytes(), 0, subject.len(), None);
    if let Err(err) = err {
        assert!(err.is_timeout(), "{}", err.message());
    }
    assert_eq!(None, deadline());
    {
        let _guard = set_timeout(Some(std::time::Duration::from_secs(60)));
        assert!(deadline().is_some());
    }
    assert_eq!(None, deadline());
    for (err, msg, code) in [
        (
            NK_ERR_MATCH_TIMEOUT,
            "regexp match timeout",
            Some(ONIGERR_TIMEOUT),
        ),
        (
            NK_ERR_MATCH_INTERRUPTED,
            "regexp match timeout",
            Some(ONIGERR_TIMEOUT),
        ),
        (
            NK_ERR_MATCH_STACK_LIMIT_EXCEEDED,
            "match-stack limit over",
            Some(ONIGERR_MATCH_STACK_LIMIT_OVER),
        ),
        (
            NK_ERR_MEMORY_ALLOCATION_FAILED,
            "failed to allocate memory",
            Some(ONIGERR_MEMORY),
        ),
        (
            NK_ERR_INVALID_BYTE_SEQUENCE,
            "invalid byte sequence",
            Some(ONIGERR_INVALID_WIDE_CHAR_VALUE),
        ),
    ] {
        let e = OnigmoError::from_match_error(err);
        assert_eq!(msg, e.message());
        assert_eq!(code.map(|c| c as isize), e.code());
    }
    let other = OnigmoError::from_match_error(NK_ERR_EMPTY_CHAR_CLASS);
    assert_eq!(None, other.code());
    assert_eq!(Some(NK_ERR_EMPTY_CHAR_CLASS), other.naraku_code());
}

#[test]
fn long_names_are_cut_as_onigmo_cuts_them() {
    // Onigmo quotes at most MAX_ERROR_PAR_LEN - 3 bytes of a name, then
    // `...`. It cuts in the middle of a character (CRuby's message then
    // holds a lone lead byte); this cuts before that character instead.
    let ascii = "y".repeat(60);
    assert_eq!(
        format!("invalid character property name {{{}...}}", "y".repeat(47)),
        Regex::new(&format!(r"\p{{{ascii}}}"))
            .unwrap_err()
            .message()
    );
    let name = "x".repeat(46) + "日本";
    let err = Regex::new(&format!(r"\p{{{name}}}")).unwrap_err();
    assert_eq!(
        format!("invalid character property name {{{}...}}", "x".repeat(46)),
        err.message()
    );
    assert!(!messages::naraku_warning_message(9999).is_empty());
    assert!(!messages::naraku_error_message(NK_ERR_EMPTY_CHAR_CLASS).is_empty());
}

/// A pattern as distinct patterns come: an alternation with a group, a
/// class and a number of its own.
fn numbered(i: usize) -> Regex {
    Regex::new(&format!("foo(\\d+)bar{i}|baz[a-z]+{i}")).unwrap()
}

/// naraku's C heap is counted, the hook is told of every byte, and a
/// dropped pattern gives its bytes back: what lets the interpreter's
/// collector weigh a Regexp.
#[test]
fn heap_hook_follows_the_patterns() {
    use std::cell::Cell;
    thread_local! {
        /// What the hook has seen on this thread: it runs on the thread
        /// that allocates or frees, so the other tests of the process,
        /// which the count mixes in, do not show here.
        static SEEN: Cell<isize> = const { Cell::new(0) };
    }
    unsafe extern "C" fn hook(delta: isize) {
        let _ = SEEN.try_with(|seen| seen.set(seen.get() + delta));
    }
    const PATTERNS: usize = 500;
    set_heap_hook(hook);
    // (The first compile of a thread makes its encoding cache, which
    // stays.)
    drop(numbered(0));
    let before = SEEN.get();
    let patterns: Vec<_> = (1..=PATTERNS).map(numbered).collect();
    let compiled = SEEN.get() - before;
    assert!(
        compiled >= (PATTERNS * 1024) as isize,
        "{PATTERNS} patterns hold {compiled} bytes"
    );
    for (i, re) in patterns.iter().enumerate() {
        // A search may populate program caches, freed with the
        // pattern too.
        assert!(
            re.captures(&format!("foo12bar{}", i + 1))
                .unwrap()
                .is_some()
        );
    }
    let held = SEEN.get() - before;
    assert!(held >= compiled);
    // The count is every thread's.
    assert!(heap_bytes() as isize >= held);
    drop(patterns);
    assert_eq!(SEEN.get(), before, "bytes left of {held}");
}

#[test]
fn restricted_starts_preserve_tried_at_and_captures() {
    // The bounds apply to attempts, including both ends. `\K` changes
    // the reported span, but the search still returns the attempted start.
    let re = Regex::new(r"(a)\K(b)(c)?").unwrap();
    let s = "éabc ab";
    let mut region = Region::new();
    assert_eq!(re.search(s, 0, 2, Some(&mut region)).unwrap(), Some(2));
    assert_eq!(region.raw(), &[3, 5, 2, 3, 3, 4, 4, 5]);
    assert_eq!(re.search(s, 2, 2, None).unwrap(), Some(2));
    assert_eq!(re.search(s, 3, 5, None).unwrap(), None);
    assert_eq!(re.search(s, 8, 6, Some(&mut region)).unwrap(), Some(6));
    assert_eq!(region.raw(), &[7, 8, 6, 7, 7, 8, UNSET, UNSET]);
    assert_eq!(re.search(s, 5, 3, None).unwrap(), None);
    let bytes = s.as_bytes();
    assert_eq!(
        re.match_at_with_region(bytes, 0, &mut region).unwrap(),
        None
    );
    assert_eq!(
        re.match_at_with_region(bytes, 2, &mut region).unwrap(),
        Some(5)
    );
}

#[test]
fn position_anchor_and_empty_match_at_end() {
    let re = Regex::new(r"\G(ab)").unwrap();
    let mut region = Region::new();
    assert_eq!(re.search("xabab", 4, 1, None).unwrap(), None);
    assert_eq!(
        re.search("xabab", 3, 1, Some(&mut region)).unwrap(),
        Some(3)
    );
    assert_eq!(region.raw(), &[3, 5, 3, 5]);
    assert!(!re.is_match_from(b"xabab", 0).unwrap());
    assert!(re.is_match_from(b"xabab", 1).unwrap());
    let empty = Regex::new(r"\z").unwrap();
    assert!(empty.is_match_from(b"ab", 2).unwrap());
    assert_eq!(
        empty.search("ab", 2, 2, Some(&mut region)).unwrap(),
        Some(2)
    );
    assert_eq!(region.raw(), &[2, 2]);
}

#[test]
fn native_walk_reuses_regions_and_releases_the_program() {
    let re = Regex::new(r"(a)(b)?").unwrap();
    let mut storage = MatchStorage::default();
    let mut other = MatchStorage::default();
    let mut region = Region::new();
    let mut it = re.match_iter("éaba", &mut storage).unwrap();
    assert!(re.match_iter("a", &mut other).is_none());
    assert_eq!(it.next_with_region(&mut region).unwrap(), Some(2));
    assert_eq!(region.raw(), &[2, 4, 2, 3, 3, 4]);
    assert_eq!(it.next_with_region(&mut region).unwrap(), Some(4));
    assert_eq!(region.raw(), &[4, 5, 4, 5, UNSET, UNSET]);
    for _ in 0..2 {
        assert_eq!(it.next_with_region(&mut region).unwrap(), None);
    }
    drop(it);
    let mut it = re.match_iter("aba", &mut storage).unwrap();
    assert_eq!(it.next_with_region(&mut region).unwrap(), Some(0));
    drop(it);
    assert_eq!(
        re.search_with_region(b"xa", 0, &mut region).unwrap(),
        Some(1)
    );
}

#[test]
fn native_walk_empty_keep_and_position_anchor() {
    let mut storage = MatchStorage::default();
    let mut region = Region::new();
    for (pattern, text, spans) in [
        (r"\G(a)", "aaba", &[(0, 1), (1, 2)][..]),
        (r"(a)\K(b)", "abab", &[(1, 2), (3, 4)][..]),
        (r"(?:)", "éa", &[(0, 0), (2, 2), (3, 3)][..]),
    ] {
        let re = Regex::new(pattern).unwrap();
        let mut it = re.match_iter(text, &mut storage).unwrap();
        for &span in spans {
            assert!(it.next_with_region(&mut region).unwrap().is_some());
            assert_eq!(region.pos(0), Some(span));
        }
        assert!(it.next_with_region(&mut region).unwrap().is_none());
    }
}

#[test]
fn native_walk_releases_state_after_timeout() {
    let re = Regex::new(r"\A(a*)*\1b").unwrap();
    let text = "a".repeat(5000);
    let mut storage = MatchStorage::default();
    let mut region = Region::new();
    let mut iter = re.match_iter(&text, &mut storage).unwrap();
    let deadline = set_timeout(Some(std::time::Duration::from_millis(20)));
    assert!(iter.next_with_region(&mut region).unwrap_err().is_timeout());
    drop(deadline);
    drop(iter);
    assert_eq!(re.find("b").unwrap(), Some((0, 1)));
}

/// However naraku gets to a match (the literal looked for first, a run of
/// the first byte's class tried where the literal is near, the DFA), it is
/// the one that an anchored match at each position in turn finds first, and
/// a walk that keeps its state goes on to the same matches. None of the
/// patterns matches the empty string.
#[test]
fn searches_and_walks_agree_with_anchored_matches() {
    const PATTERNS: &[&str] = &[
        // Every match begins with `.*`: tried once in each line.
        r".*foo",
        r".*foo.*",
        r".*foo.*\n",
        r"^.*foo$",
        r"(.*)foo(\d*)",
        r"(?i).*FOO",
        r".*(?:foo|bar)\b",
        r".*[fg]oo",
        r".*\nfoo",
        r".*\s+foo",
        r".*漢",
        // Groups before a literal.
        r"(\w+)\[(\d+)\]",
        r"(\w+)=(\w+)",
        r"(\d+)-(\d+)",
        r"(\w+)\(([^)]*)\)",
        r#""([^"]*)""#,
    ];
    const PIECES: &[&str] = &[
        "foo", "bar", "o", "a1", "12", "é", "漢字", " ", " ", "\n", "\n", "\r\n", "=", "-", "[3]",
        "[", "(x, y)", "\"",
    ];
    // Longer than naraku keeps to its fast compile, which has no DFA.
    let long = "x\n".repeat(5000);
    let mut random = 88172645463325252u64;
    let mut next = |n: usize| {
        random ^= random << 13;
        random ^= random >> 7;
        random ^= random << 17;
        (random % n as u64) as usize
    };
    let mut region = Region::new();
    for pattern in PATTERNS {
        let mut found = 0;
        let anchored = Regex::new(pattern).unwrap();
        for _ in 0..60 {
            let text: String = (0..next(80)).map(|_| PIECES[next(PIECES.len())]).collect();
            // A new one for each text, to stay below the JIT's threshold.
            let re = Regex::new(pattern).unwrap();
            assert_eq!(re.search(&long, 0, long.len(), None).unwrap(), None);
            let mut expected = vec![];
            let mut at = 0;
            while at <= text.len() {
                if text.is_char_boundary(at)
                    && let Some(end) = anchored
                        .match_at_with_region(text.as_bytes(), at, &mut region)
                        .unwrap()
                {
                    expected.push(region.raw().to_vec());
                    at = end;
                } else {
                    at += 1;
                }
            }
            let mut searches = vec![];
            let mut from = 0;
            while re
                .search_with_region(text.as_bytes(), from, &mut region)
                .unwrap()
                .is_some()
            {
                searches.push(region.raw().to_vec());
                from = region.pos(0).unwrap().1;
            }
            assert_eq!(searches, expected, "searches of /{pattern}/ in {text:?}");
            let mut storage = MatchStorage::default();
            let mut walk = vec![];
            let mut iter = re.match_iter(&text, &mut storage).unwrap();
            while iter.next_with_region(&mut region).unwrap().is_some() {
                walk.push(region.raw().to_vec());
            }
            assert_eq!(walk, expected, "walk of /{pattern}/ in {text:?}");
            found += expected.len();
        }
        assert!(found > 0, "no match of /{pattern}/");
    }
}
