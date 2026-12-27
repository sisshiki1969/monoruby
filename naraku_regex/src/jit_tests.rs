//! The regexp JIT against naraku: every pattern compiled from its fast
//! compile and from its full compile, and run on every subject from every
//! position, anchored and as a search.

use super::*;

/// Subjects most patterns below have something to say about.
const SUBJECTS: &[&str] = &[
    "",
    "a",
    "ab",
    "abc",
    "aab",
    "aaab",
    "abcd",
    "hello world",
    "foo bar baz",
    "foo_bar = baz",
    "key=v\nk2 = v2\n",
    "2026-12-19",
    "date: 1999-01-02, 2026-12-19!",
    "\"quoted \\\"string\\\" here\" tail",
    "query { field(arg: 1) }",
    "fragment on subscription",
    "fragments directives",
    "mutation enumerate",
    "x\n\ny\n",
    "  leading and trailing  ",
    "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaab",
    "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
    "http://example.com:8080/path?q=1#frag",
    "a,b;c d\te",
    "\n",
    "abc\n",
    "héllo wörld",
    "日本語 text",
    "{{ name | upcase }} and {% if x %}",
    "Yes TRUE On nUlL",
    "FOO Bar bAz STRASSE",
    "\u{212a}elvin ma\u{17f}s stra\u{df}e \u{fb01}n",
];

const PATTERNS: &[&str] = &[
    "",
    "a",
    "abc",
    "a|b",
    "a|ab",
    "(a|ab)(c|bcd)(d*)",
    "a*",
    "a+",
    "a*?b",
    "a+?",
    "a?b",
    "(a+)+b",
    "(a*)*b",
    "(?:ab)*c",
    "[a-z]+",
    "[^a-z]+",
    "\\w+",
    "\\W+",
    "\\d+",
    "\\s+",
    "\\S+",
    "(\\d+)-(\\d+)-(\\d+)",
    "(\\w+)\\s*=\\s*(\\w+)",
    "^\\s*(\\w+)\\s*=\\s*(.*?)$",
    "\"((?:\\\\\"|[^\"])*)\"",
    "\\A\\w+",
    "\\w+\\z",
    "\\w+\\Z",
    "\\Gfoo",
    "\\G\\w",
    "^$",
    "^",
    "$",
    "^abc$",
    "x$",
    "\\bfoo\\b",
    "\\Bo",
    "\\b\\w+\\b",
    ".",
    ".+",
    ".*",
    "(?m).+",
    "(?m:.*)x",
    "(?:directive|enum|extend|false|fragment|implements|input|interface|mutation|null|on|ON|query|scalar|schema|subscription|true|type|union)\\b",
    "[_A-Za-z][_0-9A-Za-z]*",
    "(foo|bar|baz)",
    "(f)(o)(o)",
    "((a)|b)+",
    "(a)|(b)|(c)",
    "(?<name>\\w+)",
    "[,\\s]+",
    "(?:[, \\t\\r\\n]+|#.*$)*",
    "-?(?:0|[1-9][0-9]*)(\\.[0-9]+)?",
    "\\{\\{|\\{%",
    "[a-z]+://[^/]+(/.*)?",
    "(?:a|b|c|d)+e",
    "a{2,3}",
    "(ab)?c",
    "é",
    "\\w+ö",
    "[^\\n]+",
    "\\n",
    "x*y*z*",
    "(?:a|aa)+c",
    "(?:a|b|ab)*?b$",
    "(?i)abc",
    "(?i)^(yes|true|on)$",
    "(?i)\\b(?:yes|true|on|null)\\b",
    "(?i)foo\\s+(bar|baz)",
    "(?i)k",
    "(?i)ss",
    "(?i)strasse",
    "(?i)fi",
    "(?i)é",
    "(?i)a1-b2",
    "(?i:x)y",
    "(?i)[a-c]+d",
];

fn subjects() -> Vec<&'static [u8]> {
    SUBJECTS.iter().map(|s| s.as_bytes()).collect()
}

#[test]
fn jit_matches_naraku() {
    let subjects = subjects();
    let mut long = "a b c ".repeat(1000);
    long.push_str("tail");
    let mut compiled = 0;
    let mut answered = 0;
    for pattern in PATTERNS {
        let regex = Regex::new(pattern).unwrap();
        // The fast compile first, then the full compile, to which a long
        // subject upgrades the program.
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(long.as_bytes(), 0, &mut Region::new());
            }
            match regex.matcher.jit_differential(&subjects) {
                Ok(n) => {
                    compiled += 1;
                    answered += n;
                }
                Err("op") => eprintln!("not compiled (tier {tier}): {pattern:?}"),
                Err(why) => panic!("{pattern:?}: {why}"),
            }
        }
    }
    eprintln!("{compiled} compiled, {answered} calls answered");
    // Nearly every pattern above compiles, and the code answers most calls.
    assert!(compiled >= 2 * PATTERNS.len() - 12, "{compiled} compiled");
    assert!(answered > 50_000, "{answered} answered");
}

/// The whole path through `Regex`, past the threshold, with the results
/// checked by hand.
#[test]
fn jit_through_regex() {
    let regex = Regex::new("(\\d+)-(\\d+)").unwrap();
    let mut region = Region::new();
    for i in 0..5000 {
        let s = format!("x {i}-{} y", i * 7);
        let at = regex
            .search_with_region(s.as_bytes(), 0, &mut region)
            .unwrap();
        assert_eq!(at, Some(2));
        assert_eq!(region.pos(1), Some((2, 2 + i.to_string().len())));
        assert!(regex.is_match_from(s.as_bytes(), 0).unwrap());
        assert!(!regex.is_match_from(b"no digits", 0).unwrap());
        assert_eq!(
            regex
                .match_at_with_region(s.as_bytes(), 2, &mut region)
                .unwrap(),
            Some(2 + format!("{i}-{}", i * 7).len())
        );
        assert_eq!(
            regex
                .match_at_with_region(s.as_bytes(), 0, &mut region)
                .unwrap(),
            None
        );
    }
}

/// A subject the code cannot read hands the call to naraku, which answers
/// it; and the code is turned off once too many calls do.
#[test]
fn jit_bails_to_naraku() {
    let regex = Regex::new("[[:alpha:]]+d").unwrap();
    let mut region = Region::new();
    for _ in 0..5000 {
        let at = regex
            .match_at_with_region("wörd".as_bytes(), 0, &mut region)
            .unwrap();
        assert_eq!(at, Some("wörd".len()));
        let at = regex
            .match_at_with_region("word".as_bytes(), 0, &mut region)
            .unwrap();
        assert_eq!(at, Some(4));
    }
}

/// `STR_FOLD` (a literal under `/i`): the code reads the bytes < 0x80 by
/// itself, and hands a character >= 0x80 where a code is due to naraku,
/// since such a character may fold to the code (`K` U+212A to `k`) or to
/// several (`ß` to `ss`).
#[test]
fn jit_case_fold() {
    let subjects: Vec<&[u8]> = [
        "",
        "y",
        "ye",
        "yes",
        "YES",
        "yEs",
        "yess",
        "ayes",
        "ye\n",
        "no",
        "on",
        "ON",
        "oN",
        "true",
        "TRUE",
        "tru",
        "xyes",
        "k",
        "K",
        "\u{212a}",
        "s",
        "ss",
        "SS",
        "sS",
        "\u{df}",
        "s\u{17f}",
        "\u{17f}\u{17f}",
        "stra\u{df}e",
        "STRASSE",
        "\u{fb01}",
        "fi",
        "FI",
        "f",
        "\u{e9}",
        "\u{c9}",
        "e",
        "yes\u{e9}",
        "\u{e9}yes",
        "ye\u{e9}",
        "x-1",
        "X-1",
        "x_1",
        "x-",
        "e_s",
        "E_S",
        "e-s",
        "ye!",
        "YE!",
        "ye?",
        "x-\u{e9}",
    ]
    .iter()
    .map(|s| s.as_bytes())
    .collect();
    let long = "Yes no ".repeat(1000);
    for pattern in [
        "(?i)yes",
        "(?i)^(yes|true|on)$",
        "(?i)k",
        "(?i)ss",
        "(?i)strasse",
        "(?i)fi",
        "(?i)é",
        "(?i)\\Ayes\\z",
        "a(?i:b)c",
        "(?i)y.s",
        "(?i)(y)(e)(s)",
        "(?i)yes|no",
        "(?i)x-1",
        "(?i)e_s",
        "(?i)ye!",
        "(?i)(?<=ye)s",
        "(?i)(?<=\u{e9})y",
        "(?i)(?<=y\u{e9}s)x",
    ] {
        let regex = Regex::new(pattern).unwrap();
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(long.as_bytes(), 0, &mut Region::new());
            }
            let n = regex
                .matcher
                .jit_differential(&subjects)
                .unwrap_or_else(|why| panic!("{pattern:?} (tier {tier}): {why}"));
            assert!(n > 0, "{pattern:?}: no call answered");
        }
    }
    // Through `Regex`, past the threshold: the answers by hand.
    let regex = Regex::new("(?i)^(yes|true|on)$").unwrap();
    let kelvin = Regex::new("(?i)k").unwrap();
    for _ in 0..5000 {
        for (s, m) in [
            ("YES", true),
            ("On", true),
            ("tRuE", true),
            ("no", false),
            ("yess", false),
        ] {
            assert_eq!(regex.is_match_from(s.as_bytes(), 0).unwrap(), m, "{s}");
        }
        assert!(kelvin.is_match_from("\u{212a}".as_bytes(), 0).unwrap());
        assert!(kelvin.is_match_from(b"K", 0).unwrap());
    }
}

/// A program that begins with `^` is tried at the starts of the lines
/// only: every start position of subjects with lines of all kinds, short
/// and past the tiny-search length.
#[test]
fn jit_line_starts() {
    let long = format!("{}\nkey: v\n", "word ".repeat(300));
    let subjects: Vec<&[u8]> = [
        "",
        "\n",
        "\n\n",
        "null",
        "null\n",
        "x\nnull",
        "x\nnull\n",
        "x\r\nnull\r\n",
        "a\n\nb\n",
        "# c\n",
        "  \n",
        "alpha: 1\nbeta: 2\n\n# note\nkey: value\nnull\n   \ntail",
        "the quick brown fox jumps over the lazy dog",
        "the quick brown fox jumps over the lazy dog\n",
        "the quick brown fox jumps over the lazy dog\nkey: x",
        "h\u{e9}llo w\u{f6}rld, a line past thirty-two bytes\nkey: \u{65e5}\u{672c}\n#",
        long.as_str(),
    ]
    .iter()
    .map(|s| s.as_bytes())
    .collect();
    let upgrade = "a b c\n".repeat(1000);
    for pattern in [
        "^",
        "^$",
        "^null$",
        "^null",
        "^#",
        "^\\s*$",
        "^key: (\\w+)",
        "^(\\w+): (.*)$",
        "(^a|b)",
        "(?i)^NULL$",
        "^\\s*#.*$",
        "^.*x",
        "(?m)^.+$",
        "^(?:yes|true|on)$",
        "^\\z",
    ] {
        let regex = Regex::new(pattern).unwrap();
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(upgrade.as_bytes(), 0, &mut Region::new());
            }
            let n = regex
                .matcher
                .jit_differential(&subjects)
                .unwrap_or_else(|why| panic!("{pattern:?} (tier {tier}): {why}"));
            assert!(n > 0, "{pattern:?}: no call answered");
        }
    }
}

/// The search of a `^` program goes on at the first line that can match
/// with the next needle, the string every match has: subjects with none,
/// with one at the end, with one in every line, and with needles in
/// places where no match begins.
#[test]
fn jit_line_needle() {
    let filler = "  a line of words\n\nand: more = words, 12\n\r\n";
    let long = "w ".repeat(120);
    let subjects = [
        filler.repeat(4),
        format!("{}  \n\n  module Foo\n", filler.repeat(3)),
        format!("{}module\nmodule Bar", filler.repeat(3)),
        format!("module A\n{}x module B\n\tmodule C\n", filler.repeat(3)),
        format!("{}12:00 ERROR no\nERROR", filler.repeat(3)),
        format!("{long}ERROR {long}\n{long}\n{long}ERROR!\n"),
        format!(
            "foo1foo foo\n{}xfoofoo\n  foobar foo\nfoo2foo",
            filler.repeat(2)
        ),
        format!("{}#\n # x\n# y\n", filler.repeat(3)),
        "a = 1\nb = 22\n\nc = 333\n# = 4\n".repeat(5),
        format!("{}é: ü = ö, ß\nmodulé module é\n", filler.repeat(3)),
        format!(
            "{}\n\n\n\n  \n\t\n{}module Z",
            filler.repeat(2),
            "\n \n".repeat(20)
        ),
        format!(
            "{}Content-LENGTH: 12\r\nETag: x\r\n",
            "Host: a\r\n".repeat(12)
        ),
        format!("{}K\u{212a}k: \u{17f}s\n", "Host: a\n".repeat(12)),
    ];
    let subjects: Vec<&[u8]> = subjects.iter().map(|s| s.as_bytes()).collect();
    let upgrade = "a b c\n".repeat(1000);
    let mut looked = 0;
    for pattern in [
        "^\\s*module\\s+(\\w+)",
        "^[ \\t]*module\\s+(\\w+)",
        "^module$",
        "^#",
        "^ ?#",
        "^(\\w+) = (\\d+)$",
        "^(\\w+) = \\d\\d\\d$",
        "^([^:]+): (.*)$",
        "^(.*?), (.*)$",
        "^.*ERROR.*$",
        "^.*ERROR$",
        "^(?:.*ERROR)+!",
        "^.*(?:ERROR|module).*$",
        "^foo\\w*foo$",
        "^(?:x|foo\\w)?foo",
        "^(?:foo|\\s*bar) foo",
        "^.{3}foo",
        "^.{2,5}, ",
        "^\\w{1,3}(?:=| = )",
        "^(?:a|b\\w*)? = ",
        "^\\s*+module",
        "^(?>\\s*)module",
        "^(?:(?:\\w+ )*)module",
        "^(?=.*ERROR)\\d",
        "^(?!.*ERROR)\\w+: ",
        "^(?!foo)\\w*foo",
        "^(?:\\d\\d:)*00 ERROR",
        "^(?:\\w\\d|\\d:){0,9} ERROR",
        "^(?:\\d\\d:?){2,9}? ERROR",
        "^ü|^é: ü",
        "^\\S*é\\b",
        "^(?:[^\\n]*\\n)?module",
        "(?m)^.+module",
        "(?i)^content-length: (\\d+)",
        "(?i)^\\s*MODULE",
        "(?i)^.*error.*$",
        "(?i)^kkk: ss",
        "^\\s*module|^#",
        "(^\\s*module) (?:Foo|Z)",
    ] {
        let regex = Regex::new(pattern).unwrap();
        // The full compile, the only one whose needle is used.
        let _ = regex.search_with_region(upgrade.as_bytes(), 0, &mut Region::new());
        let n = regex
            .matcher
            .jit_differential(&subjects)
            .unwrap_or_else(|why| panic!("{pattern:?}: {why}"));
        assert!(n > 0, "{pattern:?}: no call answered");
        looked += regex.matcher.jit_looks() as usize;
    }
    assert!(looked > 25, "{looked} patterns with a needle");
}

/// Random programs that begin with `^` against random lines.
#[test]
fn jit_line_needle_random() {
    // xorshift, fixed seed.
    let mut seed = 0x5eed_11e5_0f4e_ed1eu64;
    let mut rand = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    fn seq(rand: &mut dyn FnMut(usize) -> usize, depth: usize) -> String {
        const ATOMS: &[&str] = &[
            "a", "b", "ab", "foo", "=", " ", "é", ".", "\\w", "\\s", "\\S", "[^=]", "[ab]", "[=é]",
            "[^\\n]", "\\n", "\\b", "$", "^", "(?i:ab)", "(?=.*b)", "(?!a)",
        ];
        const REPEATS: &[&str] = &["", "", "", "*", "+", "?", "*?", "+?", "*+", "{1,2}", "{2}"];
        let mut s = String::new();
        for _ in 0..1 + rand(4) {
            if depth < 2 && rand(5) == 0 {
                let open = ["(", "(?:", "(?>"][rand(3)];
                let (one, other) = (seq(rand, depth + 1), seq(rand, depth + 1));
                s.push_str(&format!("{open}{one}|{other})"));
            } else {
                s.push_str(ATOMS[rand(ATOMS.len())]);
            }
            s.push_str(REPEATS[rand(REPEATS.len())]);
        }
        s
    }
    let mut looked = 0;
    for _ in 0..3000 {
        let pattern = format!("^{}", seq(&mut rand, 0));
        let Ok(regex) = Regex::new(&pattern) else {
            continue;
        };
        regex.is_linear_time(); // Ensure the full body.
        if !regex.matcher.jit_looks() {
            continue;
        }
        looked += 1;
        // Lines with a character of the needles here and there.
        let subjects = [4, 12, 40].map(|rare| {
            let mut s = String::new();
            while s.len() < 100 {
                s.push_str(match rand(rare) {
                    0 => ["foo", "=", "ab", "é", "b", "AB"][rand(6)],
                    _ => ["a", "x", " ", "\n", "o", "1"][rand(6)],
                });
            }
            s
        });
        let subjects: Vec<&[u8]> = subjects.iter().map(|s| s.as_bytes()).collect();
        if let Err(why) = regex.matcher.jit_differential(&subjects) {
            panic!("{pattern:?}: {why}");
        }
    }
    assert!(looked > 1000, "{looked} programs with a needle");
}

/// A long text without the needle, or with one at its end, takes the code
/// a few steps. Line by line it runs out of them.
#[test]
fn jit_line_needle_saves_tries() {
    let text = "a line of words, with no needle\n".repeat(20_000);
    for pattern in [
        r"^(.*?);(.*)$",
        r"^.*ERROR.*$",
        r"(?i)^.*error.*$",
        r"^\w+(?: \w+)* = ",
    ] {
        let re = Regex::new(pattern).unwrap();
        re.is_linear_time(); // Ensure the full body.
        let call = re.matcher.test_predicate().unwrap();
        assert!(re.matcher.jit_looks(), "{pattern:?}");
        for (end, found) in [("", 0), ("no ERROR = ;", 1), ("", 0), ("x\n", 0)] {
            let s = format!("{text}{end}");
            // SAFETY: the matcher and the ASCII subject are live.
            let result = unsafe { call(&re.matcher, s.as_ptr(), s.len()) };
            assert_eq!(result, found, "{pattern:?} {end:?}");
        }
    }
}

/// Lookarounds and atomic groups: leaving one takes its choices off the
/// stack but keeps the undo entries of the groups set in it, which a
/// later failure still has to restore.
#[test]
fn jit_lookaround() {
    let long = format!(
        "{}a\r\nb\nc\rd foo=1, bar = 22;",
        "line one\r\nline two\n".repeat(40)
    );
    let subjects: Vec<&[u8]> = [
        "",
        "a",
        "ab",
        "abc",
        "aab",
        "ba",
        "a\nb",
        "a\r\nb\rc\n",
        "\r",
        "\n",
        "\r\n",
        "foo bar",
        "foobar",
        "foo=1, bar = 22",
        "12 a3 4b 567",
        "x1y22z333",
        "(1..10) ( a .. b )",
        "aaa",
        "aaab",
        "abab",
        "abcabc",
        "caf\u{e9} 12",
        "\u{e9}1 a\u{e9}",
        "\u{65e5}\u{672c}a1",
        long.as_str(),
    ]
    .iter()
    .map(|s| s.as_bytes())
    .collect();
    let upgrade = "a b c\n".repeat(1000);
    let mut compiled = 0;
    let patterns = [
        // negative lookahead / lookbehind
        "a(?!b)",
        "(?!a)\\w",
        "(?<!a)b",
        "(?<!\\r)\\n|\\r(?!\\n)",
        "(?<!\\d)\\d+(?!\\d)",
        "\\b(?!foo)\\w+",
        "(?<![a-z])\\d",
        "(?<!.)a",
        "(?m)(?<!.)a",
        "(?!$)",
        "(?<!^)b",
        "(?<!ab)c",
        "(?i)(?<!A)b",
        // positive lookahead / lookbehind
        "a(?=b)",
        "(?=a)\\w+",
        "(?<=a)b",
        "(?<=\\d)[a-z]",
        "\\w+(?==)",
        "(?<=foo)bar",
        "(?<=\\s)\\w+(?=\\s)",
        "(?=(a+))a*b",
        "(?=(a)|b)\\w",
        // groups set in a lookaround, then a failure past it
        "(?:(?=(a))a|(b))+c",
        "(?:(?=(\\w)(\\w))\\w)+\\d",
        "(?!(a)c)(a)(b)",
        "(?:(?!(a)b)\\w)+",
        "((?=(a))a|b)*\\z",
        // nested, and in a loop
        "(?:(?!b)(?=\\w)\\w)+",
        "(?=a(?!b))\\w+",
        "(?!(?=a)b)\\w",
        "(?:a(?!a))*",
        "(?<!(?<!x)a)b",
        // atomic groups and possessive quantifiers
        "(?>a+)b",
        "(?>a+)ab",
        "(?>a|ab)c",
        "(?>(a+))b",
        "(?>(a)|(ab))c",
        "(?:(?>(\\w)\\w)|(\\w))+\\d",
        "a++b",
        "a*+a",
        "\\w++\\d",
        "(?>\\s*)(\\S+)",
        "\\A\\(\\s*(?>(\\S+)\\s*\\.\\.)\\s*(\\S+)\\s*\\)\\z",
        "(?>(?>a+)b|a)c",
        "(?:(?>a)|b)+",
        "(?>(?=a)a)b",
    ];
    for pattern in patterns {
        let regex = Regex::new(pattern).unwrap_or_else(|e| panic!("{pattern:?}: {e:?}"));
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(upgrade.as_bytes(), 0, &mut Region::new());
            }
            match regex.matcher.jit_differential(&subjects) {
                Ok(n) => {
                    assert!(n > 0, "{pattern:?}: no call answered");
                    compiled += 1;
                }
                Err("op") => eprintln!("not compiled (tier {tier}): {pattern:?}"),
                Err(why) => panic!("{pattern:?}: {why}"),
            }
        }
    }
    eprintln!("{compiled} of {} compiled", 2 * patterns.len());
    assert!(compiled >= 2 * patterns.len() - 8, "{compiled} compiled");
}

/// Random patterns with lookarounds and atomic groups among the groups.
#[test]
fn jit_lookaround_random() {
    let mut seed = 0x9e37_79b9_7f4a_7c15u64;
    let mut rand = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    fn atom(rand: &mut dyn FnMut(usize) -> usize, depth: usize) -> String {
        const ATOMS: &[&str] = &[
            "a", "b", "ab", ".", "[ab]", "[^a]", "\\w", "\\d", "\\s", "\\b", "^", "$", "x", "\\n",
            "c",
        ];
        const OPEN: &[&str] = &[
            "(", "(?:", "(?=", "(?!", "(?<=", "(?<!", "(?>", "(?!", "(?>",
        ];
        if depth < 3 && rand(3) == 0 {
            let open = OPEN[rand(OPEN.len())];
            // A lookbehind of one fixed length.
            if open.starts_with("(?<") {
                let inner = ["a", "b", "ab", "\\w", "\\d", "[ab]", "\\n", "."][rand(8)];
                return format!("{open}{inner})");
            }
            let inner = seq(rand, depth + 1);
            let alt = if rand(2) == 0 {
                format!("|{}", seq(rand, depth + 1))
            } else {
                String::new()
            };
            format!("{open}{inner}{alt})")
        } else {
            ATOMS[rand(ATOMS.len())].to_string()
        }
    }
    fn seq(rand: &mut dyn FnMut(usize) -> usize, depth: usize) -> String {
        let mut s = String::new();
        for _ in 0..1 + rand(3) {
            s.push_str(&atom(rand, depth));
            s.push_str(["", "", "", "*", "+", "?", "*?", "+?"][rand(8)]);
        }
        s
    }
    let mut subjects = vec![];
    for _ in 0..24 {
        let n = rand(10);
        let s: String = (0..n)
            .map(|_| ['a', 'b', 'x', ' ', '\n', '1', 'c'][rand(7)])
            .collect();
        subjects.push(s);
    }
    subjects.push("a\u{e9} b".to_string());
    let subjects: Vec<&[u8]> = subjects.iter().map(|s| s.as_bytes()).collect();
    let long = "ab x\n".repeat(1200);
    let (mut compiled, mut special) = (0, 0);
    for _ in 0..4000 {
        let mut pattern = seq(&mut rand, 0);
        if rand(3) == 0 {
            pattern = format!("{pattern}|{}", seq(&mut rand, 0));
        }
        let Ok(regex) = Regex::new(&pattern) else {
            continue;
        };
        let has = pattern.contains("(?=")
            || pattern.contains("(?!")
            || pattern.contains("(?<")
            || pattern.contains("(?>");
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(long.as_bytes(), 0, &mut Region::new());
            }
            if regex.matcher.jit_differential(&subjects).is_ok() {
                compiled += 1;
                special += has as usize;
            }
        }
    }
    eprintln!(
        "{compiled} random programs compiled, {special} with a lookaround or an atomic group"
    );
    assert!(special > 600, "{special} compiled");
}

/// Counted repetitions, back references, conditions, and what a
/// lookbehind reads under /i or sets.
#[test]
fn jit_repeat_back_ref() {
    let long = format!("{}aa bb abab 2024-12-21 xyzzy", "ab 12 cd\n".repeat(60));
    let subjects: Vec<&[u8]> = [
        "",
        "a",
        "aa",
        "aaa",
        "aaaa",
        "aaaaa",
        "ab",
        "abab",
        "ababab",
        "abababab",
        "abcabc",
        "abcab",
        "aXa",
        "abba",
        "xyzzy",
        "a,b,,c",
        "2024-12-21",
        "12-3 1234-56-78",
        "'a' \"b\" 'c\"",
        "<a>x</a><b>y</a>",
        "aa bb cd",
        "AbAB aB",
        "(a) a (b",
        "a\n\nb",
        "caf\u{e9}caf\u{e9}",
        "\u{e9}\u{e9} a\u{e9}a",
        long.as_str(),
    ]
    .iter()
    .map(|s| s.as_bytes())
    .collect();
    let upgrade = "ab 12\n".repeat(1000);
    let mut compiled = 0;
    let patterns = [
        // counted repetitions
        "(?:ab){2}",
        "(?:ab){2,3}",
        "(?:ab){2,}",
        "(?:ab){0,2}c",
        "(?:ab){1,2}?ab",
        "(?:ab){2,}?c",
        "(?:a|ab){2,3}c",
        "(a|b){2,3}",
        "(?:(a)|b){3}",
        "(?:\\d{2}-){2}\\d",
        "\\d{4}-\\d{2}-\\d{2}",
        "(?:\\w+ ){2,4}",
        "(?:a{2}){2}",
        "(?:(?:ab){2}c?){1,2}",
        "(?:a(?:b|c){1,2}){2}",
        "(?:ab){3,5}+a",
        "(?>(?:ab){1,3})ab",
        "(?=(?:a){2,3})a+",
        "(?!(?:ab){3})(?:ab){2}",
        // an iteration that may be empty
        "(?:a*)*b",
        "(?:a?){2,}b",
        "(?:a*|b)*c",
        "(?:a?){3}",
        "(?:\\s*,?)*c",
        "(?:(?:a*)*b)*c",
        "(?:a*)*?b",
        "(a*)*b",
        "(?:(a)|b*)*c",
        // back references
        "(a)\\1",
        "(\\w)\\1",
        "(\\w+) \\1",
        "(a+)b\\1",
        "(['\"]).*?\\1",
        "<(\\w+)>.*?</\\1>",
        "(a)|\\1b",
        "(a)?\\1b",
        "(?:(a)|(b))\\1?\\2?",
        "(\\w)(\\w)\\2\\1",
        "(\\w)\\1{2}",
        "(?:(\\w)\\1)+",
        "(a*)\\1",
        "(?<x>a)\\k<x>",
        "(?<x>a)|(?<x>b)\\k<x>",
        "(?:(?<x>a)|(?<x>b))\\k<x>",
        "(?=(\\w))\\1",
        "(?!(a)\\1)\\w+",
        "(?>(\\w+))-\\1",
        "(\\d+)-(?:\\1|0)",
        // conditions
        "(a)?(?(1)b|c)",
        "(?:(a)|b)(?(1)a|b)",
        "(\\()?\\w+(?(1)\\))",
        "(?<q>')?\\w(?(<q>)')",
        // read backward
        "(?i)(?<!A)b",
        "(?i)(?<=ab)c",
        "(?i)(?<=a)B",
        "(?<=(a))b",
        "(?<=(\\w)(\\w))\\d",
        "(?<!(a))b",
        "(?:(?<=(a))b|(?<=(b))a)+",
    ];
    for pattern in patterns {
        let regex = Regex::new(pattern).unwrap_or_else(|e| panic!("{pattern:?}: {e:?}"));
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(upgrade.as_bytes(), 0, &mut Region::new());
            }
            match regex.matcher.jit_differential(&subjects) {
                Ok(n) => {
                    assert!(n > 0, "{pattern:?}: no call answered");
                    compiled += 1;
                }
                Err("op") => eprintln!("not compiled (tier {tier}): {pattern:?}"),
                Err(why) => panic!("{pattern:?}: {why}"),
            }
        }
    }
    eprintln!("{compiled} of {} compiled", 2 * patterns.len());
    assert!(compiled >= 2 * patterns.len() - 16, "{compiled} compiled");
}

/// Random patterns with counted repetitions and back references.
#[test]
fn jit_repeat_back_ref_random() {
    let mut seed = 0x1234_5678_9abc_def1u64;
    let mut rand = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    fn atom(rand: &mut dyn FnMut(usize) -> usize, depth: usize, groups: &mut usize) -> String {
        const ATOMS: &[&str] = &[
            "a", "b", "ab", ".", "[ab]", "\\w", "\\d", "\\b", "x", " ", "c",
        ];
        match rand(8) {
            0 | 1 if depth < 3 => {
                let open = ["(", "(?:", "(?:", "(?>", "(?=", "(?!"][rand(6)];
                if open == "(" {
                    *groups += 1;
                }
                let inner = seq(rand, depth + 1, groups);
                let alt = if rand(2) == 0 {
                    format!("|{}", seq(rand, depth + 1, groups))
                } else {
                    String::new()
                };
                format!("{open}{inner}{alt})")
            }
            2 if *groups > 0 => format!("\\{}", 1 + rand(*groups)),
            3 if *groups > 0 && depth < 3 => {
                let g = 1 + rand(*groups);
                format!(
                    "(?({g}){}|{})",
                    seq(rand, depth + 1, groups),
                    seq(rand, depth + 1, groups)
                )
            }
            _ => ATOMS[rand(ATOMS.len())].to_string(),
        }
    }
    fn seq(rand: &mut dyn FnMut(usize) -> usize, depth: usize, groups: &mut usize) -> String {
        const QUANTS: &[&str] = &[
            "", "", "", "*", "+", "?", "*?", "{2}", "{1,2}", "{2,}", "{0,2}", "{1,3}?", "{2,}?",
            "{2,3}+",
        ];
        let mut s = String::new();
        for _ in 0..1 + rand(3) {
            s.push_str(&atom(rand, depth, groups));
            s.push_str(QUANTS[rand(QUANTS.len())]);
        }
        s
    }
    let mut subjects = vec![];
    for _ in 0..24 {
        let n = rand(12);
        let s: String = (0..n)
            .map(|_| ['a', 'b', 'a', 'b', 'x', ' ', '1', 'c'][rand(8)])
            .collect();
        subjects.push(s);
    }
    subjects.push("ab\u{e9}ab".to_string());
    let subjects: Vec<&[u8]> = subjects.iter().map(|s| s.as_bytes()).collect();
    let long = "ab x1\n".repeat(1000);
    let (mut compiled, mut special) = (0, 0);
    for _ in 0..2500 {
        let mut groups = 0;
        let pattern = seq(&mut rand, 0, &mut groups);
        let Ok(regex) = Regex::new(&pattern) else {
            continue;
        };
        let has = pattern.contains('{') || pattern.contains("\\1") || pattern.contains("\\2");
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(long.as_bytes(), 0, &mut Region::new());
            }
            match regex.matcher.jit_differential(&subjects) {
                Ok(_) => {
                    compiled += 1;
                    special += has as usize;
                }
                Err(_) => {}
            }
        }
    }
    eprintln!(
        "{compiled} random programs compiled, {special} with a repetition or a back reference"
    );
    assert!(special > 600, "{special} compiled");
}

/// Characters >= 0x80: read as UTF-8 characters, and as bytes in a
/// single-byte encoding.
#[test]
fn jit_non_ascii() {
    let long = format!(
        "{}末尾 end, 終わり。",
        "日本語のテキスト、text と 123。\n".repeat(60)
    );
    let subjects: Vec<&[u8]> = [
        "",
        "a",
        "é",
        "aé",
        "éa",
        "日本語",
        "日本語 text",
        "text 日本語",
        "こんにちは、世界。",
        "名前: 山田 太郎, 年齢: 42",
        "key=値, other=другой",
        "カタカナ ひらがな 漢字 abc",
        "a,b,あ,い,,う",
        "😀 emoji 🎉🎉 x",
        "한국어 텍스트",
        "ไทย ภาษา",
        "ǅ ß ſ K",
        "\u{7ff}\u{800}\u{ffff}\u{10000}\u{10ffff}",
        "\u{d7ff}\u{e000} \u{fffd}",
        "a\u{300}e\u{301}",
        "“quoted” — dash…",
        "１２３ 全角ＡＢＣ",
        "x\u{a0}y\u{3000}z",
        long.as_str(),
    ]
    .iter()
    .map(|s| s.as_bytes())
    .collect();
    let upgrade = "日本語 text 123\n".repeat(600);
    let mut compiled = 0;
    let patterns = [
        ".",
        ".+",
        ".*?,",
        "(?m).+",
        "[^,]+",
        "[^,\\s]+",
        "[^a-z]+",
        "\\S+",
        "\\s+",
        "\\w+",
        "\\W+",
        "\\d+",
        "\\D+",
        "[ぁ-ん]+",
        "[ァ-ヶー]+",
        "[一-龠]+",
        "[ぁ-んa-z]+",
        "[^ぁ-ん]+",
        "\\p{Han}+",
        "\\p{Hiragana}+\\p{Han}",
        "[[:alpha:]]+",
        "[[:space:]]",
        "[[:punct:]]+",
        "(\\w+)[:：]\\s*(\\S+)",
        "(.)(.)",
        "(?:.,)+",
        ".{3}",
        "(.)\\1",
        "[^ ]+ [^ ]+",
        "\\w+(?=、)",
        "(?<=、)\\w+",
        "(?<!\\w)\\w",
        "\\b\\w+\\b",
        "\\B.",
        "\\b",
        "(?<=[ぁ-ん])\\w",
        "(?<=.)a",
        "(?<=.)[^a]",
        "(?<![^a ])\\S",
        "(?<=\\S)\\s",
        "(?<=日本)語",
        "(?<!é)a",
        "(?<=\\w\\w)\\W",
        "(?m)(?<=.)$",
        "a.b",
        "é",
        "日本",
        "(?i)é",
        "[é]",
        "[^é]",
        "\\A.*\\z",
        "\\A[^\\n]*$",
        "[😀-🙏]",
        "[\\u{10000}-\\u{10ffff}]+",
        "\\X",
    ];
    for pattern in patterns {
        let regex = Regex::new(pattern).unwrap_or_else(|e| panic!("{pattern:?}: {e:?}"));
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(upgrade.as_bytes(), 0, &mut Region::new());
            }
            match regex.matcher.jit_differential(&subjects) {
                Ok(n) => {
                    assert!(n > 0, "{pattern:?}: no call answered");
                    compiled += 1;
                }
                Err("op") => eprintln!("not compiled (tier {tier}): {pattern:?}"),
                Err(why) => panic!("{pattern:?}: {why}"),
            }
        }
    }
    eprintln!("{compiled} of {} compiled", 2 * patterns.len());
    assert!(compiled >= 2 * patterns.len() - 12, "{compiled} compiled");

    // Bytes that are not well-formed UTF-8: the code bails where it
    // would read one as a character, so what it answers is naraku's.
    // (Not where a match begins at a stray continuation byte, a position
    // a search skips: monoruby refuses a broken subject before it
    // matches, as CRuby does.)
    let broken: Vec<&[u8]> = vec![
        b"a\xffb",
        b"\x80",
        b"a\xe3\x81",
        b"\xc0\x80",
        b"\xed\xa0\x80x",
        b"\xf4\x90\x80\x80",
        b"\xe3\x81\x82\xe3",
        b"ab\xc3",
        b"\xf0\x9f\x98",
        b"\xe3\x81xy",
        b"\xe3xx",
        b"\xf0\x9f\x98xz",
        b"\xf0\x9fxxz",
    ];
    for pattern in [
        ".",
        ".+",
        "[^,]+",
        "\\w+",
        "\\S+",
        "[ぁ-ん]+",
        "a.",
        "a(.)\\1",
    ] {
        let regex = Regex::new(pattern).unwrap();
        regex.matcher.jit_differential(&broken).unwrap();
    }

    // A single-byte encoding: a byte >= 0x80 is a character.
    let bytes: Vec<&[u8]> = vec![
        b"",
        b"a",
        b"\xe9",
        b"a\xe9b",
        b"\xff\xfe\x00\x01",
        b"caf\xe9, na\xefve",
        b"\x80\x81 \xa0\xbf",
        b"key=\xc0\xc1\xc2;",
    ];
    for encoding in [OnigmoEncoding::ASCII, OnigmoEncoding::ISO_8859_1] {
        for pattern in [
            ".",
            ".+",
            "[^,]+",
            "[^,\\s]+",
            "\\w+",
            "\\W+",
            "\\S+",
            "[a-z]+",
            "[^a-z]+",
            "(.)(.)",
            "a.b",
            "\\b\\w+\\b",
            "(?<=a).",
            "(?<!a).",
            "(?<=.)b",
            "(?<=a.)b",
            "(?m:(?<=.)b)",
            "[\\x80-\\xff]+",
            "[^\\x80-\\xff]+",
            "\\xe9",
            "[\\xe9]",
        ] {
            let regex = Regex::new_bytes_with_encoding(pattern.as_bytes(), 0, encoding)
                .unwrap_or_else(|e| panic!("{pattern:?}: {e:?}"));
            match regex.matcher.jit_differential(&bytes) {
                Ok(n) => assert!(n > 0, "{encoding:?} {pattern:?}: no call answered"),
                Err("op") => eprintln!("not compiled ({encoding:?}): {pattern:?}"),
                Err(why) => panic!("{encoding:?} {pattern:?}: {why}"),
            }
        }
    }
}

/// The table the code reads a character >= 0x80 by, against the
/// standard library's validation: every lead byte with every second
/// byte, completed with continuation bytes.
#[test]
fn utf8_table_is_well_formed_utf8() {
    let table = jit::utf8_table();
    for lead in 0..256usize {
        let (len, lo, span) = (table[lead], table[256 + lead], table[512 + lead]);
        if lead < 0x80 {
            // A character of one byte: the code reads it by itself.
            assert_eq!(len, 0, "{lead:#x}");
            continue;
        }
        let mut accepted = false;
        for second in 0..=255u8 {
            let said = len != 0 && second.wrapping_sub(lo) <= span;
            let valid = (2..=4usize).find(|&n| {
                let mut bytes = vec![lead as u8, second];
                bytes.resize(n, 0x80);
                std::str::from_utf8(&bytes).is_ok()
            });
            assert_eq!(said, valid.is_some(), "{lead:#x} {second:#x}");
            if let Some(n) = valid {
                assert_eq!(len as usize, n, "{lead:#x} {second:#x}");
                accepted = true;
            }
        }
        assert_eq!(len != 0, accepted, "{lead:#x}");
    }
}

/// Random patterns against random subjects with characters >= 0x80.
#[test]
fn jit_non_ascii_random() {
    let mut seed = 0x0fed_cba9_8765_4321u64;
    let mut rand = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    fn atom(rand: &mut dyn FnMut(usize) -> usize, depth: usize) -> String {
        const ATOMS: &[&str] = &[
            "a",
            "あ",
            "é",
            ".",
            "[^a]",
            "[^あ]",
            "[あ-ん]",
            "[a-zあ]",
            "\\w",
            "\\W",
            "\\s",
            "\\S",
            "\\d",
            "\\b",
            "^",
            "$",
            " ",
            "[^ ]",
            "😀",
            "[é-ん]",
            "\\p{Han}",
            "日",
        ];
        if depth < 3 && rand(4) == 0 {
            let open = ["(", "(?:", "(?=", "(?!", "(?>", "(?<=", "(?<!"][rand(7)];
            if open.starts_with("(?<") {
                let inner = ["a", "あ", ".", "\\w", "[^a]", "[あ-ん]", "\\S", "日"][rand(8)];
                return format!("{open}{inner})");
            }
            let inner = seq(rand, depth + 1);
            let alt = if rand(2) == 0 {
                format!("|{}", seq(rand, depth + 1))
            } else {
                String::new()
            };
            format!("{open}{inner}{alt})")
        } else {
            ATOMS[rand(ATOMS.len())].to_string()
        }
    }
    fn seq(rand: &mut dyn FnMut(usize) -> usize, depth: usize) -> String {
        let mut s = String::new();
        for _ in 0..1 + rand(3) {
            s.push_str(&atom(rand, depth));
            s.push_str(["", "", "", "*", "+", "?", "*?", "+?", "{2}", "{1,2}"][rand(10)]);
        }
        s
    }
    let mut subjects = vec![];
    for _ in 0..28 {
        let n = rand(10);
        let s: String = (0..n)
            .map(|_| ['a', 'あ', 'ん', 'é', ' ', '日', '1', '😀', 'b', '\n', '、'][rand(11)])
            .collect();
        subjects.push(s);
    }
    let subjects: Vec<&[u8]> = subjects.iter().map(|s| s.as_bytes()).collect();
    let long = "あa 日1\n".repeat(800);
    let (mut compiled, mut answered) = (0, 0);
    for _ in 0..2500 {
        let pattern = seq(&mut rand, 0);
        let Ok(regex) = Regex::new(&pattern) else {
            continue;
        };
        for tier in 0..2 {
            if tier == 1 {
                let _ = regex.search_with_region(long.as_bytes(), 0, &mut Region::new());
            }
            if let Ok(n) = regex.matcher.jit_differential(&subjects) {
                compiled += 1;
                answered += n;
            }
        }
    }
    eprintln!("{compiled} random programs compiled, {answered} calls answered");
    // The tests of one process share the code area, which may be full.
    assert!(compiled > 1500, "{compiled} compiled");
}

/// Random patterns over a small alphabet against random subjects: the
/// shapes the list above does not think of.
#[test]
fn jit_matches_naraku_random() {
    // xorshift, fixed seed.
    let mut seed = 0x2545_f491_4f6c_dd1du64;
    let mut rand = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    fn atom(rand: &mut dyn FnMut(usize) -> usize, depth: usize) -> String {
        const ATOMS: &[&str] = &[
            "a", "b", "ab", "ba", ".", "[ab]", "[^a]", "\\w", "\\d", "\\s", "\\b", "\\B", "^", "$",
            "\\A", "\\z", "\\Z", "x", "\\n", "[a-c]", "é",
        ];
        if depth < 3 && rand(4) == 0 {
            let inner = seq(rand, depth + 1);
            let alt = if rand(2) == 0 {
                format!("|{}", seq(rand, depth + 1))
            } else {
                String::new()
            };
            let open = ["(", "(?:"][rand(2)];
            format!("{open}{inner}{alt})")
        } else {
            ATOMS[rand(ATOMS.len())].to_string()
        }
    }
    fn seq(rand: &mut dyn FnMut(usize) -> usize, depth: usize) -> String {
        let mut s = String::new();
        for _ in 0..1 + rand(3) {
            s.push_str(&atom(rand, depth));
            s.push_str(["", "", "*", "+", "?", "*?", "+?", "??", "{1,2}"][rand(9)]);
        }
        s
    }
    let mut subjects = vec![];
    for _ in 0..24 {
        let n = rand(10);
        let s: String = (0..n)
            .map(|_| ['a', 'b', 'x', ' ', '\n', '1', 'c'][rand(7)])
            .collect();
        subjects.push(s);
    }
    subjects.push("aé b".to_string());
    let subjects: Vec<&[u8]> = subjects.iter().map(|s| s.as_bytes()).collect();
    let long = "ab x\n".repeat(1200);
    let mut compiled = 0;
    for _ in 0..1500 {
        let mut pattern = seq(&mut rand, 0);
        if rand(3) == 0 {
            pattern = format!("{pattern}|{}", seq(&mut rand, 0));
        }
        let Ok(regex) = Regex::new(&pattern) else {
            continue;
        };
        if regex.matcher.jit_differential(&subjects).is_ok() {
            compiled += 1;
        }
        // The full compile.
        let _ = regex.search_with_region(long.as_bytes(), 0, &mut Region::new());
        if regex.matcher.jit_differential(&subjects).is_ok() {
            compiled += 1;
        }
    }
    eprintln!("{compiled} random programs compiled");
    // Many shapes need instructions the JIT leaves to naraku (counted
    // repeats, empty-loop checks, ...).
    assert!(compiled > 800, "{compiled} compiled");
}

/// A match that backtracks without end runs out of the budget and is
/// naraku's (which memoizes it).
#[test]
fn jit_budget() {
    let regex = Regex::new("(?:a|aa)+c").unwrap();
    let s = "a".repeat(60);
    let mut region = Region::new();
    for _ in 0..3000 {
        assert_eq!(
            regex
                .match_at_with_region(s.as_bytes(), 0, &mut region)
                .unwrap(),
            None
        );
    }
}

/// Only encodings whose bytes < 0x80 are whole characters are compiled:
/// in Shift_JIS `\x95\x5c` is one character whose second byte reads as
/// `\`, so trying the positions byte by byte would find a `\` there.
#[test]
fn jit_encodings() {
    for (encoding, compiles) in [
        (OnigmoEncoding::UTF8, true),
        (OnigmoEncoding::ASCII, true),
        (OnigmoEncoding::ISO_8859_1, true),
        (OnigmoEncoding::Shift_JIS, false),
        (OnigmoEncoding::Windows_31J, false),
        (OnigmoEncoding::EUC_JP, false),
        (OnigmoEncoding::Big5, false),
        (OnigmoEncoding::GB18030, false),
    ] {
        let regex = Regex::new_bytes_with_encoding(b"\\\\,", 0, encoding).unwrap();
        let r = regex.matcher.jit_differential(&[b"\x95\x5c,\n", b"a\\,"]);
        assert_eq!(r.is_ok(), compiles, "{encoding:?}: {r:?}");
        if !compiles {
            assert_eq!(r, Err("encoding"));
        }
    }
}

/// Long forward searches must use the prefilter without changing the
/// original search start (\G), byte offsets, or capture contents.
#[test]
fn jit_prefilter_long() {
    let cases = [
        (
            "(?:abc|def)([0-9]+)",
            format!("{}abc123", "x".repeat(4096)),
            0,
            Some((4096, 4102)),
            Some((4099, 4102)),
        ),
        (
            "(?:abc|def)([0-9]+)",
            format!("{}abc123", "€".repeat(1024)),
            0,
            Some((3072, 3078)),
            Some((3075, 3078)),
        ),
        ("(?:abc|def)([0-9]+)", "x".repeat(4096), 0, None, None),
        ("(?:abc|def)([0-9]+)", "abcX".repeat(1024), 0, None, None),
        (
            "\\G(abc)|def",
            format!("xxabc{}", "x".repeat(4096)),
            2,
            Some((2, 5)),
            Some((2, 5)),
        ),
        (
            "\\G(abc)|def",
            format!("xx{}abc", "x".repeat(4096)),
            2,
            None,
            None,
        ),
        // A failed first candidate, then a match past the byte-filter
        // window, where the prefilter takes over again.
        (
            "(?:abc|def)([0-9]+)z",
            format!("{}abc1{}abc12z", "x".repeat(20), "x".repeat(2000)),
            0,
            Some((2024, 2030)),
            Some((2027, 2029)),
        ),
        // The same with the window ending inside a character.
        (
            "(?:abc|def)([0-9]+)z",
            format!("{}abc12{}abc12z", "x".repeat(20), "€".repeat(700)),
            0,
            Some((2125, 2131)),
            Some((2128, 2130)),
        ),
        // A match inside the window, after the probe.
        (
            "(?:abc|def)([0-9]+)",
            format!("{}abcX{}abc12", "x".repeat(40), "y".repeat(300)),
            0,
            Some((344, 349)),
            Some((347, 349)),
        ),
        // Dense false candidates beyond the try budget, then a match.
        (
            "(?:abc|def)([0-9]+)z",
            format!("{}abc7z", "abc1".repeat(200)),
            0,
            Some((800, 805)),
            Some((803, 804)),
        ),
        // No ASCII-table filter: a pattern whose first instruction is a
        // character class that admits any byte >= 0x80.
        (
            "[^a](z)",
            format!("{}€z", "a".repeat(100)),
            0,
            Some((100, 104)),
            Some((103, 104)),
        ),
        // Close candidates all along a long text: the byte filter goes
        // on past the first window (the prefilter of this body, a Teddy
        // of many literals, is slow where spaces are frequent).
        (
            "\\s+(\\d)",
            format!("{}  1", "hello world foo bar baz qux ".repeat(200)),
            0,
            Some((5599, 5603)),
            Some((5602, 5603)),
        ),
        (
            "\\s+(\\d)",
            "hello world foo bar baz qux ".repeat(300),
            0,
            None,
            None,
        ),
        // A run without candidates, close candidates, a run without
        // again: the prefilter, the byte filter, the prefilter.
        (
            "\\s+(\\d)",
            format!(
                "{}{}{} 7",
                "x".repeat(3000),
                "hello world foo bar baz qux ".repeat(100),
                "x".repeat(3000)
            ),
            0,
            Some((8800, 8802)),
            Some((8801, 8802)),
        ),
        // Close candidates past the first window, then far ones.
        (
            "(?:abc|def)([0-9]+)z",
            format!("{}{}abc5z", "abcX".repeat(2000), "x".repeat(5000)),
            0,
            Some((13000, 13005)),
            Some((13003, 13004)),
        ),
        // Windows that end inside a character.
        (
            "\\s+(\\d)",
            format!("{} 5", "é hello ".repeat(800)),
            0,
            Some((7199, 7202)),
            Some((7201, 7202)),
        ),
        // Text with characters >= 0x80 here and there.
        (
            "\\s+(\\d)",
            format!(
                "{} 4",
                format!("{}— ", "hello world foo bar baz qux ".repeat(5)).repeat(40)
            ),
            0,
            Some((5759, 5762)),
            Some((5761, 5762)),
        ),
        // `\s` has no character >= 0x80: U+3000 is not one, and its
        // bytes are not candidates.
        (
            "\\s+(\\d)",
            format!("{}x\u{3000}7", "hello world foo bar baz qux ".repeat(100)),
            0,
            None,
            None,
        ),
        // A set with such a character: the match begins at a candidate
        // the code cannot try, and naraku tries it.
        (
            "[\\s\u{3000}]+(\\d)",
            format!("{}x\u{3000}7", "hello world foo bar baz qux ".repeat(100)),
            0,
            Some((2801, 2805)),
            Some((2804, 2805)),
        ),
        (
            "[\\s\u{3000}]+(\\d)",
            format!(
                "{} 4",
                format!("{}— ", "hello world foo bar baz qux ".repeat(5)).repeat(40)
            ),
            0,
            Some((5759, 5762)),
            Some((5761, 5762)),
        ),
        // One literal behind a run: no probe, the prefilter answers.
        (r"(\w+)@example\.com", "x".repeat(5000), 0, None, None),
        (
            r"(\w+)@example\.com",
            format!("{} bob@example.com", "x".repeat(5000)),
            0,
            Some((5001, 5016)),
            Some((5001, 5004)),
        ),
        // A search that cannot be driven from outside: the probe alone.
        (
            ".*(foo)",
            "hello world foo bar baz qux ".repeat(200),
            0,
            Some((0, 5587)),
            Some((5584, 5587)),
        ),
        // A match at once, within the few steps of the probe.
        (
            "[ab](...)",
            "abcX".repeat(1000),
            0,
            Some((0, 4)),
            Some((1, 4)),
        ),
        // Tries that run again over what the last one read.
        (
            r"(\d+)\z",
            format!("{}77", "id=12 ok\n".repeat(600)),
            0,
            Some((5400, 5402)),
            Some((5400, 5402)),
        ),
        (
            "\\z()",
            "x".repeat(4096),
            0,
            Some((4096, 4096)),
            Some((4096, 4096)),
        ),
    ];
    for (pattern, subject, start, whole, group) in cases {
        let regex = Regex::new(pattern).unwrap();
        let mut region = Region::new();
        for _ in 0..3500 {
            let found = regex
                .search_with_region(subject.as_bytes(), start, &mut region)
                .unwrap();
            assert_eq!(found, whole.map(|p| p.0), "{pattern:?}");
            if whole.is_some() {
                assert_eq!(region.pos(0), whole, "{pattern:?}");
                assert_eq!(region.pos(1), group, "{pattern:?}");
            }
            assert_eq!(
                regex.is_match_from(subject.as_bytes(), start).unwrap(),
                whole.is_some(),
                "{pattern:?}"
            );
        }
    }
}

/// Exercise the exact entry used by the Ruby JIT, including its second
/// stack frame, rather than going through a normal Regex search.
#[test]
fn predicate_entries_match_naraku() {
    let mut compiled = 0;
    let mut answered = 0;
    let mut subjects = SUBJECTS
        .iter()
        .filter(|s| s.is_ascii())
        .map(|s| s.to_string())
        .collect::<Vec<_>>();
    for n in [15, 16, 31, 32, 33, 64, 1024, 8192] {
        subjects.push("x".repeat(n));
        subjects.push(format!("{}abc", "x".repeat(n - 3)));
    }
    for pattern in PATTERNS {
        let re = Regex::new(pattern).unwrap();
        let Some(call) = re.matcher.test_predicate() else {
            continue;
        };
        compiled += 1;
        for s in &subjects {
            // SAFETY: live owner, its published entry and an ASCII slice.
            let result = unsafe { call(&re.matcher, s.as_ptr(), s.len()) };
            assert!((-3..=1).contains(&result));
            let oracle = PredicateSite(&re.matcher)
                .finish(s.as_bytes(), result)
                .unwrap();
            if result >= 0 {
                answered += 1;
                assert_eq!(result, oracle as i64, "{pattern:?} {s:?}");
            }
        }
    }
    assert!(compiled > 50 && answered > 1000);
}

#[test]
fn predicate_unsupported_disables_only_long_search() {
    let re = Regex::new("foobar1").unwrap();
    re.is_linear_time(); // Ensure the full body with literal search.
    let call = re.matcher.test_predicate().unwrap();
    // SAFETY: the matcher and each ASCII slice remain live during the call.
    let run = |s: &[u8]| unsafe { call(&re.matcher, s.as_ptr(), s.len()) };
    assert_eq!(run(&[b'x'; 64]), -2);
    // A leading hit would succeed in the probe if the route were still on.
    assert_eq!(run(b"foobar1xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"), -2);
    assert_eq!(run(b"foobar1"), 1);
}

#[test]
fn predicate_bail_restarts_and_disables_only_long_search() {
    let re = Regex::new(r"\A(?:(?:a|aa)+c|a+)\z").unwrap();
    let call = re.matcher.test_predicate().unwrap();
    let site = re.predicate_site().unwrap();
    let s = [b'a'; 80];
    for _ in 0..64 {
        // SAFETY: as above. The first arm exhausts the shared budget.
        let result = unsafe { call(&re.matcher, s.as_ptr(), s.len()) };
        assert_eq!(result, -1);
        assert!(site.finish(&s, result).unwrap());
    }
    assert_eq!(unsafe { call(&re.matcher, s.as_ptr(), s.len()) }, -2);
    assert_eq!(unsafe { call(&re.matcher, s.as_ptr(), 2) }, 1);
}

/// A long predicate search whose tries give up on an ASCII subject (the
/// step budget runs out at 0) hands them to naraku one by one. naraku
/// writes the groups of the match it finds at 1, so it needs a buffer
/// even though the code itself got none.
#[test]
fn predicate_long_hands_tries_back_to_naraku() {
    for pattern in [r"a(?:b|bb)+c|b", r"a(b|bb)+c|(b)"] {
        let re = Regex::new(pattern).unwrap();
        let call = re.matcher.test_predicate().unwrap();
        let site = re.predicate_site().unwrap();
        for s in [
            format!("a{}xad", "b".repeat(40)),
            format!("a{}x{}", "b".repeat(40), "y".repeat(100)),
        ] {
            // SAFETY: the matcher and the ASCII subject are live.
            let result = unsafe { call(&re.matcher, s.as_ptr(), s.len()) };
            assert!((-1..=1).contains(&result), "{pattern:?} {result}");
            assert!(site.finish(s.as_bytes(), result).unwrap());
        }
    }
}

#[test]
fn long_class_predicates_route_without_charging_bails() {
    for (pattern, input, early, hit) in [
        (
            r"\A[a-z]+-[0-9]+\z",
            "a".repeat(300) + "-1",
            "0".repeat(300),
            0,
        ),
        (r"\s+\d", "word ".repeat(70) + "9", " 1".repeat(150), 1),
    ] {
        let re = Regex::new(pattern).unwrap();
        re.is_linear_time();
        let call = re.matcher.test_predicate().unwrap();
        let site = re.predicate_site().unwrap();
        // SAFETY: the matcher and the ASCII subject are live.
        let run = |s: &str| unsafe { call(&re.matcher, s.as_ptr(), s.len()) };
        let cutoff = crate::jit::RUN_THRESHOLD;
        assert_ne!(run(&input[..cutoff - 1]), -3);
        assert_eq!(run(&input[..cutoff]), -3);
        for _ in 0..80 {
            let result = run(&input);
            assert_eq!(result, -3, "{pattern}");
            assert!(site.finish(input.as_bytes(), result).unwrap());
            assert!(re.is_match_from(input.as_bytes(), 0).unwrap());
        }
        assert_eq!(run(&early), hit);
        if pattern.starts_with(r"\A") {
            for i in 0..128 {
                let mut prefix = input.clone().into_bytes();
                prefix[i] = b'!';
                assert_eq!(run(std::str::from_utf8(&prefix).unwrap()), 0);
            }
        }
        assert_eq!(run(&input[..16]), 0);
    }
}

/// `scan`, `gsub` and `split` leave a long subject to naraku's walk only
/// when the JIT has no code for its searches: not while the program is
/// cold, since those searches have to be counted, and not once it is
/// compiled, whatever groups or leading run it has.
#[test]
fn walks_are_narakus_only_without_code_for_long_searches() {
    for pattern in [
        r"(\w+)=(\w+)",
        r"<(\w+)([^>]*)>",
        r"(?:abc|def)(\d+)",
        r"\w+=\w+",
    ] {
        let re = Regex::new(pattern).unwrap();
        assert!(!re.prefer_iter(128), "cold: {pattern}");
        re.matcher.test_predicate().unwrap();
        assert!(!re.prefer_iter(128), "compiled: {pattern}");
    }
    // A program the JIT declines, as it does a subexpression call.
    let re = Regex::new(r"(?<w>[a-z]+)-(?<n>\d+)(?:,\g<n>)?").unwrap();
    assert!(re.matcher.test_predicate().is_none());
    assert!(re.prefer_iter(128));
    assert!(!re.prefer_iter(127));
    // One whose first long search has switched that route off.
    let re = Regex::new(r"(.*)foo").unwrap();
    re.is_linear_time(); // The full body, which is searched line by line.
    re.matcher.test_predicate().unwrap();
    assert!(!re.prefer_iter(128));
    assert!(!re.is_match_from(&[b'x'; 200], 0).unwrap());
    assert!(re.prefer_iter(128));
}
