//! The regexp engine alone, without Ruby: `naraku_regex` called directly
//! over the shapes of benchmark/regexp_prefilter.rb and a few more (a
//! word class, `.*`, a literal, whitespace runs).
//!
//! USAGE: cargo run --release -p naraku_regex --example regexp_pfbench [NAME]
//! Prints the median of five runs for each case whose name contains NAME.
//! `MONORUBY_REGEXP_JIT=0` gives naraku without the JIT.
use naraku_regex::{Regex, Region};
use std::time::Instant;

fn bench(name: &str, pat: &str, subj: &str, cap: bool) {
    let re = Regex::new(pat).unwrap();
    let mut region = Region::new();
    let s = subj.as_bytes();
    let expect = re.is_match_from(s, 0).unwrap();
    let mut run = |n: usize| {
        let mut hits = 0;
        for _ in 0..n {
            let r = if cap {
                re.search_with_region(s, 0, &mut region).unwrap().is_some()
            } else {
                re.is_match_from(s, 0).unwrap()
            };
            if r {
                hits += 1;
            }
        }
        assert_eq!(hits, if expect { n } else { 0 });
    };
    run(5000);
    let t = Instant::now();
    run(2000);
    let per = t.elapsed().as_secs_f64() / 2000.0;
    let n = ((0.05 / per) as usize).clamp(200, 2_000_000);
    let mut v = vec![];
    for _ in 0..5 {
        let t = Instant::now();
        run(n);
        v.push(t.elapsed().as_secs_f64() * 1e9 / n as f64);
    }
    v.sort_by(|a, b| a.partial_cmp(b).unwrap());
    println!("{name:<28} {:>4}B {:>10.1} ns", s.len(), v[2]);
}

fn main() {
    let only = std::env::args().nth(1);
    let words = "hello world foo bar baz qux ".repeat(40);
    let cases: Vec<(&str, &str, String, bool)> = vec![
        (
            "early64",
            "(?:abc|def)([0-9]+)",
            format!("abc1{}", "x".repeat(60)),
            true,
        ),
        (
            "early256",
            "(?:abc|def)([0-9]+)",
            format!("abc1{}", "x".repeat(252)),
            true,
        ),
        (
            "late100",
            "(?:abc|def)([0-9]+)",
            format!("{}abc1", "x".repeat(96)),
            true,
        ),
        (
            "late512",
            "(?:abc|def)([0-9]+)",
            format!("{}abc1", "x".repeat(508)),
            true,
        ),
        ("miss512", "(?:abc|def)([0-9]+)", "x".repeat(512), false),
        ("dense200", "(?:abc|def)([0-9]+)", "abcX".repeat(50), false),
        (
            "dense1000",
            "(?:abc|def)([0-9]+)",
            "abcX".repeat(250),
            false,
        ),
        (
            "wordclass_miss300",
            "[a-z]+[0-9]",
            words[..300].to_string(),
            false,
        ),
        (
            "wordclass_miss1000",
            "[a-z]+[0-9]",
            words[..1000].to_string(),
            false,
        ),
        (
            "wordclass_late300",
            "[a-z]+[0-9]",
            format!("{}x1", &words[..298]),
            false,
        ),
        (
            "ident_eq_late200",
            "([a-z_]+)\\s*=",
            format!("{}foo =", &words[..195]),
            true,
        ),
        ("dotstar_miss200", ".*foo1", words[..200].to_string(), false),
        (
            "literal_miss500",
            "foobar1",
            words[..500].to_string(),
            false,
        ),
        (
            "ws_late100",
            "\\s+\\d",
            format!("{}  1", &words[..97]),
            false,
        ),
        (
            "late1025",
            "(?:abc|def)([0-9]+)",
            format!("{}abc1", "x".repeat(1021)),
            true,
        ),
        (
            "early10000",
            "(?:abc|def)([0-9]+)",
            format!("abc1{}", "x".repeat(9996)),
            true,
        ),
        (
            "late10000",
            "(?:abc|def)([0-9]+)",
            format!("{}abc1", "x".repeat(9996)),
            true,
        ),
        (
            "dense10000",
            "(?:abc|def)([0-9]+)",
            "abcX".repeat(2500),
            false,
        ),
        (
            "miss1M",
            "(?:abc|def)([0-9]+)",
            "x".repeat(1_000_000),
            false,
        ),
        (
            "ws_late5000",
            "\\s+\\d",
            format!("{}  1", &"hello world foo bar baz qux ".repeat(200)[..4997]),
            false,
        ),
    ];
    for (name, pat, subj, cap) in cases {
        if let Some(o) = &only {
            if !name.contains(o.as_str()) {
                continue;
            }
        }
        bench(name, pat, &subj, cap);
    }
}
