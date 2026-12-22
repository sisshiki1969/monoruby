//! What the collector's malloc trigger has to see, and how far it may
//! drift from what is live (issues #2578 and #2581).
//!
//! The trigger and the amount it is compared with are the process's, not
//! an interpreter's, so each case runs the binary: in the harness the
//! other tests' interpreters would move both.

use std::process::Command;

/// Run `code` and return what it printed.
fn run(code: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .env_remove("RUBYPATH")
        .arg("--disable=gems")
        .arg("-e")
        .arg(code)
        .output()
        .expect("spawn monoruby");
    assert!(
        out.status.success(),
        "exited with {:?}\nstderr: {}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8(out.stdout).unwrap().trim().to_string()
}

/// 125 MB of String buffers, none of them live for long. The trigger has
/// to stay near what is live: it used to sit at one and a half times live
/// *plus the garbage* of the collection that set it, since the sweep that
/// frees the garbage runs later, so this loop collected five times and
/// held ~190 MB of dead buffers (#2581). CRuby 4.0.9 collects 15 times.
#[test]
fn short_lived_buffers_keep_the_collector_running() {
    let collections: usize = run(r##"
            before = GC.count
            50_000.times { "x" * 2500 }
            puts GC.count - before
        "##)
    .parse()
    .unwrap();
    assert!(collections >= 10, "{collections} collections");
}

/// A compiled pattern is a few KB of the regexp engine's own heap and one
/// cell. The collector has to hear of the former, or a loop that makes
/// Regexps runs on the arena's pressure alone: once for these 40,000
/// (#2578).
#[test]
fn compiled_regexps_count_toward_the_trigger() {
    let collections: usize = run(r##"
            before = GC.count
            40_000.times { |i| Regexp.new("foo#{i}bar") }
            puts GC.count - before
        "##)
    .parse()
    .unwrap();
    assert!(collections >= 4, "{collections} collections");
}

/// A pattern is freed with the last Regexp that holds it. The compile
/// cache used to own every pattern the process had compiled, by each of
/// these four ways in (#2578: +537 MB for 200,000 of them, where CRuby
/// grows by 1 MB).
#[test]
fn patterns_are_freed_with_their_regexps() {
    let grown: isize = run(r##"
            GC.start
            before = GC.stat(:malloc_increase_bytes)
            20_000.times do |i|
              Regexp.new("foo#{i}bar")
              /baz#{i}qux/
              "haystack".match?("needle#{i}")
              "haystack".scan("straw#{i}")
            end
            GC.start
            puts GC.stat(:malloc_increase_bytes) - before
        "##)
    .parse()
    .unwrap();
    assert!(grown < 8 << 20, "{grown} bytes left of 80,000 patterns");
}
