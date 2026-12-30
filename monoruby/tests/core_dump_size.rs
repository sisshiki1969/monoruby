//! The address space an interpreter reserves and does not use is left out
//! of a core dump (#3337), and what it does use is in. Read off the kernel's
//! own account of the process (`dd` in `/proc/self/smaps`: `MADV_DONTDUMP`)
//! rather than by dumping one.

#![cfg(target_os = "linux")]

use std::process::Command;

/// `check` prints whether a dump leaves out the bulk of the address space,
/// whether little is kept, and the mappings left out that have pages in use.
/// Of those only the large ones count, as what is left of a reservation is:
/// the kernel leaves pages of its own out as well, such as `[vvar]` and the
/// one a recent glibc keeps the vDSO `getrandom`'s state in.
const MAPS: &str = r##"
    def check(where)
      maps = File.read("/proc/self/smaps").split(/^(?=\h+-\h+ )/)
      out, kept = maps.partition { |m| m[/^VmFlags:.*/].split.include?("dd") }
      kib = ->(m) { m[/^Size:\s+(\d+)/, 1].to_i }
      in_use = out.select { |m| kib.(m) >= 16 << 10 && m[/^Rss:\s+(\d+)/, 1] != "0" }
      puts "#{where}: #{out.sum(&kib) >> 20 >= 60} #{kept.sum(&kib) >> 20 < 4} #{in_use.map { |m| m.lines[0] }}"
    end
"##;

fn run(script: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .args(["--disable=gems", "-e", &format!("{MAPS}{script}")])
        .output()
        .expect("failed to run monoruby");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

#[test]
fn a_dump_leaves_out_what_is_reserved_only() {
    assert_eq!(run(r#"check "start""#), "start: true true []\n");
}

/// The arena's part in the dump grows with it: none of the pages in use
/// lies in a mapping that is left out.
#[test]
fn a_dump_keeps_the_objects() {
    // Under gc-stress every iteration collects.
    let n = if cfg!(feature = "gc-stress") {
        1_000
    } else {
        1_000_000
    };
    assert_eq!(
        run(&format!(
            r#"
            a = Array.new({n}) {{ Object.new }}
            check "grown"
            "#
        )),
        "grown: true true []\n"
    );
}

/// A forked child maps the unused part of the JIT's code pages afresh.
#[test]
fn a_dump_of_a_forked_child() {
    assert_eq!(
        run(r#"
            Process.wait(fork { check "child" })
            check "parent"
        "#),
        "child: true true []\nparent: true true []\n"
    );
}
