//! A block a helper runs for its instruction has the instruction's line
//! as its caller's (#2285); the circular-require warning carries CRuby's
//! location prefix and old-style backtrace (#2300); a JIT-compiled
//! `ary[i] = v` reports the index as written in its IndexError (#2306).

extern crate monoruby;
use monoruby::tests::*;

/// A Hash's default proc, run by the `[]` instruction's helper, sees the
/// `h[k]` line — in `caller` and in the backtrace of an error it raises.
/// Interpreted only: compiled code calls `Hash#[]` itself for an Integer
/// key, whose frame then stands between (`hash_index`).
#[test]
fn default_proc_caller_line() {
    run_test_once(
        r##"
        # Lines relative to this one: `run_test` runs the code under a
        # wrapper of its own.
        base = __LINE__
        strip = ->(l) { l.sub(/\A.*:(\d+):in /) { "#{$1.to_i - base}:in " } }
        d = Hash.new { |h, k| strip.(caller(0)[1]) }
        e = Hash.new { |h, k| raise "x" }
        def f2285(e, strip)
          e[2]
        rescue => ex
          ex.backtrace[0..1].map(&strip)
        end
        res = []
        res << d[1]
        res << f2285(e, strip)
        res << [1].map { d[3] }
        res
        "##,
    );
}

/// The warning goes through `Warning.warn` with no category, the
/// requiring line in front twice, the backtrace outermost first with
/// unqualified labels, and a blank line at the end.
#[test]
fn circular_require_warning() {
    run_test_once(
        r##"
        dir = File.join(ENV["TMPDIR"] || "/tmp", "mrb_circ2300_#{Process.pid}")
        Dir.mkdir(dir) unless File.exist?(dir)
        a = File.join(dir, "circ_a.rb")
        b = File.join(dir, "circ_b.rb")
        File.write(a, "class CircA2300\n  def run = yield\n  def go = run { require_relative 'circ_b' }\nend\nCircA2300.new.go\n")
        File.write(b, "require #{a.inspect}\n")
        $w = []
        module Warning
          def self.warn(m, category: nil) = $w << [m, category]
        end
        old, $VERBOSE = $VERBOSE, true
        begin
          require a
        ensure
          $VERBOSE = old
        end
        File.delete(a, b)
        Dir.rmdir(dir)
        $w.map do |m, c|
          [m.gsub(dir, "DIR").gsub(/from (?!DIR)\S*:(\d+)/, 'from MAIN:\1'), c]
        end
        "##,
    );
}

/// A too-negative Integer index (`i < -ary.size`) on a compiled store.
#[test]
fn array_index_assign_too_negative() {
    run_test(
        r##"
        def set2306(r, i) = r[i] = 1
        res = []
        100.times do |k|
          begin
            set2306([0, 0, 0, 0], k % 10 == 9 ? -9 : 0)
          rescue IndexError => e
            res << e.message
          end
        end
        big = (0...20).to_a
        20.times do |k|
          begin
            set2306(big, k % 2 == 0 ? -25 : 3)
          rescue IndexError => e
            res << e.message
          end
        end
        res.uniq
        "##,
    );
}
