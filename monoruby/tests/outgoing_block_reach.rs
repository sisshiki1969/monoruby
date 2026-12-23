//! A block that leaves the compilation unit takes with it every block it
//! reaches: `gather`'s `each { |x| yield x }` runs `gather`'s own block
//! wherever it is run. When a callee specialized into the unit hands such
//! a block on to code outside it (`def each(&b) = @a.each(&b)`), the
//! locals the reached block stores to (in the frame of `gather`'s caller)
//! must stop being compile-time constants on that path too. They were
//! not, and the join of `gather`'s two returns wrote the stale constants
//! over what the block had stored: `min` answered `nil` (#2786).

extern crate monoruby;
use monoruby::tests::*;

/// `gather` has a path that yields in line (taken by the `fast` objects,
/// so that it is compiled) and one that hands a block on through `each`.
fn script(each: &str, body: &str) -> String {
    format!(
        r##"
        class G
          def initialize(a, fast) = (@a = a; @s = a.join; @fast = fast)
          {each}
          def gather
            if @fast
              i = 0
              while i < @a.size
                yield @a[i]
                i += 1
              end
              return self
            end
            each do |x|
              yield x
            end
            self
          end
          def gather2
            gather {{ |x| yield x }}
            self
          end
          def mymin
            m = nil
            first = true
            gather do |x|
              if first
                m = x
                first = false
              else
                m = x if x < m
              end
            end
            m
          end
          def mycount
            n = 0
            gather {{ |x| n += 1 }}
            n
          end
          def mysum
            s = 0.0
            gather {{ |x| s += x.to_f }}
            s
          end
          def mymin2
            m = nil
            gather2 {{ |x| m = x if m.nil? || x < m }}
            m
          end
        end
        A = [3, 1, 2, 5, 4]
        d = G.new(A, false)
        f = G.new(A, true)
        r = []
        100.times {{ r << ({body}) }}
        r.uniq
        "##
    )
}

const BODY: &str = "[d.mymin, f.mymin, d.mycount, f.mycount, d.mysum, f.mysum, d.mymin2, f.mymin2]";

#[test]
fn named_block_param_handed_on() {
    run_test_once(&script("def each(&b) = @a.each(&b)", BODY));
}

#[test]
fn anonymous_block_param_handed_on() {
    run_test_once(&script("def each(&) = @a.each(&)", BODY));
}

#[test]
fn forwarded_arguments() {
    run_test_once(&script("def each(...) = @a.each(...)", BODY));
}

#[test]
fn handed_on_to_a_native_iterator() {
    run_test_once(&script("def each(&b) = @s.each_char(&b)", BODY));
}

#[test]
fn handed_on_after_other_work() {
    run_test_once(&script(
        r#"def each(&b)
            return to_enum(:each) unless b
            @a.each(&b)
            self
          end"#,
        BODY,
    ));
}

#[test]
fn literal_block_that_yields() {
    run_test_once(&script("def each = @a.each { |x| yield x }", BODY));
}

/// The same through `Enumerable`, whose `__gather_each` has the two paths.
#[test]
fn enumerable_over_a_delegating_each() {
    run_test_once(
        r##"
        class Deleg
          include Enumerable
          def initialize(a) = @a = a
          def each(&b) = @a.each(&b)
        end
        class Chars
          include Enumerable
          def initialize(s) = @s = s
          def each(&b) = @s.each_char(&b)
        end
        A = [3, 1, 2, 5, 4]
        d = Deleg.new(A)
        c = Chars.new("31254")
        r = []
        100.times do
          A.each_slice(2).first
          A.inject { |a, b| a + b }
          r << [d.min, d.max, d.minmax, d.count, d.inject { |a, b| a + b }, d.reduce(:+),
                d.min_by { |x| -x }, d.max_by { |x| -x }, d.sum, d.first, d.include?(5),
                c.min, c.max, c.count, c.min_by { |x| x }, c.minmax]
        end
        r.uniq
        "##,
    );
}
