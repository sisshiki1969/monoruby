//! `IO#reopen(io)` gives the receiver the class of the other IO. An
//! instance variable's slot belongs to the class, so the values have to
//! move to the slots the new class has for their names (#3261), and
//! compiled code that runs a method of the receiver has to notice.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
class File
  def seed_file_ivars
    @m = 8; @s = 9; @q = 7
  end
end
File.open("/dev/null") { |f| f.seed_file_ivars }
"#;

#[test]
fn values_follow_their_names() {
    run_test_with_prelude(
        r#"
        r, w = IO.pipe
        f = File.open("/dev/null")
        r.instance_variable_set(:@a, 1)
        r.instance_variable_set(:@q, 2)
        r.instance_variable_set(:@s, 3)
        r.reopen(f)
        seen = [r.class, r.instance_variables]
        seen << [:@a, :@q, :@s, :@m].map { |n| r.instance_variable_get(n) }
        r.instance_variable_set(:@m, 4)
        seen << r.instance_variables << f.instance_variables
        [r, w, f].each(&:close)
        seen
        "#,
        PRELUDE,
    );
}

#[test]
fn removed_names_and_singleton_classes() {
    run_test_with_prelude(
        r#"
        r, w = IO.pipe
        f = File.open("/dev/null")
        def r.own = 1
        r.instance_variable_set(:@a, 1)
        r.instance_variable_set(:@b, 2)
        r.remove_instance_variable(:@a)
        r.instance_variable_set(:@a, 3)
        r.reopen(f)
        seen = [r.instance_variables, r.instance_variable_get(:@a), r.respond_to?(:own)]
        [r, w, f].each(&:close)
        seen
        "#,
        PRELUDE,
    );
}

/// The method that calls `reopen` on itself is compiled, and so is its
/// caller's block: both have the old slots in their code.
#[test]
fn compiled_methods_that_reopen_self() {
    run_test_with_prelude(
        r#"
        n = 10
        r, w = IO.pipe
        f = File.open("/dev/null")
        seen = (0...n).map do |i|
          io = r.dup
          io.fill(i)
          a = io.swap(f)
          io2 = r.dup
          io2.fill(i)
          b = io2.swap_in_a_block(f)
          io.close; io2.close
          a == [i + 1, i + 11, i + 2, 5] && b == [i, i + 1, i + 2 + 10]
        end
        [r, w, f].each(&:close)
        seen.uniq
        "#,
        &format!(
            "{PRELUDE}{}",
            r#"
class IO
  def fill(k)
    @p = k; @q = k + 1; @s = k + 2
  end
  def swap(f)
    @p += 1
    reopen(f)
    @q += 10
    @fresh = 5
    [@p, @q, @s, @fresh]
  end
  def swap_in_a_block(f)
    10.times do |i|
      reopen(f) if i == 5
      @s += 1
    end
    [@p, @q, @s]
  end
end
"#
        ),
    );
}
