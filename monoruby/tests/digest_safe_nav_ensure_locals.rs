extern crate monoruby;
use monoruby::tests::*;

// #2320: the top-level `Digest()` that Bundler's `SharedHelpers#digest`
// calls, and `Digest.const_missing`'s CRuby error for an unknown name.
#[test]
fn digest_function() {
    run_test_once(
        r#"
        require "digest"
        e = begin; Digest(:Nope); rescue LoadError => x; x; end
        [Digest(:SHA256).name, Digest("MD5").hexdigest("a"), Digest(:SHA1) == Digest::SHA1,
         e.class, e.message, (begin; Digest::Nope2; rescue LoadError => y; y.message; end)]
        "#,
    );
}

// #2321: a safe-navigation call of an operator method (`x&.< y`, Puma's
// `@http_content_length_limit&.< content_length`) is skipped on nil.
#[test]
fn safe_nav_operator_methods() {
    run_test(
        r#"
        a = nil
        b = 5
        c = (a&.< 1)
        [c, a&.<(1), a&.+(2), a&.-@, a&.==(3), a&.[](0), a&.!, a&.<=>(1), a&.<<(1),
         b&.<(7), b&.+(2), b&.-@, b&.==(5), b&.!]
        "#,
    );
}

// #2322: a block in an ensure clause that reads a local assigned only
// after an early exit (Puma's `Request#handle_request`). The ensure body
// is compiled at the exit, before the assignment has given the local a
// slot.
#[test]
fn ensure_block_reads_later_local() {
    run_test_with_prelude(
        r#"
        $out = []
        [m([proc { |s| $out << s }], true), m([proc { |s| $out << s }], false),
         m1, m2(0), m3, $pr.call, $out]
        "#,
        r#"
        def m(list, early)
          return :early if early
          status = 200
          :normal
        ensure
          list.each { |o| o.call(status) }
        end

        def m1
          i = 0
          while i < 3
            return :early if i == 2
            status = i
            i += 1
          end
        ensure
          [1].each { $out << [:m1, status, binding.local_variables] }
        end

        def m2(a)
          [1, 2].each do |x|
            begin
              next if x == 1
              y = x * 10
            ensure
              [0].each { $out << [:m2, x, y] }
            end
          end
          r = 5
        ensure
          $out << binding.local_variables
        end

        def m3
          loop do
            begin
              break
              z = 1
            ensure
              -> { $out << [:m3, z] }.call
            end
          end
        end

        $pr = proc do
          begin
            next 1
            w = 2
          ensure
            [9].map { $out << [:pr, w] }
          end
        end
        "#,
    );
}
