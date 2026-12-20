extern crate monoruby;
use monoruby::tests::*;

// Keep the literal at each call site and warm past even the regexp JIT's
// deferred compile threshold. Compare the answers after warmup with CRuby.
#[test]
fn literal_match_p_search_and_captures() {
    run_test_once(
        r#"
        def probe(s)
          [/\A([a-z]+)-(\d+)\z/.match?(s), /foo(\d+)/.match?(s), /\z/.match?(s)]
        end
        3100.times { probe("abc-1") }
        GC.start
        ["", "abc-1", "foo", "xfoo2", "x" * 28 + "foo2", "x" * 29 + "foo2",
         "x" * 4096 + "foo2", "x" * 4096, "€foo2", "abc-1"].map { |s| probe(s) }
        "#,
    );
}

#[test]
fn literal_match_p_bail_and_resume() {
    run_test_once(
        r#"
        /(saved)/ =~ "saved"
        saved_match_data = $~
        def check(s)
          /\A(?:(?:a|aa)+c|a+)\z/.match?(s)
        end
        3100.times { check("ac") }
        # The first alternative can exhaust the step budget. The second
        # must still be tried from the original start.
        r = [check("a" * 30), check("a" * 30 + "x"), check("ac")]
        hits = 0
        3100.times { |i| hits += 1 if /(foo)(\d+)/.match?(i.even? ? "foo1" : "no") }
        r << hits << saved_match_data.equal?($~) << $1
        "#,
    );
}

#[test]
fn literal_match_p_rechecks_subject() {
    run_test_once(
        r#"
        def check(s)
          /\A.+!\z/.match?(s)
        rescue ArgumentError, TypeError => e
          e.class.name
        end
        s = ("x" * 128 + "!").dup
        3100.times { check(s) }
        copy = s.dup
        r = [check(s)]
        s.setbyte(-1, 63)
        r << check(s) << check(copy)
        s.setbyte(-1, 33)
        s.setbyte(0, 255)
        r << check(s) << check(s.force_encoding("ASCII-8BIT"))
        obj = Object.new
        def obj.to_str = "yes!"
        r << check("€!") << check(nil) << check(1) << check(obj) << check(copy)
        "#,
    );
}

#[test]
fn literal_match_p_method_redefinition() {
    run_test_once(
        r#"
        def check(s) = /abc\d/.match?(s)
        3100.times { check("abc123") }
        r = [check("abc1")]
        class Regexp
          alias saved_match? match?
          def match?(s) = :changed
        end
        r << check("abc1")
        class Regexp
          alias match? saved_match?
          remove_method :saved_match?
        end
        r << check("abc1")
        "#,
    );
}

#[test]
fn match_p_constant_replacement_and_gc() {
    run_test_once(
        r#"
        class Pattern
          RE = /\Aab\z/
          def check(s) = RE.match?(s)
        end
        ptn = Pattern.new
        3100.times { ptn.check("ab") }
        r = [ptn.check("ab"), ptn.check("cd")]
        Pattern.send(:remove_const, :RE)
        Pattern.const_set(:RE, /\Acd\z/)
        GC.start
        r << ptn.check("ab") << ptn.check("cd")
        3100.times { ptn.check("cd") }
        r << ptn.check("ab") << ptn.check("cd")
        "#,
    );
}

#[test]
fn literal_match_p_guards_after_warmup() {
    run_test_once(
        r#"
        def check(s)
          /\A([a-z]+)-(\d+)\z/.match?(s)
        rescue Encoding::CompatibilityError => e
          e.class.name
        end
        3100.times { check("abc-1") }
        r = [check("".force_encoding("UTF-16LE")), check("abc-1".b),
             check("a-1".encode("US-ASCII"))]
        old = Regexp.timeout
        begin
          Regexp.timeout = 0.25
          r << check("abc-1") << check("abc-")
        ensure
          Regexp.timeout = old
        end
        r << check("a-3")
        # Coercion requires Ruby re-entry, including after recompilation.
        obj = Object.new
        def obj.to_str
          @calls = (@calls || 0) + 1
          "abc-3"
        end
        100.times { check(obj) }
        r << obj.instance_variable_get(:@calls) << check("abc-4")
        r << /\A([a-z]+)-(\d+)\z/.match("xyz-9").captures
        "#,
    );
}

#[test]
fn literal_match_p_long_search_hands_tries_to_naraku() {
    run_test_once(
        r#"
        # Past 32 bytes the inlined predicate drives the long search. The
        # try at 0 runs out of steps, so the later ones go to naraku one
        # by one, and the one at 1 matches.
        def check(s) = /a(?:b|bb)+c|b/.match?(s)
        3100.times { check("x" * 40 + "b") }
        ["a" + "b" * 40 + "xad", "a" + "b" * 40 + "x" + "y" * 100, "x" * 100].map { check(_1) }
        "#,
    );
}
