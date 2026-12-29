//! The Numeric methods Complex does not have (#2024).
//!
//! CRuby undefines them on Complex (`rb_undef_method(rb_cComplex, …)`):
//! `%`, `div`, `divmod`, `floor`, `ceil`, `modulo`, `remainder`,
//! `round`, `step`, `truncate`, `i`, `positive?`, `negative?`, and the
//! comparisons Comparable gives Numeric. `Complex.new` / `.allocate` are
//! undefined too.

use monoruby::tests::*;

const HELPER: &str = r####"
def t; yield.inspect; rescue Exception => e; "#{e.class}: #{e.message}"; end
c = Complex(1, 2)
L = [:%, :div, :divmod, :floor, :ceil, :modulo, :remainder, :round, :step, :truncate, :i, :positive?, :negative?, :<, :<=, :>, :>=, :between?, :clamp]
"####;

fn probe(exprs: &[&str]) {
    let list = exprs
        .iter()
        .map(|s| format!("t {{ {s} }}"))
        .collect::<Vec<_>>()
        .join(",\n");
    run_test_once(&format!("{HELPER}\n[{list}]"));
}

/// None of them responds, and each call is a NoMethodError.
#[test]
fn undefined_on_complex() {
    probe(&[
        r####"L.select { |m| c.respond_to?(m) }"####,
        r####"c % 2"####,
        r####"c.remainder(2)"####,
        r####"c.divmod(2)"####,
        r####"L.map { |m| t { c.send(m, 1) } }"####,
    ]);
}

/// What `instance_methods`, `method_defined?` and
/// `undefined_instance_methods` say.
#[test]
fn method_tables() {
    probe(&[
        r####"Complex.instance_methods(false).sort"####,
        r####"Complex.instance_methods.sort - Object.instance_methods"####,
        r####"L.map { |m| Complex.method_defined?(m) } .uniq"####,
        r####"L.map { |m| (Complex.instance_method(m) rescue $!.message) }.uniq.size"####,
        r####"Complex.instance_method(:%)"####,
        r####"[Complex.ancestors, Complex.private_instance_methods(false).sort]"####,
        r####"[Complex.undefined_instance_methods.sort]"####,
        r####"[Complex.singleton_methods.sort, (Complex.new rescue $!.message), (Complex.allocate rescue $!.message)]"####,
    ]);
}

// #3254: a Float conversion can overflow even when a component is finite.
#[test]
fn finiteness_of_exact_and_float_components() {
    run_test_once(
        r#"
        n = 10**400
        r = Rational(n, 3)
        inf = Float::INFINITY
        nan = Float::NAN
        [Complex(n, 0), Complex(0, -n), Complex(r, -r),
         Complex(inf, n), Complex(r, -inf), Complex(nan, n),
         Complex(0, nan), Complex(nan, inf)].map { |z| [z.finite?, z.infinite?] }
        "#,
    );
}

#[test]
fn finiteness_short_circuits_user_numeric_predicates() {
    run_test_once(
        r#"
        class FiniteProbe < Numeric
          def finite? = ($calls << :finite; :yes)
          def infinite? = ($calls << :infinite; -1)
        end
        p = FiniteProbe.new
        $calls = []
        values = [Complex(p, 0), Complex(0, p), Complex(Float::INFINITY, p),
                  Complex(Float::NAN, p)].map { |z| [z.finite?, z.infinite?] }
        [values, $calls]
        "#,
    );
}

#[test]
fn fractions_ignore_integer_lcm_override() {
    run_test_once(
        r#"
        z = Complex(Rational(1, 3), Rational(1, 4))
        class Integer
          def lcm(*) = raise("unexpected lcm")
        end
        [z.denominator, z.numerator]
        "#,
    );
}

#[test]
fn fraction_methods_keep_their_native_signatures() {
    run_test_once(
        r#"
        c = Complex(Rational(1, 3), Rational(-1, 2))
        [:numerator, :denominator].map do |name|
          u = Complex.instance_method(name)
          m = c.method(name)
          f = m.to_proc
          info = [u, m, f].map { |a| [a.arity, a.parameters, a.source_location.nil?] }
          [info, u.owner, m.original_name, u.bind(c) == m, f.call]
        end
        "#,
    );
}

#[test]
fn fraction_aliases_read_the_parts_after_redefinition() {
    run_test_once(
        r#"
        c = Complex(Rational(2**76 + 1, 3), Rational(-7, 4))
        class Complex
          alias saved_numerator numerator
          alias saved_denominator denominator
          def real = raise("called real")
          def imaginary = raise("called imaginary")
          def imag = raise("called imag")
          def denominator(x = nil) = x
        end
        m = c.method(:denominator)
        [c.saved_numerator, c.saved_denominator, c.method(:saved_denominator).original_name,
         m.parameters, !m.source_location.nil?, m.call(42)]
        "#,
    );
}

/// The rest of Complex is as it was, and a Complex as the other
/// operand.
#[test]
fn what_complex_keeps() {
    probe(&[
        r####"[c.respond_to?(:abs), c.respond_to?(:real?), c.zero?, c.nonzero?, c.integer?, c.finite?, c.infinite?, c.real?, (c.coerce(1)), c.quo(2), c.fdiv(2), c.abs2, c.arg, c.conj, -c, +c, c <=> 1, c == 1]"####,
        r####"[1 < c]"####,
        r####"[1.0.clamp(c, c)]"####,
        r####"[Complex(1,0) <=> 2, Complex(1, 0).to_i, Complex(1,0).to_r, Complex(1, 0).to_f]"####,
        r####"[c.eql?(c), c.hash == Complex(1,2).hash, c.dup.equal?(c), c.to_c.equal?(c), (c.i rescue $!.class)]"####,
        r####"1.step(c, 1).to_a"####,
        r####"[c.rect, c.polar.size, c.abs, c ** 2, c.numerator, c.denominator, (c.rationalize rescue $!.class)]"####,
    ]);
}
