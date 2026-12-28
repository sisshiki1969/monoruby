//! An allocated Time or Regexp has no instant and no pattern until
//! `initialize` or `initialize_copy` gives it one, and whatever reads one
//! raises before that (#2843).

extern crate monoruby;
use monoruby::tests::*;

/// `t { .. }` is the block's value, or the class and the message of what
/// it raised.
const PRELUDE: &str = r#"
def t; yield; rescue Exception => e; [e.class, e.message]; end
class T0 < Time; def initialize_copy(o); end; end
class T1 < Time
  attr_reader :before, :after
  def initialize_copy(o)
    @before = (to_i rescue $!.message)
    super
    @after = to_i
  end
end
class T2 < Time; def initialize_dup(o); end; end
class R0 < Regexp; def initialize_copy(o); end; end
class R1 < Regexp
  attr_reader :before, :after
  def initialize_copy(o)
    @before = (source rescue $!.message)
    super
    @after = source
  end
end
class R2 < Regexp; def initialize_clone(o); end; end
"#;

#[test]
fn every_method_of_an_uninitialized_time() {
    run_test_with_prelude(
        r##"
        args = {
          :+ => [1], :- => [1], :<=> => [Time.at(0)], :== => [Time.at(0)],
          :eql? => [Time.at(0)], :strftime => ["%Y"], :deconstruct_keys => [nil],
        }
        ms = Time.instance_methods(false) + Time.private_instance_methods(false)
        # Comparable's in CRuby.
        ms -= %i[initialize initialize_copy < <= > >= ==]
        ms.reject! { |m| m.start_with?("__") }
        ms.sort.map { |m| [m, t { Time.allocate.send(m, *args.fetch(m, [])) }] }
        "##,
        PRELUDE,
    );
}

#[test]
fn an_uninitialized_time_as_an_operand() {
    run_test_with_prelude(
        r##"
        a = Time.allocate
        z = Time.at(0)
        [
          t { a == a }, t { a == 1 }, t { a == z }, t { a.eql?(a) }, t { a <=> 1 },
          t { a < z }, t { a <= z }, t { z > a }, t { z >= a },
          t { z - a }, t { a - a }, t { z <=> a }, t { z == a }, t { z.eql?(a) },
          t { Time.at(a) }, t { Time.at(a, in: "+09:00") }, t { Marshal.dump(a) },
          t { "#{a}" }, t { { a => 1 } }, t { [a].inspect }, t { [z, a].sort },
          t { File.utime(a, a, "/nonexistent") },
          t { a.round("x") }, t { a.floor(2) }, t { a.ceil },
          t { Time.allocate.freeze.utc },
        ].map(&:inspect)
        "##,
        PRELUDE,
    );
}

#[test]
fn a_time_is_filled_once() {
    run_test_with_prelude(
        r##"
        x = Time.allocate
        x.send(:initialize, 2000, 1, 2, in: "+09:00")
        y = Time.allocate
        y.send(:initialize_copy, Time.at(5, Rational(1, 3), :nsec, in: "+09:00"))
        z = Time.at(5).freeze
        [
          x, y, y.subsec, y.utc_offset,
          t { x.send(:initialize, 2001) },
          t { x.send(:initialize, "abc") },
          t { x.send(:initialize_copy, Time.at(1)) },
          t { x.send(:initialize_copy, Time.allocate) },
          t { x.send(:initialize_copy, 1) },
          t { x.send(:initialize_copy, T0.at(1)) },
          t { x.send(:initialize_copy, x).equal?(x) },
          t { Time.at(5, in: "UTC").freeze.send(:initialize_copy, 1) },
          t { Time.at(5, in: "UTC").freeze.send(:initialize, 2000) },
          t { z.send(:initialize_copy, z).equal?(z) },
          Time.instance_method(:initialize_copy).owner,
          Time.private_method_defined?(:initialize_copy),
        ].map(&:inspect)
        "##,
        PRELUDE,
    );
}

#[test]
fn copies_of_a_time() {
    run_test_with_prelude(
        r##"
        x = T1.at(7, 5, :nsec, in: "+09:00")
        x.instance_variable_set(:@a, 1)
        d = x.dup
        c = x.freeze.clone
        [
          d, d.class, d.before, d.after, d.nsec, d.utc_offset, d.frozen?,
          d.instance_variable_get(:@a),
          c, c.before, c.after, c.frozen?,
          t { T0.at(0).dup.to_i }, t { T0.at(0).clone.to_i }, t { T0.allocate.dup.class },
          t { T2.at(1).dup.to_i }, t { T2.at(1).clone.to_i },
          t { Time.allocate.dup }, t { Time.allocate.clone },
          t { Time.at(3).utc.dup }, t { Time.at(3).utc.freeze.clone.frozen? },
        ].map(&:inspect)
        "##,
        PRELUDE,
    );
}

#[test]
fn every_method_of_an_uninitialized_regexp() {
    run_test_with_prelude(
        r##"
        args = {
          :== => [/a/], :eql? => [/a/], :=== => ["a"], :=~ => ["a"],
          :match => ["a"], :match? => ["a"],
        }
        ms = Regexp.instance_methods(false) + Regexp.private_instance_methods(false)
        ms -= %i[initialize initialize_copy inspect]
        ms.reject! { |m| m.start_with?("__") }
        $_ = "a"
        re = Regexp.allocate
        rows = ms.sort.map { |m| [m, t { re.send(m, *args.fetch(m, [])) }] }
        rows << re.inspect[/\A#<Regexp:0x/] << [re].inspect[/\A\[#<Regexp:0x/]
        rows << t { re == re } << t { re == 1 } << t { re === nil } << t { re === 1 }
        rows << t { re =~ nil } << t { re =~ 1 } << t { re.match(nil) } << t { re.match?(nil) }
        rows.map(&:inspect)
        "##,
        PRELUDE,
    );
}

#[test]
fn a_string_method_with_an_uninitialized_regexp() {
    run_test_with_prelude(
        r##"
        re = Regexp.allocate
        args = {
          sub: ["x"], gsub: ["x"], sub!: ["x"], gsub!: ["x"], "[]=": ["x"],
        }
        ms = %i[match match? =~ sub gsub sub! gsub! scan split index rindex byteindex
                byterindex [] slice slice! []= partition rpartition start_with?]
        rows = ms.map { |m| [m, t { (+"abc").send(m, re, *args.fetch(m, [])) }] }
        rows += ["", "あ", "\xff".b, "\x82\xa0".dup.force_encoding("Shift_JIS"),
                "a".encode("UTF-16LE"), "\xff"].map { |s| t { s.scan(re) } }
        rows << t { "abc".gsub(re, { "a" => "b" }) } << t { "abc".sub(re) { 1 } }
        rows << t { "a"[re, 1] } << t { "a"[re, "x"] } << t { (+"a").slice!(re, "x") }
        rows << t { :a =~ re } << t { :a[re] } << t { :a.match(re) }
        rows << t { ["a"].grep(re) } << t { ["a"].any?(re) }
        rows << t { case "a"; when re then 1; end } << t { case "a"; in ^re then 1; end }
        require "strscan"
        rows << t { StringScanner.new("a").scan(re) } << t { StringScanner.new("あ").check_until(re) }
        "##,
        PRELUDE,
    );
}

#[test]
fn an_uninitialized_regexp_as_an_operand() {
    run_test_with_prelude(
        r##"
        re = Regexp.allocate
        [
          t { /a/ == re }, t { Regexp.new(re) }, t { Regexp.new(re, timeout: 1.0) },
          t { R0.new(re) }, t { Regexp.union(re).equal?(re) }, t { Regexp.union(re, /a/) },
          t { Regexp.union("a", re) }, t { Regexp.linear_time?(re) },
          t { Regexp.try_convert(re).equal?(re) }, t { /#{re}/ }, t { "#{re}" },
          t { { re => 1 } }, t { { /a/ => 1 }[re] }, t { Marshal.dump(re) },
          t { re.dup }, t { re.clone },
        ].map(&:inspect)
        "##,
        PRELUDE,
    );
}

#[test]
fn a_regexp_is_filled_once() {
    run_test_with_prelude(
        r##"
        x = Regexp.allocate
        x.send(:initialize_copy, Regexp.new("(?<n>あ)", Regexp::EXTENDED, timeout: 3.0))
        y = Regexp.new("a")
        lit = /a/
        [
          x, x.encoding, x.options, x.names, x.timeout, x =~ "いあ", x.frozen?,
          t { y.send(:initialize_copy, /b/) },
          t { y.send(:initialize_copy, Regexp.allocate) },
          t { y.send(:initialize_copy, 1) },
          t { y.send(:initialize_copy, R0.new("a")) },
          t { y.send(:initialize_copy, y).equal?(y) },
          t { lit.send(:initialize_copy, /b/) },
          t { lit.send(:initialize_copy, lit).equal?(lit) },
          Regexp.instance_method(:initialize_copy).owner,
          Regexp.private_method_defined?(:initialize_copy),
        ].map(&:inspect)
        "##,
        PRELUDE,
    );
}

#[test]
fn copies_of_a_regexp() {
    run_test_with_prelude(
        r##"
        x = R1.new("a(?<n>b)", 1)
        x.instance_variable_set(:@a, 1)
        d = x.dup
        c = x.freeze.clone
        [
          d, d.class, d.before, d.after, d.names, d =~ "xAB", d.frozen?,
          d.instance_variable_get(:@a),
          c, c.before, c.after, c.frozen?,
          t { R0.new("a").dup.source }, t { R0.new("a").clone.source },
          t { R0.allocate.dup.class },
          t { R2.new("a").dup.source }, t { R2.new("a").clone.source },
          /a/i.dup, /a/.dup.frozen?, /a/.clone.frozen?,
          Regexp.new("a", timeout: 3.0).dup.timeout,
        ].map(&:inspect)
        "##,
        PRELUDE,
    );
}
