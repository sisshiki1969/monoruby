extern crate monoruby;
use monoruby::tests::*;

// `String#index` / `#rindex` / `#byteindex` / `#byterindex` convert the
// offset first and answer nil for one out of range (clearing `$~` for a
// Regexp) before the pattern is converted with `to_str` or its encoding
// is checked against the receiver's, as CRuby's `rb_str_index_m` and
// friends do (#2527). An offset in range still reaches both.

#[test]
fn index_rindex_out_of_range_offset_comes_first() {
    run_test(
        r##"
        def t; yield; rescue => e; e.class; end
        s = "\xe9abc".force_encoding("US-ASCII")
        u = "é"
        bin = "\xff".b
        log = []
        o = Object.new
        o.define_singleton_method(:to_str) { log << :to_str; "b" }
        i = Object.new
        i.define_singleton_method(:to_int) { log << :to_int; 10 }
        r = [
          t { s.index(bin, 5) }, t { s.index(bin, -5) }, t { s.rindex(bin, -5) },
          t { s.index(bin, 4) }, t { s.rindex(bin, 9) },
          t { u.index(bin, 5) }, t { u.rindex(bin, -5) }, t { u.index(bin, 1) },
          t { u.byteindex(bin, 5) }, t { u.byterindex(bin, -5) }, t { u.byteindex(bin, 0) },
          t { "abc".index(1, 10) }, t { "abc".index(1, -10) }, t { "abc".rindex(1, -10) },
          t { "abc".index(nil, 4) }, t { "abc".index(1, 1) }, t { "abc".rindex(1, 1) },
          t { "abc".index(o, 10) }, t { "abc".rindex(o, -10) }, t { "abc".index(o, i) },
          log.dup,
          t { "abc".index(o, 1) }, t { "abc".rindex(o, 10) }, log,
          t { u.index(Regexp.new(bin), 5) }, t { u.rindex(Regexp.new(bin), -5) },
          t { u.index(Regexp.new(bin), 0) },
        ]
        "x" =~ /x/; r << t { "abc".index(/b/, 10) } << $~
        "x" =~ /x/; r << t { "abc".rindex(/b/, -10) } << $~
        "x" =~ /x/; r << t { "abc".index("b", 10) } << $~.to_a
        r
        "##,
    );
}
