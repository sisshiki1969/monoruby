extern crate monoruby;
use monoruby::tests::*;

// `\X` follows Unicode 15.1's GB9c (Indic conjunct break) as CRuby 4.0.9
// does: a consonant, a linker (virama) and another consonant, with
// InCB=Extend marks anywhere around the linker, are one extended
// grapheme cluster (issue #2413).

#[test]
fn extended_grapheme_cluster_joins_indic_conjuncts() {
    run_test_once(
        r##"
        [
          [0x915, 0x94d, 0x937],                  # क्ष
          [0x915, 0x94d, 0x915, 0x94d, 0x915],    # a chain
          [0x915, 0x94d, 0x937, 0x93f],           # + a vowel sign
          [0x915, 0x93c, 0x94d, 0x200d, 0x937],   # nukta and ZWJ (InCB=Extend)
          [0x915, 0x937],                         # no linker
          [0x915, 0x94d, 0x61],                   # nothing after the linker
          [0x995, 0x9cd, 0x9b7],                  # Bengali
          [0xb95, 0xbcd, 0xbb7],                  # Tamil: its virama is no linker
          [0x915, 0x94d, 0x995],                  # scripts are not checked
        ].map do |cps|
          s = cps.pack("U*")
          [s.scan(/\X/).map { _1.unpack("U*") }, s.grapheme_clusters.size,
           %w[UTF-16LE UTF-16BE UTF-32LE].map { |e| s.encode(e).scan(Regexp.new("\\X".encode(e))).size }]
        end
        "##,
    );
}
