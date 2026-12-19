extern crate monoruby;
use monoruby::tests::*;

// A pattern that is one ASCII byte class, or one such class with `+`
// (`/,/`, `/\s+/`, `/[^a-z]/i`, `/\n/`), is matched without the engine
// (naraku_regex's `ByteRun`): a table lookup while the bytes read are
// ASCII, the engine from the start again once one is not, and `memchr`
// for a single byte in an encoding that never puts ASCII inside a
// character. Every shape is compared against CRuby.

#[test]
fn byte_run_search_shapes() {
    run_test_once(
        r##"
        pats = [/\n/, /,/, /\s+/, /\s/, /\d+/, /\w+/, /[a-c]/, /[^a-z]+/, /[^a-z]/i, /[^a-z]+/i,
                /[^a]|b/i, /k/i, /K/, /\W/i, /\W+/, /[^\d]+/, / +/, /a|b/, /\x41/]
        subs = ["abc,def ghi\n\tK x", "  a  b\n\nc", "é,é k\u212A\n日本 語", "x\u3000y  z", "", "Ab12 3c"]
        pats.flat_map do |re|
          subs.map do |s|
            [s.scan(re), s.gsub(re, "|"), s.split(re), s.index(re), s.index(re, 2), s.rindex(re),
             s.match?(re), s =~ re, s.start_with?(re), s.partition(re), s.sub(re, "<\\0>"),
             re.match(s, 1)&.offset(0), $~ && $~.pre_match]
          end
        end
        "##,
    );
}

#[test]
fn byte_run_other_encodings() {
    run_test_once(
        r##"
        r = []
        %w[EUC-JP Shift_JIS Windows-31J BINARY US-ASCII ISO-8859-1].each do |e|
          ["a,b\nc  d", "日本,語\n x", "\x82\x5c,\n"].each do |s0|
            s = (s0.encode(e) rescue s0.dup.force_encoding(e))
            next unless s.valid_encoding?
            [/\n/, /,/, / +/, /\\/, /[^a-z]/i].each do |re|
              re = Regexp.new(re.source.encode(e), re.options) rescue next
              r << [e, s.scan(re).map(&:bytes), s.split(re).map(&:bytes), s.index(re)]
            end
          end
        end
        r
        "##,
    );
}

#[test]
fn gsub_hash_negated_class_ignorecase() {
    // The case folding of `/[^a-z]/i` applies before the negation: the
    // class excludes `A`-`Z` too.
    run_test_once(
        r##"
        h = { "," => ";", "K" => "k", "a" => "A" }
        ["aK,b".gsub(/[^a-z]/i, h), "aK,b".gsub(/[^a]/i, h), "x,Y,z".gsub(/[^x-z]/i, h),
         "aK,b".gsub(/[^a-z]/i) { "|" }]
        "##,
    );
}
