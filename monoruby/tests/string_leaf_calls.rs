extern crate monoruby;
use monoruby::tests::*;

// String methods the JIT calls without a frame (#2616): `ord`, `hash`,
// `ascii_only?`, `valid_encoding?`, `encoding`, and `casecmp` /
// `start_with?` / `end_with?` with one argument. Each script warms its
// call sites up past the JIT threshold and is compared with CRuby.

// The methods compiled as leaf calls answer as the builtins do, for
// ASCII, multibyte, binary, broken, UTF-16, EUC-JP, Shift_JIS, US-ASCII
// and ISO-8859-1 receivers.
#[test]
fn answers_match_cruby() {
    run_test(
        r####"
        out = []
        subj = ["abc", "Abc", "あいう", "a\u00e9", "abc".b, "\xff\xfe", "\xE3\x81", "abc".encode("UTF-16LE"),
                "あ".encode("EUC-JP"), "あ".encode("Shift_JIS"), "x".force_encoding("US-ASCII"), "é".encode("ISO-8859-1")]
        40.times do
          out = subj.map do |s|
            [(s.ord rescue $!.message), s.ascii_only?, s.valid_encoding?, s.encoding.to_s, s.hash == s.dup.hash, s.hash == (s * 2).hash, s.hash == s.b.hash]
          end
        end
        out
        "####,
    );
}

// `start_with?` / `end_with?` / `casecmp` with one String: a prefix
// that ends inside a character is no prefix, and the encodings of the
// two sides are negotiated as `rb_enc_check` does.
#[test]
fn prefix_suffix_and_casecmp() {
    run_test(
        r####"
        out = []
        pairs = [["abc", "ab"], ["abc", "abc"], ["abc", "abcd"], ["abc", ""], ["", ""], ["abc", "bc"], ["abc", "c"],
                 ["あいう", "あ"], ["あいう", "う"], ["あいう", "\xE3"], ["あいう", "\x86"], ["あいう", "\xE3\x81"],
                 ["あいう".b, "\xE3".b], ["\xff\xfe", "\xff"], ["\xff\xfe", "\xfe"], ["aé", "a"], ["aé", "é"],
                 ["あ".encode("EUC-JP"), "\xA4".force_encoding("EUC-JP")], ["あ".encode("EUC-JP"), "\xA2".force_encoding("EUC-JP")],
                 ["あ".encode("Shift_JIS"), "\x82".force_encoding("Shift_JIS")], ["ab".encode("UTF-16LE"), "a".encode("UTF-16LE")],
                 ["ab".encode("UTF-16LE"), "a\x00b".force_encoding("UTF-16LE")], ["abc", "ab".b], ["abc".b, "ab"],
                 ["abc", "a".force_encoding("US-ASCII")], ["あ", "a".encode("EUC-JP")]]
        40.times do
          out = pairs.map { |s, a| [s.start_with?(a), s.end_with?(a), s.casecmp(a), s.casecmp((a.swapcase rescue a))] }
        end
        out
        "####,
    );
}

// What a leaf declines is answered by the builtin in a frame of its
// own: an error keeps the method's frame in its backtrace, `to_str` is
// called, a Regexp prefix sets `$~`.
#[test]
fn declined_calls_take_the_builtin() {
    run_test(
        r####"
        out = []
        chk = ->(&b) { begin; b.call; rescue => e; "#{e.class}: #{e.message}"; end }
        conv = Object.new
        def conv.to_str = "ab"
        bad = Object.new
        def bad.to_str = 1
        60.times do
          out = []
          # ord of an empty or a broken receiver raises, with the method's frame.
          out << chk.call { "".ord }
          out << chk.call { "\xff".ord }
          out << chk.call { "\xE3\x81".ord }
          out << (begin; "".ord; rescue => e; e.backtrace_locations[0].label; end)
          # A prefix that is not a String: to_str, a Regexp and its `$~`, an error.
          out << "abc".start_with?(conv) << "abc".end_with?(conv)
          out << chk.call { "abc".start_with?(nil) }
          out << chk.call { "abc".end_with?(1) }
          out << chk.call { "abc".start_with?(bad) }
          out << chk.call { "abc".end_with?(/c/) }
          out << "abc".start_with?(/a(b)/) << $~[1]
          out << "abc".start_with?(/b/) << $~.inspect
          # Encodings that cannot be compared.
          out << chk.call { "あ".start_with?("あ".encode("EUC-JP")) }
          out << chk.call { "あ".end_with?("あ".encode("Shift_JIS")) }
          out << chk.call { "あ".encode("UTF-16LE").start_with?("a") }
          # casecmp answers nil rather than raise.
          out << "あ".casecmp("あ".encode("EUC-JP")) << "abc".casecmp(nil) << "abc".casecmp(1)
          out << "abc".casecmp(conv) << "ab".casecmp(conv)
          out << chk.call { "abc".casecmp(bad) }
        end
        out
        "####,
    );
}

// A site whose every call is declined is recompiled as the ordinary
// call, and still answers a String argument afterwards.
#[test]
fn a_site_that_always_declines() {
    run_test(
        r####"
        # Sites that decline on every call go back to the ordinary call.
        def ord_of(s) = s.ord
        def starts(s, pat) = s.start_with?(pat)
        def ends(s, o) = s.end_with?(o)
        def cmp(s, o) = s.casecmp(o)
        conv = Object.new
        def conv.to_str = "c"
        n = 0
        400.times do
          n += 1 if (ord_of("") rescue true)
          n += 1 if starts("abc", /ab/)
          n += 1 if ends("abc", conv)
          n += 1 if cmp("c", conv) == 0
        end
        # ... and still answer a String the next time.
        [n, (ord_of("a") rescue nil), starts("abc", "ab"), ends("abc", "bc"), cmp("C", "c"), $~.inspect]
        "####,
    );
}

// Subclasses share the leaf, a subclass's own method wins, a Symbol
// takes `Symbol`'s method, and a receiver that changes between calls is
// read again each time.
#[test]
fn receivers_and_overrides() {
    run_test(
        r####"
        class LeafStr < String; end
        class LeafOrd < String
          def ord = -1
          def ascii_only? = :mine
          def start_with?(*) = :mine
          def hash = 7
        end
        def probe(x) = [x.ord, x.ascii_only?, x.start_with?("a"), x.end_with?("c"), x.hash.class, x.encoding.to_s, x.valid_encoding?]
        def sym_probe(x) = [x.start_with?("a"), x.end_with?("c"), x.casecmp("ABC"), x.encoding.to_s]
        out = []
        40.times do
          out = [probe("abc"), probe(LeafStr.new("abc")), probe(LeafOrd.new("abc")), probe("abc".freeze),
                 sym_probe("abc"), sym_probe(:abc), sym_probe(LeafStr.new("abc"))]
        end
        # A receiver whose bytes change between calls.
        s = +"a"
        100.times { |i| s << "é" if i == 50; out << [s.ord, s.ascii_only?, s.hash == "a".hash] if i % 49 == 0 }
        s.force_encoding("BINARY")
        out << [s.encoding.to_s, s.ascii_only?, s.valid_encoding?, s.start_with?("a"), s.end_with?("\xA9".b)]
        s.force_encoding("UTF-16LE")
        out << [s.encoding.to_s, s.ascii_only?, s.valid_encoding?]
        out
        "####,
    );
}

// Redefining a method after its call sites were compiled reaches the
// new method, and restoring it reaches the builtin again.
#[test]
fn redefinition_is_seen() {
    run_test(
        r####"
        def r_ord(s) = s.ord
        def r_ascii(s) = s.ascii_only?
        def r_start(s) = s.start_with?("a")
        def r_hash(s) = s.hash
        out = []
        200.times { out = [r_ord("a"), r_ascii("a"), r_start("abc"), r_hash("a") == "a".hash] }
        class String
          alias __leaf_ord ord
          alias __leaf_ascii_only ascii_only?
          alias __leaf_start_with start_with?
          alias __leaf_hash hash
          def ord = -1
          def ascii_only? = :redefined
          def start_with?(*) = :redefined
          def hash = 42
        end
        out += [r_ord("a"), r_ascii("a"), r_start("abc"), r_hash("a")]
        class String
          alias ord __leaf_ord
          alias ascii_only? __leaf_ascii_only
          alias start_with? __leaf_start_with
          alias hash __leaf_hash
        end
        200.times { out[8, 4] = [r_ord("a"), r_ascii("a"), r_start("abc"), r_hash("a") == "a".hash] }
        out
        "####,
    );
}

// Float values held in registers survive the calls (run under
// `stress-spill-pool` in CI, where only two registers are free).
#[test]
fn float_registers_survive() {
    run_test(
        r####"
        # Float registers live across the calls. (No Float is copied in a
        # branch arm here: that shape is #2703.)
        def mix(s, x, y)
          a = x * 1.5
          b = y + 0.25
          c = x - y
          o = s.ord
          d = a + o
          p1 = s.start_with?("a")
          e = b * c
          p2 = s.ascii_only?
          h = s.hash
          f = d - e
          p3 = s.end_with?("c")
          g = s.casecmp("ABC")
          enc = s.encoding
          v = s.valid_encoding?
          [a, b, c, d, e, f, o, p1, p2, p3, g, h == s.dup.hash, enc.to_s, v, a + b + c + d + e + f]
        end
        out = []
        300.times { |i| out = [mix("abc", i.to_f, 2.0), mix("あbc", 1.0, i.to_f)] }
        out
        "####,
    );
}

// The answers feed conditions, arithmetic and Hash keys in one loop.
#[test]
fn answers_as_operands() {
    run_test(
        r####"
        # The answers used as conditions, hash keys and arithmetic operands.
        def tally(words)
          n = 0
          h = {}
          words.each do |w|
            n += w.ord if w.valid_encoding?
            n += 1 if w.ascii_only?
            n += 10 unless w.valid_encoding?
            n += 100 if w.start_with?("a")
            n += 1000 if w.end_with?("z")
            (h[w.encoding] ||= []) << w.hash % 2
            n -= w.casecmp("m")
          end
          [n, h.keys.map(&:to_s), h.values.map(&:size)]
        end
        words = %w[apple fizz az m é] + ["\xff", "x".b, "az".force_encoding("US-ASCII")]
        out = nil
        100.times { out = tally(words) }
        out
        "####,
    );
}
