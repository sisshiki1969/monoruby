extern crate monoruby;
use monoruby::tests::*;

// A String that shares its buffer is walked in its own encoding (#2577).
//
// `scan`, `gsub` / `sub` with a block or a Hash, `each_char`, `chars`
// with a block and `each_line` work on a frozen snapshot of the
// receiver. For a receiver that shares its buffer the snapshot used to
// be the buffer's root, or a view cut from the root, and so carried the
// encoding of the String the buffer was first taken from: a `byteslice`
// of a binary String re-tagged with `force_encoding("UTF-8")` was
// matched as BINARY (no match for a String pattern, a
// CompatibilityError for a UTF-8 Regexp) and cut into bytes.

/// The issue's script: the haystack is a slice of a longer binary
/// String, as BurntSushi/rebar's runner cuts it out of its input.
#[test]
fn scan_of_a_retagged_view() {
    run_test(
        r##"
        raw = ("xx:" + "мир дом кот " * 30).b
        v = raw.byteslice(3, raw.bytesize - 3).force_encoding("UTF-8")
        [
          v.encoding.to_s,
          v.scan(Regexp.new('(?u)\w+')).size,
          v.scan(/\p{L}+/).size,
          v.scan(/\p{L}+/).first,
          v.scan(/\p{L}+/).last.encoding.to_s,
          v.scan("мир").size,
          v.scan(/(д)(о)/).first,
        ]
        "##,
    );
}

const VIEWS: &str = r##"
    # A slice of a binary String, read as UTF-8.
    def view
      raw = ("xx:" + "мир дом кот " * 30).b
      raw.byteslice(3, raw.bytesize - 3).force_encoding("UTF-8")
    end
    # A slice that covers all of the buffer it shares.
    def full
      raw = ("мир дом кот " * 30).b
      raw.byteslice(0, raw.bytesize).force_encoding("UTF-8")
    end
    # The String the buffer was taken from, re-tagged afterwards.
    def owner
      raw = ("мир дом кот " * 30).b
      raw.byteslice(3, 100)
      raw.force_encoding("UTF-8")
    end
    # A copy of a view.
    def copy
      String.new(view.dup)
    end
    def kinds = [:view, :full, :owner, :copy]
"##;

#[test]
fn scan_with_a_block_of_a_retagged_view() {
    run_test_with_prelude(
        r##"
        kinds.map do |m|
          out = []
          a = []
          send(m).scan(/\p{L}+/) { |w| a << w << $~[0].encoding.to_s << $~.pre_match.size }
          out << a.size << a[0, 6]
          a = []
          send(m).scan("мир") { |w| a << w << $~[0].encoding.to_s << $~.pre_match.size }
          out << a.size << a[0, 6]
          a = []
          send(m).scan(/(д)(о)/) { |x, y| a << [x, y, $~.post_match.encoding.to_s] }
          out << a.size << a[0]
          out << send(m).scan(/\p{L}+/).size << send(m).scan("мир").size
          out
        end
        "##,
        VIEWS,
    );
}

#[test]
fn gsub_and_sub_of_a_retagged_view() {
    run_test_with_prelude(
        r##"
        kinds.map do |m|
          out = []
          out << send(m).gsub(/\p{L}+/) { |w| w.upcase }[0, 20]
          out << send(m).gsub(/\p{L}+/) { $&.encoding.to_s + $~.pre_match.size.to_s }[0, 30]
          out << send(m).gsub("мир") { $&.encoding.to_s + $~.pre_match.size.to_s }[0, 30]
          h = Hash.new { |_, k| k.encoding.to_s + k.size.to_s }
          out << send(m).gsub(/\p{L}+/, h)[0, 30]
          out << send(m).gsub("мир", h)[0, 30]
          out << send(m).sub(/\p{L}+/) { $&.encoding.to_s }[0, 10]
          out << send(m).gsub(/\p{L}+/, "x")[0, 10]
          s = send(m)
          s.gsub!(/\p{L}+/) { |w| w.capitalize }
          out << s[0, 12] << s.encoding.to_s << s.valid_encoding?
          out
        end
        "##,
        VIEWS,
    );
}

#[test]
fn characters_and_lines_of_a_retagged_view() {
    run_test_with_prelude(
        r##"
        kinds.map do |m|
          out = []
          a = []
          send(m).each_char { |c| a << c }
          out << a.size << a[0] << a[0].encoding.to_s << a[-1]
          a = []
          send(m).chars { |c| a << c }
          out << a.size << a[0] << a[0].encoding.to_s
          out << send(m).chars.size
          a = []
          send(m).each_line(" ") { |l| a << l }
          out << a.size << a[1] << a[1].encoding.to_s
          a = []
          (send(m) << "\nмир\n").each_line { |l| a << l }
          out << a.size << a[1] << a[1].encoding.to_s
          a = []
          send(m).each_line("о", chomp: true) { |l| a << l }
          out << a.size << a[1] << a[1].encoding.to_s
          out
        end
        "##,
        VIEWS,
    );
}

/// The window is the receiver's, whatever its length and encoding: a
/// view shorter than the root, one of another multi-byte encoding, and
/// the other direction — a binary view of a UTF-8 String, which a UTF-8
/// Regexp must refuse.
#[test]
fn snapshot_keeps_the_window_and_the_encoding() {
    run_test_once(
        r##"
        res = []
        s = ("あいうえお" * 20).b
        t = s.byteslice(3, 60).force_encoding("UTF-8")
        res << t.scan(/./).size << t.scan(/./).first << t.scan(/./).first.encoding.to_s
        a = []
        t.each_char { |c| a << c }
        res << a.size << a[0]

        u = ("\x82\xA0\x82\xA2" * 20).b.byteslice(2, 60).force_encoding("Shift_JIS")
        res << u.scan("\x82\xA0".dup.force_encoding("Shift_JIS")).size
        a = []
        u.each_char { |c| a << c }
        res << a.size << a[0].encoding.to_s << a[0].bytes

        w = "мир дом кот " * 30
        [w.byteslice(2, w.bytesize - 2), w.byteslice(0, w.bytesize)].each do |b|
          b.force_encoding("BINARY")
          res << b.scan(/[\x80-\xff]/n).size
          res << (b.scan(/\p{L}+/u) rescue $!.class)
          a = []
          b.each_char { |c| a << c }
          res << a.size << a[0].encoding.to_s
          res << b.gsub(/[\x80-\xff]+/n) { |x| x.bytesize.to_s }[0, 12]
        end

        # A short String in a heap buffer: the first walk moves the
        # buffer to a root, the second one reads it under a new encoding.
        k = String.new(capacity: 100, encoding: "BINARY")
        k << "мир дом".b
        res << k.scan(/[\x80-\xff]/n).size
        k.force_encoding("UTF-8")
        res << k.scan(/\p{L}+/) << k.scan("мир").size
        a = []
        k.each_char { |c| a << c }
        res << a << a[0].encoding.to_s
        res << k.gsub(/\p{L}+/) { $&.encoding.to_s + $~.post_match.size.to_s }

        # The receiver changes under the walk: the snapshot is what it was.
        v = ("xx:" + "мир дом кот " * 30).b
        v = v.byteslice(3, v.bytesize - 3).force_encoding("UTF-8")
        a = []
        v.each_char { |c| a << c; v.clear if a.size == 3 }
        res << a.size << a[0, 4] << v
        res
        "##,
    );
}
