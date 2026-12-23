extern crate monoruby;
use monoruby::tests::*;

// A copy of a whole String (`dup`, `clone`, `String.new(s)`, `replace`,
// `+frozen`, an `encode` that converts nothing) used to copy the bytes,
// so its cost grew with the length: 75 µs for 1 MB, where CRuby shares
// the buffer copy-on-write in 30 ns (#2710). A long String now shares
// its buffer with the copy — a frozen one from 33 bytes, a mutable one
// from 1 KiB — and whichever is written to first gets its own.
//
// Nothing of that may show: the sizes below sit on both sides of the two
// thresholds, and every pair is written to from both ends.

const SIZES: &str = "[5, 32, 33, 100, 1023, 1024, 1025, 5000]";

/// `dup`, `clone`, `String.new` and `replace` of a mutable String: the
/// copy and the original are independent whichever is written to, and
/// in whatever order.
#[test]
fn copies_of_a_mutable_string_are_independent() {
    run_test(&format!(
        r##"
        res = []
        {SIZES}.each do |n|
          s = "a" * n
          d = s.dup; c = s.clone; nw = String.new(s); r = +"zz"; r.replace(s)
          # Each copy is written to in another way: an append, a byte
          # store, a whole-buffer rewrite, a splice.
          d << "D"; c.setbyte(0, 66); nw.upcase!; r[0] = "R"
          res << [s == "a" * n, d.size, d[-1], c[0], c.size, nw == "A" * n, r[0, 2], r.size]
          # ...and then the original.
          s << "S"
          res << [s.size, d.size, c[-1], nw[-1], r[-1]]
          # The original first, the copies after.
          s = "b" * n
          d = s.dup; c = s.clone; nw = String.new(s)
          s[0] = "X"; s << "Y"
          res << [d == "b" * n, c == "b" * n, nw == "b" * n, s[0], s[-1], s.size]
          d << "1"; c << "2"; nw << "3"
          res << [d[-1], c[-1], nw[-1], d.size, s.size]
          # A copy of a copy, and a copy taken while the original is
          # already shared.
          s = "c" * n
          d1 = s.dup; d2 = d1.dup; d3 = s.dup
          d2 << "2"; s.clear; d1.reverse!
          res << [s.size, d1.size, d2.size, d3.size, d3 == "c" * n]
        end
        res
        "##
    ));
}

/// A frozen String is shared from 33 bytes: `+s`, `dup` and
/// `clone(freeze: false)` are unfrozen copies that can be written to
/// without touching it, `clone` a frozen one.
#[test]
fn copies_of_a_frozen_string() {
    run_test(&format!(
        r##"
        res = []
        {SIZES}.each do |n|
          f = ("b" * n).freeze
          u = +f; cl = f.clone; cf = f.clone(freeze: false); d = f.dup
          res << [u.frozen?, cl.frozen?, cf.frozen?, d.frozen?, u.equal?(f), cl.equal?(f)]
          u << "x"; cf.setbyte(0, 67); d.clear
          res << [f == "b" * n, f.frozen?, u.size, u[-1], cf[0], cf.size, d.size, cl == f]
          # `+` of an unfrozen String is the String itself.
          m = "c" * n
          res << (+m).equal?(m)
          # Many copies of one frozen String, each appended to.
          copies = 5.times.map {{ |i| f.dup << i.to_s }}
          res << copies.map {{ |x| [x.size, x[-1]] }} << f.size
        end
        res
        "##
    ));
}

/// Frozen literals, Symbol names and Hash keys are interned Strings
/// (fstrings), which serve as the root of their copies or are copied
/// from, never turned into a view.
#[test]
fn copies_of_interned_strings() {
    run_test(
        r##"
        res = []
        5.times do
          lit = "a frozen literal that is longer than thirty-two bytes".freeze
          l = lit.dup; l << "!"; l2 = +lit; l2.upcase!
          res << [lit, l, l2, lit.frozen?, l.frozen?]
        end
        sym = :a_symbol_name_that_is_longer_than_thirty_two_bytes
        n1 = sym.name.dup; n1 << "?"
        res << [n1, sym.name, sym.name.frozen?, sym.to_s << "!"]
        h = {}
        k = "k" * 50
        h[k] = 1
        key = h.keys[0]
        kd = key.dup; kd << "x"; k << "y"
        res << [key.size, key.frozen?, kd.size, k.size, h.key?("k" * 50)]
        interned = -("i" * 40)
        d = interned.dup; d << "!"
        res << [interned.size, d.size, (-("i" * 40)).equal?(interned)]
        res
        "##,
    );
}

/// The copy carries the class, the instance variables, the encoding and
/// the validity of the original; `clone` the singleton class too.
#[test]
fn copies_keep_class_ivars_and_encoding() {
    run_test(&format!(
        r##"
        class SharedCopyStr < String
          attr_accessor :x
        end
        res = []
        {SIZES}.each do |n|
          m = SharedCopyStr.new("q" * n)
          m.x = 1
          m.instance_variable_set(:@y, [n])
          def m.only_here = :singleton
          d = m.dup; c = m.clone
          d << "1"
          res << [d.class, c.class, d.x, c.instance_variable_get(:@y), m.size, d.size,
                  d.respond_to?(:only_here), c.only_here]
          # String.new of a subclass instance is a plain String.
          res << String.new(m).class

          e = "é" * n
          ed = e.dup; ed << "z"
          res << [e.size, e.bytesize, ed.size, ed.encoding.name, ed.valid_encoding?, ed.ascii_only?]
          b = ("\xff".b * n)
          bd = b.dup; bd << "\x00".b
          res << [bd.encoding.name, bd.bytesize, bd.valid_encoding?, b.bytesize]
          broken = "\xff" * n
          bk = broken.dup
          res << [bk.valid_encoding?, bk.encoding.name, bk == broken]
          # `String.new(s, encoding:)` re-tags its own copy only.
          a = "d" * n
          a2 = String.new(a, encoding: "BINARY"); a2 << "\xff".b
          res << [a.encoding.name, a2.encoding.name, a2.bytesize, a.bytesize, a.ascii_only?]
        end
        res
        "##
    ));
}

/// `encode` to an encoding under which the bytes read the same returns a
/// copy that shares them, tagged with the destination; `encode!` re-tags
/// the receiver where it stands.
#[test]
fn encode_without_a_conversion_shares() {
    run_test(&format!(
        r##"
        res = []
        {SIZES}.each do |n|
          s = "a" * n
          e = s.encode(Encoding::UTF_8)
          u = s.encode("US-ASCII")
          res << [e.equal?(s), e == s, u.encoding.name, u.ascii_only?, s.encoding.name]
          u.setbyte(0, 100); e << "é"
          res << [s == "a" * n, u[0], u.size, e.size, e.valid_encoding?]
          s << "é"
          res << [s.size, u.size, u.ascii_only?, s.ascii_only?]
          t = "b" * n
          v = t.dup
          res << [t.encode!("US-ASCII").equal?(t), t.encoding.name, t.ascii_only?, t.size,
                  v.encoding.name, v == t]
          t << "c"
          res << [t.size, v.size]
        end
        res
        "##
    ));
}

/// A buffer that grows while snapshots of it are taken: the append after
/// each `dup` finds the receiver shared and detaches it with room to
/// grow. Long enough to be compiled, so the inline `<<` and `setbyte`
/// take their detach paths too.
#[test]
fn snapshots_of_a_growing_buffer() {
    run_test(
        r##"
        buf = +""
        snaps = []
        400.times do |i|
          buf << "0123456789"
          snaps << buf.dup if i % 7 == 0
          buf << 65 + i % 26
        end
        ok = snaps.each_with_index.all? { |s, k| s.size == (k * 7 + 1) * 11 - 1 && buf.start_with?(s) }
        marks = snaps.map { |s| t = s.dup; t.setbyte(0, 33); [t[0], s[0]] }.uniq
        [buf.size, snaps.size, ok, marks, snaps.last.size, buf[-12, 12]]
        "##,
    );
}

/// A view of part of a String and a copy of the whole of it share one
/// root; writes to any of the three stay apart.
#[test]
fn copies_and_substrings_share_one_buffer() {
    run_test(
        r##"
        res = []
        [100, 2000].each do |n|
          s = ("0123456789" * (n / 10))
          mid = s[10, n - 20]
          d = s.dup
          md = mid.dup
          s[0] = "X"; mid << "M"; d << "D"; md.setbyte(0, 90)
          res << [s[0, 2], s.size, mid[0, 2], mid[-1], mid.size, d[0, 2], d[-1], d.size, md[0, 2], md.size]
          # `replace` with a view, with a copy, and with the receiver.
          r = +"r"
          r.replace(mid); r << "1"
          res << [r.size, mid.size]
          r.replace(r); r.send(:initialize, r)
          res << r.size
          t = s.dup; s.replace(t); s << "2"
          res << [s.size, t.size]
        end
        res
        "##,
    );
}

/// #2783: `replace` with a view makes the receiver one more sharer of
/// the view's root. A receiver that is already old then refers to a
/// young root, which the collector only learns through the write
/// barrier: without it the root was freed under the receiver once the
/// view was gone.
#[test]
fn replace_with_a_view_into_an_old_receiver() {
    // Enough garbage for a few minor collections; every safepoint is one
    // under `gc-stress`.
    let churn = if cfg!(feature = "gc-stress") {
        50
    } else {
        20000
    };
    run_test_once(&format!(
        r##"
        a = "x" * 100
        4.times {{ GC.start }}
        res = []
        4.times do |k|
          b = ("y" * 2000)[1..]
          a.replace(b)
          b = nil
          {churn}.times {{ "z" * 200 }}
          res << (a == "y" * 1999)
        end
        # The same through a copy of a long String, and `initialize`.
        c = "c" * 100
        4.times {{ GC.start }}
        4.times do |k|
          src = "w" * 3000
          c.replace(src)
          src = nil
          {churn}.times {{ "z" * 200 }}
          res << (c == "w" * 3000)
          c.send(:initialize, "v" * 3000)
          {churn}.times {{ "z" * 200 }}
          res << (c == "v" * 3000)
        end
        res
        "##
    ));
}
