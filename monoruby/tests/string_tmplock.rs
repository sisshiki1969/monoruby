//! A String under `rb_str_locktmp` (#2926): `IO::Buffer.for(string) { }`
//! locks the String for the time of the block, and a mutator raises
//! RuntimeError "can't modify string; temporarily locked". The String is
//! not frozen, and a copy of it is not locked.

use monoruby::tests::*;

const PRELUDE: &str = r##"
def t
  yield
rescue Exception => e
  [e.class, e.message]
end
def locked(str = +"test")
  IO::Buffer.for(str) { |buf| r = yield(str); [r, buf.get_string, str.dup] }
end
"##;

#[test]
fn locked_string_refuses_mutators() {
    run_test_with_prelude(
        r##"
        [
          locked { |s| t { s << "x" } }, locked { |s| t { s << 65 } }, locked { |s| t { s.concat("x") } },
          locked { |s| t { s.replace("zz") } }, locked { |s| t { s.clear } }, locked { |s| t { s.insert(0, "x") } },
          locked { |s| t { s.prepend("x") } }, locked { |s| t { s[0] = "x" } }, locked { |s| t { s[/t/] = "x" } },
          locked { |s| t { s.setbyte(0, 65) } }, locked { |s| t { s.force_encoding("BINARY") } },
          locked { |s| t { s.encode!("UTF-16LE") } }, locked { |s| t { s.unicode_normalize! } },
          locked { |s| t { s.scrub! } }, locked { |s| t { s.slice!(0) } }, locked { |s| t { s.tr!("t", "x") } },
          locked { |s| t { s.squeeze! } }, locked { |s| t { s.delete!("t") } },
          locked { |s| t { s.sub!("t", "x") } }, locked { |s| t { s.gsub!("t", "x") } },
          locked { |s| t { s.gsub!(/t/) { "x" } } }, locked { |s| t { s.upcase! } }, locked { |s| t { s.capitalize! } },
          locked { |s| t { s.chop! } }, locked { |s| t { s.succ! } }, locked { |s| t { s.reverse! } },
          locked { |s| t { s.append_as_bytes("x") } }, locked { |s| t { s.bytesplice(0, 1, "x") } },
          locked { |s| t { s.send(:initialize, "q") } }, locked { |s| t { s.send(:initialize_copy, "q") } },
          locked { |s| t { s.freeze } },
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn locked_string_is_not_frozen() {
    run_test_with_prelude(
        r##"
        [
          locked { |s| s.frozen? }, locked { |s| (+s).equal?(s) },
          locked { |s| s.dup << "x" }, locked { |s| c = s.clone; [c << "x", c.frozen?] },
          locked { |s| String.new(s) << "x" }, locked { |s| s[0, 2] << "x" },
          locked { |s| s.instance_variable_set(:@a, 1) }, locked { |s| def s.q = 1; s.q },
          locked { |s| [s.to_sym, "#{s}!", s + "x", s * 2, s.sub("t", "x"), s.unpack("C*"), s.sum] },
          locked { |s| Marshal.load(Marshal.dump(s)) << "x" },
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn lock_ends_with_the_block() {
    run_test_with_prelude(
        r##"
        s = +"test"
        a = IO::Buffer.for(s) { 1 }
        b = (s << "a").dup
        c = [1].each { IO::Buffer.for(s) { break 5 } }
        d = (s << "b").dup
        e = t { IO::Buffer.for(s) { raise "x" } }
        f = (s << "c").dup
        g = catch(:t) { IO::Buffer.for(s) { throw :t, 6 } }
        h = (s << "d").dup
        fr = "abc".freeze
        i = IO::Buffer.for(fr) { |buf| [buf.readonly?, t { fr << "x" }] }
        q = +"abc"
        j = IO::Buffer.for(q) { |buf| buf.set_string("X") }
        w = +"abc"
        nb = IO::Buffer.for(w)
        w << "d"
        [a, b, c, d, e, f, g, h, i, j, q, nb.get_string, w, s.frozen?]
        "##,
        PRELUDE,
    );
}

/// A String one buffer has locked is refused by a second one. (CRuby's
/// inner `IO::Buffer.for` then unlocks the String on its way out, so its
/// outer one raises "temporal unlocking already unlocked string" when
/// the block ends; here the outer lock stays, which this test does not
/// look at.)
#[test]
fn nested_lock_is_refused() {
    run_test_with_prelude(
        r##"
        q = +"abc"
        inner = nil
        IO::Buffer.for(q) do
          inner = t { IO::Buffer.for(q) { |b| b.size } }
        end rescue nil
        inner
        "##,
        PRELUDE,
    );
}

/// A chilled String warns once, when it is about to be locked
/// (`rb_str_modify`), and the lock's own mark is no chill.
#[test]
fn a_chilled_string_warns_once() {
    run_test_with_prelude(
        r##"
        $w = []
        def Warning.warn(m, **) = (w = m[/warning: .*frozen in the future/]) && $w << w
        Warning[:deprecated] = true
        q = :sym.to_s
        a = IO::Buffer.for(q) { |buf| [buf.readonly?, q.frozen?, t { q << "x" }] }
        q << "y"
        r = :other.to_s
        r << "z"
        b = IO::Buffer.for(r) { t { r << "x" } }
        r << "w"
        Warning[:deprecated] = false
        [a, q, b, r, $w]
        "##,
        PRELUDE,
    );
}

/// The JIT's inline `String#<<` and `#setbyte` leave a locked String to
/// the builtin, as they leave a chilled one.
#[test]
fn compiled_stores_see_the_lock() {
    run_test_with_prelude(
        r##"
        def app(s) = s << "x"
        def app2(s) = s << 65
        def sb(s) = s.setbyte(0, 66)
        def iv(s) = s.instance_variable_set(:@a, 1)
        def fz(s) = s.frozen?
        s = +"test"
        300.times { app(s); app2(s); sb(s); iv(s); fz(s); s.replace("t") if s.bytesize > 64 }
        s.replace("test")
        a = IO::Buffer.for(s) { |b| [t { app(s) }, t { app2(s) }, t { sb(s) }, iv(s), fz(s), b.get_string, s.dup] }
        [a, app(s).dup, sb(s), s, s.frozen?]
        "##,
        PRELUDE,
    );
}

/// `io_setstrbuf` is `rb_str_modify` before anything is read: a frozen
/// buffer was written to by `readpartial`, `sysread`, `pread` and
/// `read_nonblock`, and so was a frozen receiver of `unicode_normalize!`.
#[test]
fn read_buffers_are_checked_first() {
    run_test_with_prelude(
        r##"
        z = "/dev/zero"
        nb = ->(n, b) { r, w = IO.pipe; w << "abc"; w.close; x = t { r.read_nonblock(n, b) }; r.close; x }
        [
          t { b = "x".freeze; File.open(z) { |f| f.read(3, b) } },
          t { b = "x".freeze; File.open(z) { |f| f.readpartial(3, b) } },
          t { b = "x".freeze; File.open(z) { |f| f.sysread(3, b) } },
          t { b = "x".freeze; File.open(z) { |f| f.pread(3, 0, b) } },
          nb.(3, "x".freeze),
          t { b = "x".freeze; File.open(z) { |f| f.readpartial(0, b) } },
          t { b = "x".freeze; File.open(z) { |f| f.sysread(0, b) } },
          t { b = "x".freeze; File.open(z) { |f| f.pread(0, 0, b) } },
          nb.(0, "x".freeze),
          locked { |s| t { File.open(z) { |f| f.read(3, s) } } },
          locked { |s| t { File.open(z) { |f| f.readpartial(3, s) } } },
          locked { |s| t { File.open(z) { |f| f.sysread(3, s) } } },
          locked { |s| t { File.open(z) { |f| f.pread(3, 0, s) } } },
          locked { |s| nb.(3, s) },
          (b = +"x"; File.open(z) { |f| [f.readpartial(2, b), f.sysread(2, b), f.pread(2, 0, b)] }; b),
          t { "e\u0301".freeze.unicode_normalize! }, t { "abc".force_encoding("US-ASCII").freeze.unicode_normalize! },
          "e\u0301".unicode_normalize!, "x".frozen?,
        ]
        "##,
        PRELUDE,
    );
}

/// A chilled output buffer warns before anything is read into it.
#[test]
fn a_chilled_read_buffer_warns() {
    run_test_with_prelude(
        r##"
        $w = []
        def Warning.warn(m, **) = (w = m[/warning: .*frozen in the future/]) && $w << w
        Warning[:deprecated] = true
        z = "/dev/zero"
        a = :sym.to_s
        File.open(z) { |f| f.readpartial(2, a) }
        b = :sym.to_s
        File.open(z) { |f| f.sysread(2, b) }
        c = :sym.to_s
        File.open(z) { |f| f.pread(2, 0, c) }
        a << "x"
        Warning[:deprecated] = false
        [a, b, c, $w]
        "##,
        PRELUDE,
    );
}
