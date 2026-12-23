use crate::tests::*;

/// The JIT-inlined `get_value` / `set_value` (little-endian integer
/// types and `:f64` with a literal type symbol): every type, the
/// 64-bit values that need a Bignum, the narrow-type conversion windows,
/// bounds and negative offsets, non-fixnum arguments, read-only /
/// String-backed / sliced / duplicated / resized / freed / transferred
/// buffers — all of which leave the inlined path for the builtin.
#[test]
fn io_buffer_get_set_value_jit() {
    run_test(
        r##"
            b = IO::Buffer.new(64)
            r = nil
            40.times do |i|
              b.set_value(:U8, 0, i); b.set_value(:S8, 1, -i); b.set_value(:u16, 2, i * 300); b.set_value(:s16, 4, -i * 300)
              b.set_value(:u32, 8, i * 70000); b.set_value(:s32, 12, -i * 70000)
              b.set_value(:u64, 16, i * 3000000000); b.set_value(:s64, 24, -i * 3000000000)
              b.set_value(:f64, 32, i * 0.5); b.set_value(:f64, 40, i)
              r = [b.get_value(:U8, 0), b.get_value(:S8, 1), b.get_value(:u16, 2), b.get_value(:s16, 4),
                   b.get_value(:u32, 8), b.get_value(:s32, 12), b.get_value(:u64, 16), b.get_value(:s64, 24),
                   b.get_value(:f64, 32), b.get_value(:f64, 40), b.set_value(:U8, 63, 1), b.get_value(:U32, 8), b.get_value(:f32, 32)]
            end
            er = ->(&blk) { begin; blk.call; rescue => e; [e.class, e.message]; end }
            res = []
            20.times do
              b.set_value(:u64, 40, 2**63 + 5); res << b.get_value(:u64, 40) << b.get_value(:s64, 40)
              b.set_value(:s64, 48, -2**62 - 1); res << b.get_value(:s64, 48) << b.get_value(:u64, 48)
              b.set_value(:u64, 56, 2**62); res << b.get_value(:u64, 56) << b.get_value(:s64, 56)
              res << er.call { b.set_value(:u32, 8, 2**32) } << er.call { b.set_value(:s16, 4, 2**31) } << er.call { b.set_value(:U8, 0, -2**31 - 1) }
              res << er.call { b.set_value(:s32, 12, -2**31 - 1) } << b.set_value(:s32, 12, -2**31) << b.get_value(:s32, 12)
              res << b.set_value(:U8, 0, -1) << b.get_value(:U8, 0) << b.set_value(:u32, 8, -1) << b.get_value(:u32, 8) << b.get_value(:s32, 8)
              res << er.call { b.get_value(:u32, 62) } << er.call { b.get_value(:u32, -1) } << er.call { b.set_value(:u32, 61, 1) } << er.call { b.get_value(:U8, 64) } << b.get_value(:U8, 63)
              res << b.set_value(:f64, 32, 3) << b.get_value(:f64, 32)
              res << er.call { b.set_value(:u32, 8, "x") } << er.call { b.get_value(:u32, 1.5) } << er.call { b.set_value(:u32, nil, 1) }
              ro = IO::Buffer.for("abcdefgh"); res << ro.get_value(:u32, 0) << er.call { ro.set_value(:u32, 0, 1) }
              IO::Buffer.for(+"abcdefgh") { |w| w.set_value(:U8, 0, 65); res << w.get_value(:U8, 0) }
              sl = b.slice(8, 8); res << sl.get_value(:u32, 0); sl.set_value(:u32, 4, 77); res << b.get_value(:u32, 12)
              d = b.dup; d.set_value(:u32, 8, 99); res << [d.get_value(:u32, 8), b.get_value(:u32, 8)]
            end
            b2 = IO::Buffer.new(16)
            20.times { |i| b2.set_value(:u32, 0, i); b2.resize(32) if i == 5; res << b2.get_value(:u32, 0) << (i >= 5 ? b2.set_value(:U8, 31, i) : nil) }
            b2.free
            res << er.call { b2.get_value(:u32, 0) }
            b3 = IO::Buffer.new(8)
            t = b3.transfer
            20.times { |i| t.set_value(:u32, 0, i); res << t.get_value(:u32, 0) << er.call { b3.get_value(:u32, 0) } }
            [r, res]

            "##,
    );
}

/// A float that arrives as a method argument is not already in an fpr, so
/// the inlined `:f64` store converts it into one, and that conversion goes
/// through rdi. With the receiver loaded into rdi first, the store read
/// the float's bits as the buffer. The block above never reaches that
/// path: its own arithmetic leaves the value in an fpr already.
/// The 64-bit types out of line: dewasm's shape — tiny accessor
/// methods (compiled frameless into their caller) whose `:u64` / `:s64`
/// slots see fixnums and Bignums alike at the same sites, so the
/// inlined access answers a Bignum through its helper instead of
/// leaving the compiled code. Covers both signs and both windows'
/// edges, a value that is not an Integer (deopts to the builtin, which
/// converts it), the out-of-window Bignums the builtin raises on, and
/// float registers live across the helper call.
#[test]
fn io_buffer_64bit_bignum_paths() {
    run_test(
        r##"
            class Mem
              def initialize = (@b = IO::Buffer.new(64))
              def ld(a) = @b.get_value(:u64, a)
              def lds(a) = @b.get_value(:s64, a)
              def st(a, v) = @b.set_value(:u64, a, v)
              def sts(a, v) = @b.set_value(:s64, a, v)
            end
            m = Mem.new
            vals = [0, 1, -1, 2**62 - 1, 2**62, -2**62, -2**62 - 1, 2**63 - 1, -2**63, 2**63, 2**64 - 1, 12345]
            er = ->(&blk) { begin; blk.call; rescue => e; [e.class, e.message]; end }
            res = []
            f = 1.5
            30.times do |i|
              v = vals[i % vals.size]
              g = f * i
              res << m.st(0, v) << m.ld(0) << m.lds(0)
              res << m.sts(8, v % 2**63) << m.lds(8) << m.ld(8)
              res << m.st(16, v & (2**64 - 1)) << m.ld(16)
              res << (g + 0.25)
            end
            10.times do |i|
              res << er.call { m.st(24, 2**64 + i) } << er.call { m.st(24, -2**63 - 1 - i) }
              res << er.call { m.sts(24, 2**63 + i) } << er.call { m.sts(24, -2**63 - 1 - i) }
              res << m.st(32, 2.0**62 + i * 1024) << m.ld(32) << m.sts(40, -3.75) << m.lds(40)
            end
            res
            "##,
    );
}

#[test]
fn io_buffer_set_value_f64_argument() {
    run_test(
        r##"
            def store(b, off, v) = b.set_value(:f64, off, v)
            def fetch(b, off) = b.get_value(:f64, off)
            b = IO::Buffer.new(64)
            sum = 0.0
            1000.times { |i| store(b, (i % 8) * 8, i * 1.5); sum += fetch(b, (i % 8) * 8) }
            [sum, fetch(b, 0), fetch(b, 56)]
            "##,
    );
}

#[test]
fn io_buffer_map_and_bitwise() {
    // .map: mmap-backed buffers (FILE flag word, write-through to the
    // file, size/offset/flags forms, READONLY/PRIVATE, EACCES for a
    // read-only fd without READONLY, EINVAL for a non-page-aligned
    // offset, ArgumentError for an empty file) and the bitwise family
    // (cyclic mask, TypeError/MaskError/AccessError ordering).
    run_test_once(
        r##"
            require "tempfile"
            r = []
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            t = Tempfile.new("mrb_map"); File.write(t.path, "abcdefghij")
            f = File.open(t.path, "r+")
            b = IO::Buffer.map(f)
            r << [b.size, b.get_string, b.mapped?, b.external?, b.shared?, b.private?, b.readonly?]
            r << b.to_s.sub(/0x\h+/, "0xA")
            b.set_string("XY")
            r << File.read(t.path)
            b.free
            b2 = IO::Buffer.map(f, 4); r << [b2.size, b2.get_string]; b2.free
            b3 = IO::Buffer.map(f, 4, 0, IO::Buffer::READONLY)
            r << [b3.readonly?, er.call { b3.set_string("z") }]; b3.free
            b4 = IO::Buffer.map(f, nil, 0, IO::Buffer::PRIVATE)
            r << [b4.private?, b4.shared?]
            b4.set_string("QQ"); r << File.read(t.path); b4.free
            f.close
            f2 = File.open(t.path, "r")
            r << (begin; IO::Buffer.map(f2); :no_raise; rescue => e; e.class.ancestors.include?(SystemCallError); end)
            b5 = IO::Buffer.map(f2, nil, 0, IO::Buffer::READONLY); r << b5.get_string(0, 2); b5.free
            f2.close
            t2 = Tempfile.new("mrb_empty"); f3 = File.open(t2.path, "w+")
            r << er.call { IO::Buffer.map(f3) }
            f3.close; t2.close!
            # Page size is platform-dependent (16 KiB on Apple Silicon),
            # so align the offset to the real page size.
            File.write(t.path, "z" * (IO::Buffer::PAGE_SIZE + 904))
            f4 = File.open(t.path, "r+")
            b6 = IO::Buffer.map(f4, nil, IO::Buffer::PAGE_SIZE); r << [b6.size, b6.get_string(0, 3)]; b6.free
            r << (begin; IO::Buffer.map(f4, nil, 100); :no_raise; rescue => e; e.class.ancestors.include?(SystemCallError); end)
            f4.close; t.close!
            r << er.call { IO::Buffer.map("str") }
            # bitwise family
            b = IO::Buffer.for("12345".b)
            m = IO::Buffer.for("\xF8\x8F".b)
            r1 = b & m; r << [r1.get_string, r1.internal?, r1.size]
            r << (b | m).get_string << (b ^ m).get_string
            r4 = ~b; r << [r4.get_string, r4.internal?] << b.get_string
            IO::Buffer.for(+"12345") { |bb| res = bb.and!(m); r << [res.equal?(bb), bb.get_string, bb.external?] }
            IO::Buffer.for(+"12345") { |bb| bb.or!(m); r << bb.get_string }
            IO::Buffer.for(+"12345") { |bb| bb.xor!(m); r << bb.get_string }
            IO::Buffer.for(+"12345") { |bb| bb.not!; r << bb.get_string }
            r << er.call { b & "x" } << er.call { b.and!(nil) }
            e = IO::Buffer.new(0)
            r << er.call { b & e } << er.call { b.and!(e) }
            r << er.call { IO::Buffer.for("abc").and!(m) }
            lk = IO::Buffer.new(2); lk.set_string("ab")
            lk.locked { lk.and!(m); r << lk.get_string }
            r
            "##,
    );
}

#[test]
fn io_buffer_copy() {
    // Argument forms, memmove overlap semantics, slices on either
    // side, empty/freed sources, and CRuby's error classes, messages
    // and check ordering (source range before writability before
    // destination bounds; locked buffers stay writable).
    run_test_once(
        r##"
            r = []
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            src = IO::Buffer.for("ABCDEFGH")
            b = IO::Buffer.new(16)
            r << b.copy(src) << b.get_string
            r << b.copy(src, 4) << b.get_string
            r << b.copy(src, 2, 3) << b.copy(src, 0, 3, 5) << b.get_string
            r << b.copy(src, 0, 0) << b.copy(src, 0, nil, 5)
            # overlap within the same buffer: memmove semantics
            o = IO::Buffer.new(10)
            o.set_string("0123456789")
            r << o.copy(o, 2, 6, 0) << o.get_string
            # slice as source and as destination (writes through to parent)
            sl = src.slice(2, 4)
            r << b.copy(sl) << b.get_string(0, 4)
            d = IO::Buffer.new(8)
            dsl = d.slice(2, 4)
            r << dsl.copy(src, 0, 3) << d.get_string
            # empty and freed sources copy 0 bytes; a zero-size destination
            # only fails when there is something to copy
            n = IO::Buffer.new(0)
            r << b.copy(n)
            f = IO::Buffer.new(4); f.free
            r << b.copy(f)
            r << er.call { n.copy(src) } << n.copy(src, 0, 0)
            # bounds and type errors
            r << er.call { b.copy(src, 0, 4, 6) }
            r << er.call { b.copy(src, 14, 4) }
            r << er.call { b.copy(src, -1) }
            r << er.call { b.copy(src, 0, -2) }
            r << er.call { b.copy(src, 0, 2, -1) }
            r << er.call { b.copy(src, 0, 2, 9) }
            r << er.call { b.copy(src, 0, nil, 9) }
            r << er.call { b.copy(123) }
            r << er.call { b.copy(nil) }
            r << er.call { b.copy("str") }
            r << er.call { b.copy(src, 1.5) }
            r << er.call { b.copy(src, 0, 2, nil) }
            # readonly: source-side errors win, then AccessError before
            # the destination bounds check
            ro = IO::Buffer.for("frozen")
            r << er.call { ro.copy(src) }
            r << er.call { ro.copy(src, 0, 2, 9) }
            r << er.call { ro.copy(src, -1) }
            # locked buffers may still be copied into and out of
            lk = IO::Buffer.new(8)
            lk.locked { r << lk.copy(src, 0, 2) }
            r << lk.get_string
            lk.locked { r << b.copy(lk, 0, 2) }
            r
            "##,
    );
    run_test_error(r#"IO::Buffer.new(4).copy"#);
    run_test_error(r#"s = IO::Buffer.for("ab"); IO::Buffer.new(4).copy(s, 0, 1, 0, 0)"#);
}

#[test]
fn io_buffer_string_args_and_views() {
    // The CRuby-verified fine print of the string-facing API:
    // get_string's encoding argument (Encoding object, name String,
    // unknown-name fallback to BINARY, nil offset/length), set_string's
    // (offset, length, source_offset) shape with #copy's error set and
    // check order, slice argument forms and invalidation, clear
    // defaults and value masking, hexdump, and each_byte bounds.
    run_test_once(
        r##"
            r = []
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            g = IO::Buffer.new(8); g.set_string("h\xC3\xA9llo")
            r << [g.get_string(0, 3, Encoding::UTF_8).encoding.name, g.get_string(0, 3).encoding.name]
            r << [g.get_string(0, 3, "UTF-8").encoding.name, g.get_string(0, 2, "BINARY").encoding.name]
            r << [g.get_string(0, 2, "ASCII-8BIT").encoding.name, g.get_string(0, 2, "BOGUS").encoding.name]
            r << [g.get_string(nil).bytesize, g.get_string(0, nil).bytesize, g.get_string(0, 2, Encoding::BINARY).encoding.name]
            # set_string: (string, offset = 0, length = nil, source_offset = 0)
            w = IO::Buffer.new(8)
            r << [w.set_string("abcdef", 1, 2), w.get_string]
            r << [w.set_string("abcdef", 0, 2, 3), w.get_string]
            r << [w.set_string("abc", 0, nil, 2), w.get_string(0, 2)]
            r << [w.set_string(""), w.set_string("", 8)]
            o = Object.new; def o.to_str; "XY"; end
            r << [w.set_string(o, 6), w.get_string(6)]
            r << er.call { w.set_string(123) } << er.call { w.set_string(:ab) }
            r << er.call { w.set_string("abc", 0, 5) }
            r << er.call { w.set_string("abc", 0, 2, 5) }
            r << er.call { w.set_string("abc", -1) } << er.call { w.set_string("abc", nil) }
            r << er.call { w.set_string("abc", 0, -1) } << er.call { w.set_string("abc", 0, 1, -1) }
            r << er.call { w.set_string("aa", 100) } << er.call { w.set_string("", 9) }
            # readonly: conversion and index extraction beat AccessError,
            # AccessError beats the source-range checks
            ro = IO::Buffer.for("frozen")
            r << er.call { ro.set_string("x") } << er.call { ro.set_string("x", -1) }
            r << er.call { ro.set_string(123) } << er.call { ro.set_string("x", 0, 5) }
            # the source string may be the buffer's own backing store
            str = +"abcd"
            IO::Buffer.for(str) { |bb| bb.set_string(str, 1, 3) }
            r << str
            # slice forms, nesting, bounds, invalidation
            p8 = IO::Buffer.new(8); p8.set_string("abcdefgh")
            r << [p8.slice.size, p8.slice(3).get_string, p8.slice(2, 4).slice(1, 2).get_string]
            r << er.call { p8.slice(9) } << er.call { p8.slice(0, 9) }
            r << er.call { p8.slice(-1) } << er.call { p8.slice(0, -1) }
            rsl = IO::Buffer.for("frozen").slice(1, 3)
            r << [rsl.readonly?, er.call { rsl.set_string("x") }]
            big = IO::Buffer.new(8); bsl = big.slice(4, 4); big.resize(2)
            r << er.call { bsl.get_string }
            fb = IO::Buffer.new(8); fsl = fb.slice(0, 4); fb.free
            r << er.call { fsl.get_string }
            # clear: default value/offset, values masked to a byte
            c = IO::Buffer.new(4)
            r << [c.clear(0x41).get_string, c.clear.get_string.bytes, c.clear(0x141).get_string.bytes]
            r << er.call { IO::Buffer.for("ab").clear(1) }
            # hexdump
            h = IO::Buffer.new(20); h.set_string("Hello World! \x01\x02")
            r << h.hexdump
            # each_byte: bounds check the offset. An overlong count is NOT
            # compared: CRuby yields exactly count items, reading past the
            # end of the buffer (garbage bytes); monoruby clamps at size.
            eb = IO::Buffer.for("abcdef")
            r << [eb.each_byte(2).to_a, eb.each_byte(1, 3).to_a]
            r << er.call { eb.each_byte(7) {} } << (eb.each_byte(6) {} && :ok)
            r << er.call { eb.each_byte(-1) {} } << er.call { eb.each_byte(nil) {} }
            r << er.call { eb.each_byte(0, -1) {} }
            # resize: growth zero-fills and keeps content
            gr = IO::Buffer.new(4); gr.set_string("abcd"); gr.resize(8)
            r << [gr.size, gr.get_string.bytes]
            r << er.call { gr.resize("x") } << er.call { gr.resize(-1) }
            r
            "##,
    );
}

#[test]
fn io_buffer_set_value_constant_range() {
    // The inlined narrow store tests CRuby's `NUM2UINT` / `NUM2INT`
    // window at run time, which a value the compiler can see settles
    // statically instead. Both halves of that have to hold: a constant
    // inside the window stores the same byte the checked path would,
    // and one outside keeps the check, so the deopt still hands the
    // store to the builtin and CRuby's own `RangeError` comes out.
    //
    // Both the type symbol and the value must be literal at the call
    // site for the store to inline at all, so each case needs its own
    // method rather than a lambda over a table.
    run_test(
        r#"
            b = IO::Buffer.new(64)
            def w_u8(b, n)  = (i=0; while i<n; b.set_value(:U8,  0, 200);         i+=1; end)
            def w_s8(b, n)  = (i=0; while i<n; b.set_value(:S8,  0, -100);        i+=1; end)
            def w_u16(b, n) = (i=0; while i<n; b.set_value(:u16, 2, 60000);       i+=1; end)
            def w_s16(b, n) = (i=0; while i<n; b.set_value(:s16, 4, -30000);      i+=1; end)
            def w_u32(b, n) = (i=0; while i<n; b.set_value(:u32, 8, 4000000000);  i+=1; end)
            def w_s32(b, n) = (i=0; while i<n; b.set_value(:s32, 12, -2000000000); i+=1; end)
            def w_u64(b, n) = (i=0; while i<n; b.set_value(:u64, 16, 12345);      i+=1; end)
            # The window's own edges, which must stay inside it.
            def w_lo(b, n)  = (i=0; while i<n; b.set_value(:u32, 24, -2147483648); i+=1; end)
            def w_hi(b, n)  = (i=0; while i<n; b.set_value(:u32, 28, 4294967295);  i+=1; end)
            def w_slo(b, n) = (i=0; while i<n; b.set_value(:s32, 32, -2147483648); i+=1; end)
            # Outside it: the check stays, and the builtin raises.
            def w_over(b, n)    = (i=0; while i<n; b.set_value(:u32, 36, 4294967296);  i+=1; end)
            def w_under(b, n)   = (i=0; while i<n; b.set_value(:u32, 40, -2147483649); i+=1; end)
            def w_s32over(b, n) = (i=0; while i<n; b.set_value(:s32, 44, 2147483648);  i+=1; end)
            def w_u8over(b, n)  = (i=0; while i<n; b.set_value(:U8,  48, 4294967296);  i+=1; end)

            r = []
            [[:w_u8, :U8, 0], [:w_s8, :S8, 0], [:w_u16, :u16, 2], [:w_s16, :s16, 4],
             [:w_u32, :u32, 8], [:w_s32, :s32, 12], [:w_u64, :u64, 16],
             [:w_lo, :u32, 24], [:w_hi, :u32, 28], [:w_slo, :s32, 32]].each do |m, t, off|
              send(m, b, 400)
              r << [m, b.get_value(t, off)]
            end
            [:w_over, :w_under, :w_s32over, :w_u8over].each do |m|
              r << [m, (begin; send(m, b, 400); :no_raise; rescue => e; [e.class, e.message]; end)]
            end
            # The wrapper shape a wasm backend emits: a literal argument makes
            # the wrapper specializable, so the mask folds and the store's
            # value is a compile-time constant one frame further in.
            class Mem
              def initialize(b) = @b = b
              def iwsb(a, v) = @b.set_value(:U8, a, v & 0xff)
              def iws(a, v)  = @b.set_value(:u32, a, v & 0xffffffff)
            end
            def drive(m, n) = (i=0; while i<n; m.iwsb(52, 300); m.iws(56, -1); i+=1; end)
            drive(Mem.new(b), 500)
            r << [:wrapped, b.get_value(:U8, 52), b.get_value(:u32, 56)]
            r
            "#,
    );
}

#[test]
fn io_buffer_set_value_integer_ranges() {
    // CRuby coerces each value type with its own converter
    // (io_buffer.c: NUM2UINT/NUM2INT below 8 bytes, NUM2ULL/NUM2LL
    // for the 64-bit types), so `:u64` takes the whole
    // [-2^63, 2^64) window — wasm runtimes (dewasm) store negative
    // i64s through it as masked bignums — narrow types wrap inside
    // the C int window and raise CRuby's exact messages outside it,
    // and floats truncate with their own range check.
    run_test_once(
        r##"
            r = []
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            b = IO::Buffer.new(8)
            wr = ->(t, v) { er.call { b.set_value(t, 0, v); b.get_value(t, 0) } }
            # u64/U64: NUM2ULL window, negative wraps
            r << wr.(:u64, 2**64 - 1) << wr.(:u64, -1) << wr.(:u64, 2**63) << wr.(:U64, 2**64 - 1)
            r << wr.(:u64, -2**63) << wr.(:u64, 2**64) << wr.(:u64, -2**63 - 1) << wr.(:u64, -2**64)
            r << wr.(:u64, 2**200) << wr.(:u64, -(2**200))
            # s64: strict i64
            r << wr.(:s64, -2**63) << wr.(:s64, 2**63) << wr.(:s64, -2**63 - 1)
            # u32/u16/U8: int/uint window wraps, then the ulong messages
            r << wr.(:u32, -1) << wr.(:u32, -2**31) << wr.(:u32, -2**31 - 1) << wr.(:u32, 2**32)
            r << wr.(:u32, 2**63) << wr.(:u32, 2**64 - 1) << wr.(:u32, 2**64)
            r << wr.(:u32, -2**63) << wr.(:u32, -2**63 - 1) << wr.(:u32, -2**64)
            r << wr.(:U8, 256) << wr.(:U8, -1) << wr.(:U8, 2**40) << wr.(:u16, 70000)
            # s32/s16/S8: strict i32 window, truncate to width
            r << wr.(:s32, 2**31) << wr.(:s32, -2**31 - 1) << wr.(:s32, 2**64)
            r << wr.(:s16, 40000) << wr.(:S8, -2**31 - 1)
            # floats truncate inside the converter's window
            r << wr.(:u64, 2.5) << wr.(:u64, -1.5) << wr.(:u64, 1.8e19) << wr.(:u64, -1e18)
            r << wr.(:u64, 1e20) << wr.(:u64, -1e19) << wr.(:u64, Float::NAN) << wr.(:u64, Float::INFINITY)
            r << wr.(:s64, 1e19) << wr.(:s64, -1e19)
            r << wr.(:s32, 1e10) << wr.(:s32, -1e10) << wr.(:s32, 1e30) << wr.(:s32, Float::NAN)
            r << wr.(:u32, -1e9) << wr.(:u32, 1e30) << wr.(:u32, 2.5)
            # to_int is honored, nil names the literal in the TypeError
            r << wr.(:s16, Object.new.tap { |o| def o.to_int = 300 })
            r << wr.(:u64, Object.new.tap { |o| def o.to_int = 2**64 - 1 })
            r << wr.(:u64, nil) << wr.(:u64, "x")
            # integers beyond i64 still convert for the float types
            r << wr.(:f64, 2**64) << wr.(:f32, 2**200)
            r
            "##,
    );
}

#[test]
fn io_buffer_value_bounds_and_dup() {
    // Strict Integer offsets for get/set_value, per-item validation
    // of an explicit each/values count, the float conversion
    // TypeError, #dup's writable-internal-copy semantics, and the
    // Comparable family riding on <=>.
    run_test_once(
        r##"
            r = []
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            b = IO::Buffer.new(8)
            r << er.call { b.get_value(:U8, -1) } << er.call { b.set_value(:U8, -1, 0) }
            r << er.call { b.get_value(:U8, nil) } << er.call { b.get_value(:U8, 1.5) }
            r << er.call { b.set_value(:U8, nil, 1) }
            r << er.call { IO::Buffer.for("abcd").set_value(:U8, 0, 1) }
            r << er.call { b.set_value(:U8, 0, "x") } << er.call { b.set_value(:f32, 0, "x") }
            # each/values: up-front offset bound, per-item count validation
            e6 = IO::Buffer.for("abcdef")
            r << e6.values(:U8, 6) << er.call { e6.values(:U8, 7) }
            r << e6.values(:u16, 5) << e6.values(:u16, 0, 3).size
            r << er.call { e6.values(:u16, 0, 4) }
            r << er.call { e6.each(:U8, -1) {} } << er.call { e6.values(:U8, nil) }
            r << er.call { e6.values(:U8, 0, -1) } << er.call { e6.each(:U8, 0, -1) {} }
            # dup / clone: a writable INTERNAL copy, whatever the source
            m = IO::Buffer.new(64, IO::Buffer::MAPPED).dup
            r << [m.internal?, m.mapped?, m.readonly?, m.size]
            n0 = IO::Buffer.new(0).dup
            r << [n0.size, n0.null?]
            dsl = IO::Buffer.for("abcdef").slice(1, 3).dup
            r << [dsl.size, dsl.get_string, dsl.internal?, dsl.external?]
            rd = IO::Buffer.for("frozen").dup
            r << [rd.readonly?, rd.set_string("X"), rd.get_string]
            lk = IO::Buffer.new(4)
            lk.locked { r << er.call { lk.dup } << er.call { lk.clone } }
            str = +"xyz"
            IO::Buffer.for(str) { |v| dv = v.dup; dv.set_string("A"); r << [str, dv.get_string] }
            # Comparable rides on <=>; a non-buffer operand is a TypeError
            x = IO::Buffer.for("ab"); y = IO::Buffer.for("ac")
            r << [x < y, x <= y, y > x, x.between?(x, y)]
            r << er.call { x == "ab" }
            # .string argument errors
            r << er.call { IO::Buffer.string(-1) { } } << er.call { IO::Buffer.string("x") { } }
            # a freed buffer still answers size; data access fails
            fr = IO::Buffer.new(4); fr.free
            r << [er.call { fr.get_value(:U8, 0) }, er.call { fr.get_string }, fr.size]
            r
            "##,
    );
}

#[test]
fn io_buffer_construction_and_flags() {
    // Constants, allocation-kind selection, error classes and
    // messages, flag-forced allocation. Addresses are stripped from
    // #to_s so the comparison with CRuby is stable.
    run_test_once(
        r##"
            b = IO::Buffer
            r = []
            r << [b::EXTERNAL, b::INTERNAL, b::MAPPED, b::SHARED, b::LOCKED, b::PRIVATE, b::READONLY]
            r << (b::PAGE_SIZE > 0) << (b::DEFAULT_SIZE == 65536)
            [:AllocationError, :AccessError, :LockedError, :InvalidatedError, :MaskError].each do |c|
              r << [c, b.const_get(c).superclass]
            end
            strip = ->(buf) { buf.to_s.sub(/0x\h+/, "0xA") }
            buf = IO::Buffer.new(8)
            r << strip.(buf) << buf.inspect.sub(/0x\h+\+/, "0xA+")
            r << strip.(IO::Buffer.new(IO::Buffer::PAGE_SIZE))
            z = IO::Buffer.new(0)
            r << z.to_s << [z.null?, z.valid?, z.empty?, z.size]
            buf.free
            r << buf.to_s << [buf.null?, buf.valid?, buf.size]
            m = IO::Buffer.new(64, IO::Buffer::MAPPED)
            r << [m.mapped?, m.internal?, m.external?]
            i = IO::Buffer.new(IO::Buffer::PAGE_SIZE * 2, IO::Buffer::INTERNAL)
            r << [i.internal?, i.mapped?]
            r << IO::Buffer.new(12, IO::Buffer::INTERNAL | IO::Buffer::SHARED).shared?
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            r << er.call { IO::Buffer.new(-1) }
            r << er.call { IO::Buffer.new(4, 0) }
            r << er.call { IO::Buffer.new("x") }
            r << er.call { IO::Buffer.for(123) }
            r
            "##,
    );
}

#[test]
fn io_buffer_for_string_slice_semantics() {
    // .for (readonly / block-mutable, invalidation at block exit,
    // write-through to the String), .string, slices sharing bytes
    // with independent lock state, get/set_string bounds.
    run_test_once(
        r##"
            r = []
            s = IO::Buffer.for("abc")
            r << [s.external?, s.readonly?, s.valid?]
            begin; s.set_string("x"); rescue => e; r << [e.class, e.message]; end
            str = +"hello"
            inner = nil
            IO::Buffer.for(str) { |x| inner = x; x.set_string("HELLO") }
            r << str << inner.null?
            r << IO::Buffer.for("frozen".freeze).readonly?
            r << (IO::Buffer.string(7) { |bb| bb.set_string("test") })
            b = IO::Buffer.new(8); b.set_string("abcdefgh")
            sl = b.slice(2, 4)
            r << sl.get_string
            sl.set_string("XY")
            r << b.get_string << [sl.external?, sl.internal?]
            b.locked { r << [b.locked?, sl.locked?] }
            gs = IO::Buffer.for("h\xC3\xA9llo".b)
            r << [gs.size, gs.get_string(1, 2), gs.get_string(1)]
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            r << er.call { gs.get_string(10) }
            r << er.call { gs.get_string(0, 100) }
            w = IO::Buffer.new(4); w.set_string("ab", 1)
            r << w.get_string << w.set_string("zzz")
            r << IO::Buffer.new(5).clear(0x41, 1, 3).get_string
            r
            "##,
    );
}

#[test]
fn io_buffer_typed_values_and_iteration() {
    // get_value/set_value across the full 18-symbol type table
    // (lowercase = little-endian, uppercase = big-endian), the
    // set_value return-offset quirk, bounds/unknown-type errors, and
    // the each/values/each_byte iteration family (blockless forms
    // return Enumerators).
    run_test_once(
        r##"
            r = []
            b = IO::Buffer.for("\x01\x02\x03\x04\x05\x06\x07\x88".b)
            %i[U8 S8 u16 U16 s16 S16 u32 U32 s32 S32 u64 U64 s64 S64 f32 F32 f64 F64].each do |t|
              begin
                r << [t, b.get_value(t, 0)]
              rescue => e
                r << [t, e.class, e.message]
              end
            end
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            r << er.call { b.get_value(:U8, 100) }
            r << er.call { b.get_value(:bogus, 0) }
            w = IO::Buffer.new(8)
            r << w.set_value(:U16, 0, 0x0102) << w.get_string(0, 2).bytes
            r << w.set_value(:u16, 2, 0x0102) << w.get_string(2, 2).bytes
            r << w.set_value(:S8, 4, -1) << w.get_string(4, 1).bytes
            r << w.set_value(:f32, 4, 1.5) << w.get_value(:f32, 4)
            r << w.set_value(:F64, 0, -2.25) << w.get_value(:F64, 0)
            r << er.call { w.set_value(:U8, 100, 1) }
            r << b.each(:U8).first(3)
            r << b.each(:u16, 2).first(2)
            r << b.each(:U8, 2, 2).to_a
            c = 0
            b.each(:U8) { |o, v| c += 1 }
            r << c
            r << b.values(:U8).first(4)
            r << b.values(:u32, 4)
            r << b.each_byte.first(3)
            cb = []
            b.each_byte { |x| cb << x }
            r << cb.size
            r
            "##,
    );
}

#[test]
fn io_buffer_lock_transfer_resize_compare() {
    run_test_once(
        r##"
            r = []
            er = ->(&blk) { begin; blk.call; :no_raise; rescue => e; [e.class, e.message]; end }
            lb = IO::Buffer.new(4)
            lb.locked { r << lb.locked?; r << er.call { lb.locked {} } }
            # unlocked again after the block, raised out of or not (4.0)
            r << lb.locked?
            l2 = IO::Buffer.new(4)
            r << er.call { l2.locked { l2.resize(8) } } << l2.locked?
            l3 = IO::Buffer.new(4)
            r << er.call { l3.locked { l3.free } }
            l4 = IO::Buffer.new(4)
            r << er.call { l4.locked { l4.transfer } }
            r << (IO::Buffer.new(4).locked { :ret })
            b2 = IO::Buffer.new(4)
            t = b2.transfer
            r << [b2.null?, t.valid?, t.size]
            rz = IO::Buffer.new(8); rz.resize(4)
            r << [rz.size, rz.get_string]
            r << er.call { IO::Buffer.for("abc").resize(5) }
            n = IO::Buffer.new(0); n.resize(4)
            r << [n.size, n.internal?]
            x = IO::Buffer.new(2); x.set_string("ab")
            y = IO::Buffer.new(2); y.set_string("ab")
            # CRuby's IO::Buffer#<=> leaks the raw memcmp(3) result, whose
            # magnitude varies with the libc/CPU (e.g. -1 vs -32769 for the
            # same operands on different glibc builds) — compare the sign
            # only, or the differential test is flaky across environments.
            r << [x == y, (x <=> y) <=> 0]
            y.set_string("ac")
            r << [x == y, (x <=> y) <=> 0]
            r << er.call { x <=> "ab" }
            r
            "##,
    );
}

/// `__address` is a monoruby extension (no CRuby counterpart, so no
/// oracle comparison): an Integer for stable storages that really
/// points at the bytes (cross-checked through a Fiddle read), nil for
/// storages whose bytes can move and for null/freed buffers.
#[test]
fn io_buffer_address() {
    let res = run_test_no_result_check(
        r##"
            require "fiddle"
            b = IO::Buffer.new(16)
            a = b.__address
            ok = a.is_a?(Integer) && a > 0
            # The address is the storage itself, not a copy.
            b.set_string("ABC")
            ok &&= Fiddle::Pointer.new(a)[0, 3] == "ABC"
            ok &&= b.__address == a
            # No stable address: empty, string-backed, slice, freed.
            ok &&= IO::Buffer.new(0).__address.nil?
            ok &&= IO::Buffer.for("hello").__address.nil?
            ok &&= b.slice(4, 8).__address.nil?
            b.free
            ok &&= b.__address.nil?
            ok
            "##,
    );
    assert_eq!(res, crate::Value::bool(true));
}

#[test]
fn io_buffer_write_and_mask_overlap() {
    run_test_once(
        r##"
            Warning[:experimental] = false
            r = []
            path = "/tmp/monoruby_iobuf_write_#{$$}"
            File.open(path, "wb+") do |f|
              b = IO::Buffer.new(5)
              b.set_string("Hello")
              r << b.write(f) << b.write(f, 2, 3) << b.write(f, 0, 1) << b.write(f, nil, 4)
              r << (b.write(f, 6) rescue $!.message) << (b.write("x") rescue $!.class)
              f.rewind
              r << f.read
            end
            File.delete(path)
            buf = IO::Buffer.new(8)
            buf.set_string("abcdefgh")
            [[[0, 4], [2, 4]], [[2, 2], [1, 6]], [[0, 4], [4, 4]]].each do |d, m|
              r << (buf.slice(*d).xor!(buf.slice(*m)) && :ok rescue [$!.class, $!.message])
            end
            r
            "##,
    );
}

/// `IO::Buffer#each` decodes every value before the first yield; the
/// Bignums not yet yielded must survive a collection in the block.
#[test]
fn io_buffer_each_values_survive_gc_in_block() {
    run_test_once(
        r##"
            Warning[:experimental] = false
            buf = IO::Buffer.new(8 * 20)
            20.times { |i| buf.set_value(:u64, i * 8, 2**63 + i) }
            res = []
            buf.each(:u64) { |off, v| GC.start; $junk = Array.new(2_000) { [_1] }; res << [off, v - 2**63] }
            res
            "##,
    );
}

/// #2590: the byte-order constants are flag bits, and `size_of`,
/// `get_values`, `set_values`, `read`, `pread`, `pwrite` exist. `length`
/// is a minimum for the IO methods, and a failed transfer answers
/// `-errno`.
#[test]
fn io_buffer_values_and_io_transfers() {
    run_test_once(
        r##"
            require "tempfile"
            Warning[:experimental] = false
            B = IO::Buffer
            r = [B::BIG_ENDIAN, B::LITTLE_ENDIAN, B::NETWORK_ENDIAN, B::HOST_ENDIAN == B::LITTLE_ENDIAN || B::HOST_ENDIAN == B::BIG_ENDIAN]
            er = ->(&blk) { begin; blk.call; rescue => e; [e.class, e.message]; end }
            r << B.size_of(:u32) << B.size_of([:U8, :f64, :S16]) << B.size_of([])
            r << er.call { B.size_of("u32") } << er.call { B.size_of(:nope) } << er.call { B.size_of([:U8, 1]) }
            b = B.new(16)
            r << b.set_values([:U8, :U16, :f32], 1, [1, 513, 1.5]) << b.get_values([:U8, :U16, :f32], 1)
            r << b.get_string.unpack("C*") << b.get_values([], 100) << b.set_values([], 100, [])
            r << er.call { b.get_values(:U8, 0) } << er.call { b.get_values([:U8], -1) }
            r << er.call { b.get_values([:U8, :u64], 9) } << er.call { b.get_values(["U8"], 0) }
            r << er.call { b.get_values([:U8], "0") } << er.call { b.get_value("U8", 0) }
            r << er.call { b.set_values(:U8, 0, [1]) } << er.call { b.set_values([:U8], 0, 1) }
            r << er.call { b.set_values([:U8], 0, [1, 2]) } << er.call { b.set_values([:U8, :nope], 0, [7, 2]) }
            r << b.get_value(:U8, 0) << er.call { B.for("abc").set_values([:U8], 0, [1]) }
            r << B.for("abc").get_values([:U8, :U8], 1)

            pipe = ->(s, &blk) { rd, wr = IO.pipe; wr.write(s); wr.close; x = blk.call(rd); rd.close; x }
            b = B.new(8)
            r << pipe.call("hello") { |io| [b.read(io), b.get_string] }
            b.clear
            r << pipe.call("hello") { |io| [b.read(io, 3, 2), b.get_string] }
            r << pipe.call("hello world!") { |io| [b.read(io, 2, 6), b.get_string, io.read] }
            r << pipe.call("") { |io| b.read(io) } << pipe.call("abc") { |io| b.read(io, 0, 8) }
            r << pipe.call("abc") { |io| er.call { b.read(io, 9) } } << pipe.call("abc") { |io| er.call { b.read(io, nil, 9) } }
            r << pipe.call("abc") { |io| er.call { b.read(io, -1) } } << pipe.call("abc") { |io| er.call { b.read(io, 1, -1) } }
            r << pipe.call("abc") { |io| er.call { b.read(io, "1") } } << er.call { b.read(Object.new) }
            r << pipe.call("abc") { |io| er.call { B.for("xyz").read(io) } }
            r << er.call { rd, = IO.pipe; rd.close; b.read(rd) } << (wr = IO.pipe[1]; b.read(wr))
            rd, wr = IO.pipe; r << B.for("abcd").write(wr, 2, 1); wr.close; r << rd.read

            Tempfile.create("mrb_iob") do |f|
              f.write("0123456789abcdef"); f.flush
              bb = B.new(6)
              r << [bb.pread(f, 0), bb.get_string] << [bb.pread(f, 2, 4), bb.get_string]
              bb.clear
              r << [bb.pread(f, 10, 2, 3), bb.get_string] << [bb.pread(f, 14), bb.get_string] << bb.pread(f, 100)
              r << bb.pread(f, -1) << er.call { bb.pread(f, 0, 7) } << er.call { bb.pread(f, nil) } << f.pos
              bb = B.for("WXYZ??")
              r << [bb.pwrite(f, 2), File.read(f.path)] << [bb.pwrite(f, 0, 2), File.read(f.path)]
              r << [bb.pwrite(f, 14, 2, 1), File.read(f.path)] << [bb.pwrite(f, 20, 1, 5), File.read(f.path)]
              r << bb.pwrite(f, 0, 0, 6) << bb.pwrite(f, -1) << er.call { bb.pwrite(f, 0, 1, 6) } << f.pos
              r << File.open(f.path) { |ro| bb.pwrite(ro, 0) } << File.open(f.path, "a") { |wo| B.new(4).pread(wo, 0) }
            end
            r << B.new(4).pread(IO.pipe[0], 0) << B.for("abcd").pwrite(IO.pipe[1], 0)
            r
            "##,
    );
}

/// #2894: the 128-bit types of CRuby 4.0. They take an Integer only and
/// refuse what does not fit instead of wrapping.
#[test]
fn io_buffer_128bit_types() {
    run_test(
        r##"
            Warning[:experimental] = false
            b = IO::Buffer.new(32)
            er = ->(&blk) { begin; blk.call; rescue => e; [e.class, e.message]; end }
            r = [IO::Buffer.size_of(:u128), IO::Buffer.size_of([:U128, :s128, :S128])]
            [[:u128, 2**128 - 1], [:u128, 0], [:U128, 1], [:s128, 2**127 - 1], [:s128, -2**127], [:S128, -2], [:s128, 2**64]].each do |ty, v|
              b.clear
              r << [b.set_value(ty, 0, v), b.get_value(ty, 0), b.get_string(0, 16).unpack("C*")]
            end
            [[:u128, -1], [:u128, 2**128], [:u128, -2**200], [:s128, 2**127], [:s128, -2**127 - 1],
             [:u128, 1.9], [:u128, "1"], [:u128, nil], [:s128, 3r]].each do |ty, v|
              r << er.call { b.set_value(ty, 0, v) }
            end
            r << er.call { b.get_value(:u128, 17) } << er.call { b.set_value(:U128, 17, 1) }
            b.clear
            b.set_value(:u128, 16, 2**100)
            r << [b.get_value(:u64, 16), b.get_value(:u64, 24), b.get_value(:U128, 16), b.get_value(:S128, 16)]
            r << b.set_values([:u128, :S128], 0, [5, -5]) << b.get_values([:u128, :S128], 0)
            r << b.values(:u128) << b.each(:S128).to_a << b.each(:u128, 16, 1).to_a
            r << 20.times.sum { |i| b.set_value(:s128, 0, -i); b.get_value(:s128, 0) }
            r
            "##,
    );
}

/// #2949: the first buffer of the process says that the class is
/// experimental, through `Warning.warn` with the category, and no later
/// one does.
#[test]
fn io_buffer_experimental_warning() {
    run_test_once(
        r##"
            log = []
            Warning.define_singleton_method(:warn) { |m, category: nil| log << [m[/warning: .*/m], category] }
            Warning[:experimental] = true
            a = IO::Buffer.for("abc")
            b = IO::Buffer.new(4)
            IO::Buffer.string(2) { }
            [log, a.size, b.size]
            "##,
    );
    // The once is used up while the category is off.
    run_test_once(
        r##"
            log = []
            Warning.define_singleton_method(:warn) { |m, category: nil| log << [m, category] }
            Warning[:experimental] = false
            IO::Buffer.new(1)
            Warning[:experimental] = true
            IO::Buffer.new(1)
            IO::Buffer.for("a")
            log
            "##,
    );
    // `map` says it before it looks at its argument, `for` after.
    run_test_once(
        r##"
            log = []
            Warning.define_singleton_method(:warn) { |m, category: nil| log << category }
            r = [(IO::Buffer.for(1) rescue $!.class), log.dup, (IO::Buffer.map(1) rescue $!.class), log.dup]
            IO::Buffer.new(1)
            r << log
            "##,
    );
}

// A value goes through the converter of its C type (`NUM2INT`, `NUM2ULL`,
// `NUM2DBL`, …), with that converter's words for what it refuses.
#[test]
fn io_buffer_set_value_conversions() {
    run_test_once(
        r##"
            Warning[:experimental] = false
            b = IO::Buffer.new(32)
            to_f = Class.new { def to_f = 2.5 }.new
            r = []
            [1.23456789e30, -1e30, 0.0 / 0, 2.0**63, -2.0**63 - 2048, -1.5, nil, "x", :a, true, false, [], 3.5r, 1i,
             to_f, 2**31, -2**31 - 1, 2**32, 2**63, -2**63 - 1, 2**64, -2**64, 2**200, -2**200].each do |v|
              %i[U8 S8 u16 s16 u32 S32 u64 s64 f32 F64].each do |ty|
                r << begin
                  b.set_value(ty, 0, v)
                  b.get_value(ty, 0)
                rescue Exception => e
                  [e.class, e.message.gsub(/#<Class:.*?>/, "C")]
                end
              end
            end
            r
            "##,
    );
}
