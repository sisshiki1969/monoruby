//! What the fiddle gem has besides calls: `Pointer` arithmetic, comparison
//! and indirection, `Handle`, `Pinned`, and `VALUE`s as words (#3082).
extern crate monoruby;
use monoruby::tests::*;

/// `t { .. }` is the value, or the class and message of the exception.
/// The hidden addresses in messages are replaced.
const PRELUDE: &str = r##"
        require "fiddle"
        def t
          yield
        rescue Exception => e
          "#{e.class}: #{e.message}".gsub(/0x\h+/, "ADDR")
        end
        ptr = Fiddle::Pointer
        handle = Fiddle::Handle
"##;

fn run(code: &str) {
    run_test_once(&format!("{PRELUDE}{code}"));
}

#[test]
fn pointer_arithmetic_and_comparison() {
    run(r##"
        q = ptr.malloc(16, Fiddle::RUBY_FREE)
        n = q.to_i
        int = Class.new { def to_int = 3 }.new
        [(q + 4).size, (q - 4).size, (q + 4).to_i - n, (q + int).to_i - n, (q + 1.9).size,
         (q - ptr.new(8)).class, (q - ptr.new(8)).to_i == n - 8,
         t { q + nil }, t { q + "a" }, t { q - :a },
         q == ptr.new(n), q == n, q.eql?(ptr.new(n)), q != ptr.new(n + 1),
         q <=> ptr.new(n + 1), q <=> ptr.new(n - 1), q <=> ptr.new(n), q <=> n,
         q.inspect.sub(/0x\h+/, "").gsub(/=0x\h+/, "=X"),
         Fiddle::NULL.inspect.sub(/:0x\h+/, "")]
        "##);
}

#[test]
fn pointer_memory_and_indirection() {
    run(r##"
        q = ptr.malloc(17, Fiddle::RUBY_FREE)
        q[0, 17] = "hello\0world12345\0"
        n = q.to_i
        res = [ptr.read(n, 5), ptr.read(q, 5), ptr.write(n, "HE"), ptr.read(n, 5), t { ptr.write(n, 1) }]
        r = q.ref
        res << [r.class, r.ptr == q, r.ptr.size, (-q).ptr == q, +r == q, r.ptr.to_s]

        # C writes an address through the reference: it is the pointer's.
        z = ptr.new(0)
        z.ref[0, 8] = [n].pack("J")
        res << [z.to_i == n, z.null?, z == q, z <=> q, z.to_s, z[0], z[0, 2], (z + 1).to_i == n + 1,
                (z - 1).to_i == n - 1, z.class, z.size, z.to_int == n, z.to_str, z.inspect.include?(n.to_s(16))]
        # and once more, through a second reference to the same place.
        (-z)[0, 8] = [n + 6].pack("J")
        res << z.to_s
        "##);
}

// CRuby crashes on this one.
#[test]
fn a_null_pointer_has_no_target() {
    run_test_no_result_check(
        r##"
        require "fiddle"
        begin
          +Fiddle::NULL
        rescue Fiddle::DLError
        else
          raise "no error"
        end
        "##,
    );
}

// A C function's out-parameter: strtol(3) stores where it stopped.
#[test]
fn a_reference_as_an_out_parameter() {
    run(r##"
        strtol = Fiddle::Function.new(Fiddle.dlopen(nil)["strtol"], [Fiddle::TYPE_VOIDP, Fiddle::TYPE_VOIDP, Fiddle::TYPE_INT], Fiddle::TYPE_LONG)
        str = ptr["123rest"]
        rest = ptr.new(0)
        [strtol.call(str, rest.ref, 10), rest.to_s, (rest - str).to_i]
        "##);
}

#[test]
fn values_as_words() {
    run(r##"
        o = Object.new
        w = Fiddle.dlwrap(o)
        vs = [nil, true, false, 1, -1, 1.5, 0.0, :foo, :"a b", "s", 2**70, 1e300, Object, [1]]
        [w.class, Fiddle.dlunwrap(w).equal?(o), ptr.new(w).to_value.equal?(o),
         [nil, true, false, 1, -1, 123].map { |v| Fiddle.dlwrap(v) },
         vs.map { |v| Fiddle.dlunwrap(Fiddle.dlwrap(v)).equal?(v) || v == Fiddle.dlunwrap(Fiddle.dlwrap(v)) },
         Fiddle::Qtrue, Fiddle::Qfalse, Fiddle::Qnil, Fiddle::Qundef,
         Fiddle::VERSION, Fiddle::BUILD_RUBY_PLATFORM == RUBY_PLATFORM]
        "##);
}

// CRuby crashes on a word that is no object; here it is an ArgumentError.
#[test]
fn a_word_that_is_no_value() {
    run_test_no_result_check(
        r##"
        require "fiddle"
        o = Object.new
        words = [Fiddle::Qundef, 8, 0x1000, 0xffff_ffff_0c, 0xffff_ffff_ffff_0c,
                 Fiddle.dlwrap(o) + 8, Fiddle.dlwrap(o) + (1 << 40)]
        words.each do |word|
          v = Fiddle.dlunwrap(word)
        rescue ArgumentError
        else
          raise "0x#{word.to_s(16)} is #{v.inspect}"
        end
        "##,
    );
}

#[test]
fn memory_functions() {
    run(r##"
        m = Fiddle.malloc(4)
        ptr.new(m)[0, 4] = "abcd"
        m = Fiddle.realloc(m, 1000)
        res = [m.class, ptr.new(m)[0, 4]]
        m = Fiddle.realloc(m, 0)
        res << (m != 0) << t { Fiddle.realloc(m, -1) } << t { Fiddle.realloc(m, nil) } << t { Fiddle.realloc(nil, 3) } << t { Fiddle.realloc("a", 3) }
        Fiddle.free(m)
        # They are module functions.
        c = Class.new do
          include Fiddle
          def go = [free(realloc(malloc(3), 5)), dlwrap(1), dlunwrap(3), dlopen(nil).class]
        end
        res << c.new.go << c.private_method_defined?(:malloc)
        "##);
}

#[test]
fn pinned() {
    run(r##"
        o = Object.new
        b = Fiddle::Pinned.new(o)
        [b.ref.equal?(o), b.cleared?, b.clear.equal?(b), b.cleared?, t { b.ref },
         Fiddle::ClearedReferenceError.superclass, t { Fiddle::Pinned.new },
         Fiddle::Pinned.new(nil).cleared?, Fiddle::Pinned.new(false).cleared?]
        "##);
}

#[test]
fn handle_symbols() {
    run(r##"
        [handle["strlen"].class, handle.sym("strlen") == handle["strlen"],
         handle.sym_defined?("strlen") == handle["strlen"], handle.sym_defined?("nope_x"),
         t { handle["nope_x"] }, t { handle.sym("nope_x") },
         handle::DEFAULT.frozen?, handle::NEXT.frozen?, handle::NEXT.class,
         handle::DEFAULT["strlen"] == handle["strlen"],
         Fiddle.dlopen(nil).sym_defined?("nope")]
        "##);
}

#[test]
fn handle_lifetime() {
    run(r##"
        lib = RUBY_PLATFORM.include?("darwin") ? "/usr/lib/libSystem.B.dylib" : "libm.so.6"
        h = Fiddle.dlopen(lib)
        res = [File.basename(h.file_name || lib) == File.basename(lib)]
        res << [h.to_ptr.class, h.to_ptr.to_i == h.to_i, h.to_ptr.size, h.sym_defined?("cos") == h["cos"]]
        res << [h.close_enabled?, h.enable_close, h.close_enabled?, h.disable_close, h.close_enabled?]
        res << [h.close, t { h.close }, t { h["cos"] }, t { h.sym("cos") }, t { h.sym_defined?("cos") }]

        # The block form closes the handle, whatever the block does.
        inner = nil
        x = handle.new(lib) { |y| inner = y; res << y.sym("cos").class }
        res << x.equal?(inner) << t { x["cos"] }
        res << t { handle.new(lib) { |y| inner = y; raise "x" } } << t { inner["cos"] }

        # A handle that is closed when it is collected.
        20.times { handle.new(lib).enable_close }
        GC.start
        res << Fiddle.dlopen(lib)["cos"].class
        "##);
}
