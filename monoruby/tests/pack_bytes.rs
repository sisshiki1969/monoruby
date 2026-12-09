//! `pack("C*")` / `pack("c*")` of an Array of Fixnums is answered by a
//! byte loop, without the general template machinery. A trailing space
//! is skipped as whitespace by the template parser, so `pack("C* ")` is
//! the same operation taken the general way: the two must agree byte for
//! byte, and anything the loop does not cover must reach the general
//! path with its coercions and errors intact.
extern crate monoruby;
use monoruby::tests::*;

#[test]
fn the_loop_matches_the_general_path() {
    run_test(
        r##"
        vals = [0, 1, 127, 128, 255, 256, 257, -1, -128, -129, 65535,
                1 << 40, -(1 << 40), (1 << 62) - 1, -(1 << 62)]
        arys = [[], [0], [255], vals, vals * 50, (0..255).to_a,
                Array.new(100_000) { |i| i * 7 }]
        %w[C* c*].map { |t| arys.map { |a| a.pack(t) == a.pack(t + " ") } }
        "##,
    );
}

#[test]
fn the_packed_bytes_themselves() {
    run_test(
        r##"
        all = (0..255).to_a.pack("C*")
        [[65, 66, 67].pack("C*"), [0, 255, 256, -1].pack("C*").bytes,
         [-1, -128, 127, 128].pack("c*").bytes, [].pack("C*"), [].pack("c*"),
         all.bytesize, all.sum, all.bytes == (0..255).to_a,
         Array.new(70_000) { |i| i }.pack("C*").bytes.last(3)]
        "##,
    );
}

/// Binary, and classified as the general path classifies it.
#[test]
fn encoding_and_code_range() {
    run_test(
        r##"
        low = [72, 105].pack("C*")
        high = [72, 200].pack("C*")
        [low, high, [].pack("C*"), Array.new(1000, 0x80).pack("C*")].map do |s|
          [s.encoding.to_s, s.ascii_only?, s.valid_encoding?, s.frozen?, s.bytesize]
        end + [low + "é".b, (low + "é" rescue $!.class.to_s)]
        "##,
    );
}

/// One element that is not a Fixnum, anywhere in the Array, and the
/// general path answers: its coercions, and its errors.
#[test]
fn anything_but_fixnums_takes_the_general_path() {
    run_test(
        r##"
        o = Object.new
        def o.to_int = 66
        try = ->(a, t = "C*") { a.pack(t).bytes rescue [$!.class.to_s, $!.message] }
        [try.([1, 2.9]), try.([2.9, 1]), try.([1, 1 << 70]), try.([-(1 << 70), 1]),
         try.([65, o]), try.([o]), try.([1, nil]), try.([nil]), try.([1, "a"]),
         try.([1, :a], "c*"), try.([1, 2.0, 3], "c*")]
        "##,
    );
}

/// Only the two templates are taken; every other spelling of bytes, and
/// a `buffer:`, is the general path's.
#[test]
fn other_templates_are_untouched() {
    run_test(
        r##"
        a = [65, 66, 67, 68]
        buf = +"x"
        [a.pack("C2"), a.pack("CC*"),
         (a.pack("C*C") rescue [$!.class.to_s, $!.message]), a.pack("C4"), a.pack("c2C*"),
         a.pack("U*"), a.pack("C*", buffer: buf), buf, a.pack("C*", buffer: nil),
         (a.pack("C5") rescue [$!.class.to_s, $!.message]), a.pack("C*x"), a.pack(" C*")]
        "##,
    );
}
