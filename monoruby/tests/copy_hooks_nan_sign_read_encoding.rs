//! Four differences a comparison of CRuby 4.0.9's core with monoruby's
//! left open: `File::Stat#initialize_copy` and `MatchData#initialize_copy`
//! (#3285), the leftovers of the core API (#3286), the sign of the NaN
//! `0.0 / 0.0` is (#3288), and the encoding of what a stream opened for
//! writing too reads (#3289).
extern crate monoruby;
use monoruby::tests::*;

/// `File::Stat#initialize_copy` is `rb_stat_init_copy`: called directly,
/// it makes the receiver's `struct stat` the argument's, an uninitialized
/// one included, after `rb_obj_init_copy`'s checks.
#[test]
fn file_stat_initialize_copy() {
    run_test_once(
        r##"
        res = []
        root = File.stat("/")
        s = File::Stat.allocate
        res << s.send(:initialize_copy, root).equal?(s) << s.directory? << (s.ino == root.ino) << (s == root)
        res << (s.atime == root.atime) << (s.inspect == root.inspect)
        # An uninitialized original makes the receiver uninitialized.
        s.send(:initialize_copy, File::Stat.allocate)
        res << s.inspect << (s.mode rescue [$!.class, $!.message])
        # The receiver itself: nothing is checked, frozen or not.
        res << root.send(:initialize_copy, root).equal?(root)
        f = File.stat("/").freeze
        res << f.send(:initialize_copy, f).equal?(f)
        # A frozen receiver is shown by its `inspect`.
        e = (f.send(:initialize_copy, root) rescue $!)
        res << e.class << (e.message == "can't modify frozen File::Stat: #{f.inspect}") << e.receiver.equal?(f)
        res << (root.send(:initialize_copy, 1) rescue [$!.class, $!.message])
        res << (root.send(:initialize_copy) rescue [$!.class, $!.message])
        res << File::Stat.instance_method(:initialize_copy).owner << File::Stat.instance_method(:initialize_copy).arity
        res << File::Stat.private_instance_methods(false).sort
        # `dup` and `clone` are what they were.
        d = root.dup
        res << (d == root) << (d.ino == root.ino) << d.equal?(root) << f.clone.frozen? << f.dup.frozen?
        res << File::Stat.allocate.dup.inspect
        res
        "##,
    );
}

/// `MatchData#initialize_copy` is `match_init_copy`: the receiver becomes
/// the match the argument is.
#[test]
fn match_data_initialize_copy() {
    run_test_once(
        r##"
        res = []
        m = /b(c)/.match("abcd")
        res << m.send(:initialize_copy, /x/.match("x")).equal?(m) << m.to_a << m.string << m.regexp.source
        o = /(?<x>a)(b)?/.match("zab")
        n = /q/.match("q")
        n.send(:initialize_copy, o)
        res << n.to_a << n.names << n.pre_match << n.post_match << n.regexp.source << n.string
        res << n.begin(0) << n.end(:x) << (n == o) << n[:x] << n.named_captures << n.equal?(o)
        # A multibyte subject, into a match that has not been asked for
        # a character offset yet (CRuby leaves the offsets such a match
        # has cached in place when the original has none).
        u = /い(う)/.match("あいうえ")
        k = /q/.match("q")
        k.send(:initialize_copy, u)
        res << k.offset(1) << k.byteoffset(1) << k.pre_match
        res << m.send(:initialize_copy, m).equal?(m)
        f = /a/.match("a").freeze
        res << f.send(:initialize_copy, f).equal?(f)
        res << (f.send(:initialize_copy, o) rescue [$!.class, $!.message])
        res << (m.send(:initialize_copy, 1) rescue [$!.class, $!.message])
        res << (m.send(:initialize_copy, "s") rescue [$!.class, $!.message])
        res << (m.send(:initialize_copy) rescue [$!.class, $!.message])
        res << MatchData.instance_method(:initialize_copy).owner << MatchData.private_instance_methods(false)
        d = o.dup
        res << (d == o) << d.equal?(o) << d.to_a << o.clone.frozen? << f.clone.frozen? << f.dup.frozen?
        # The match a `gsub` block is handed can be copied into another.
        seen = []
        "abab".gsub(/a(b)/) { k = /z/.match("z"); k.send(:initialize_copy, $~); seen << k.to_a << k.begin(0); "" }
        res << seen
        res
        "##,
    );
}

/// `MatchData.allocate` and `MatchData.new` are undefined on the
/// singleton class (`rb_undef_method`): a NoMethodError that names the
/// class as a class, for a subclass too, and no method to reflect on.
#[test]
fn match_data_allocate_and_new_are_undefined() {
    run_test_once(
        r##"
        res = []
        res << (MatchData.allocate rescue [$!.class, $!.message])
        res << (MatchData.new rescue [$!.class, $!.message])
        res << (MatchData.allocate(1) rescue [$!.class, $!.message])
        res << (MatchData.send(:allocate) rescue [$!.class, $!.message])
        res << (MatchData.new(1, 2) rescue [$!.class, $!.message])
        res << MatchData.respond_to?(:allocate) << MatchData.respond_to?(:new)
        res << (MatchData.method(:allocate) rescue [$!.class, $!.message])
        res << MatchData.singleton_class.instance_methods(false)
        c = Class.new(MatchData)
        res << (c.allocate rescue $!.class) << (c.new rescue $!.class)
        res
        "##,
    );
}

/// The allocator the Ruby `Class#new` calls is not listed among a
/// class's private methods; `new` and `allocate` on a class `Class.allocate`
/// made say that it is uninitialized; `Pathname::VERSION` is not frozen.
#[test]
fn core_api_leftovers() {
    run_test_once(
        r##"
        res = []
        res << Class.new.private_methods(false).sort << String.private_methods(false).sort
        res << Class.private_instance_methods(false).sort
        res << String.singleton_class.private_instance_methods(false).sort
        res << Class.private_instance_methods.include?(:__builtin_allocate__)
        res << Class.new.private_methods.include?(:__builtin_allocate__)
        res << (Class.allocate.new rescue [$!.class, $!.message])
        res << (Class.allocate.allocate rescue [$!.class, $!.message])
        res << (Class.allocate.new(1, 2) rescue [$!.class, $!.message])
        res << (Integer.allocate rescue [$!.class, $!.message])
        res << (Class.new.singleton_class.allocate rescue [$!.class, $!.message])
        require "pathname"
        res << Pathname::VERSION << Pathname::VERSION.frozen?
        res
        "##,
    );
}

/// `0.0 / 0.0` is `nan("")`, the NaN with the sign bit clear (CRuby's
/// `double_div`), where x86-64's `divsd` answers one with the bit set.
/// Every other quotient is the hardware's. In the interpreter and in
/// compiled code, with the operands in registers, in spilled slots and
/// written as literals.
///
/// Against a live CRuby: which NaN the hardware answers for `inf / inf`
/// is the machine's (sign bit set on x86-64, clear on aarch64).
#[test]
fn zero_by_zero_is_the_positive_nan() {
    run_test_live(
        r##"
        h = ->(x) { [x].pack("G").unpack1("H*") }
        def d(a, b) = a / b
        def dz(a) = a / 0.0
        def dnz(a) = a / -0.0
        def many(a, b, c, d, e, f, g, i)
          # More live Floats than there are registers for them.
          q = a / b; r = c / d; s = e / f; t = g / i
          u = b / a; v = d / c; w = f / e; x = i / g
          [q, r, s, t, u, v, w, x]
        end
        z = 0.0
        nan = Float::NAN
        inf = Float::INFINITY
        res = [0.0 / 0.0, z / z, -z / z, z / -z, z.fdiv(z), z.quo(z), 0.fdiv(0), inf / inf, -inf / inf, 0 / 0.0, 0.0 / 0, 0.quo(0.0), 0r.fdiv(0.0), 0.0.fdiv(0), 0.0.quo(0)]
        res += [d(0.0, 0.0), d(-0.0, 0.0), d(0.0, -0.0), d(-0.0, -0.0), d(1.0, 0.0), d(-1.0, 0.0), d(1.0, -0.0)]
        res += [d(nan, 0.0), d(-nan, 0.0), d(0.0, nan), d(0.0, -nan), d(nan, -nan), d(-nan, nan), d(inf, inf), d(3.0, 2.0)]
        res += [d(0, 0.0), d(0.0, 0), d(0.0, 5.0), d(-0.0, 5.0), d(inf, 0.0), d(-inf, -0.0)]
        res += [dz(0.0), dz(-0.0), dz(1.0), dz(-1.0), dz(nan), dz(-nan), dz(inf)]
        # (Not `nan / -0.0`: CRuby computes it as `nan * -1.0 * HUGE_VAL`,
        # whose sign is the C compiler's choice.)
        res += [dnz(0.0), dnz(-0.0), dnz(2.0), dnz(-2.0)]
        res += many(0.0, 0.0, -0.0, 0.0, 1.0, 0.0, 3.0, 4.0)
        res += many(0.0, -0.0, nan, 0.0, 0.0, -nan, inf, inf)
        i = 0
        acc = []
        while i < 4
          x = [0.0, -0.0, 1.5, nan][i]
          y = [0.0, 0.0, 0.0, 0.0][i]
          acc << x / y << y / x
          i += 1
        end
        (res + acc).map(&h)
        "##,
    );
}

/// A stream opened for writing too has no external encoding of its own
/// (`external_encoding` is nil), and what it reads is tagged with
/// `Encoding.default_external` as it is at the read.
#[test]
fn read_write_stream_reads_in_default_external() {
    run_test_once(
        r##"
        verbose, $VERBOSE = $VERBOSE, nil
        saved = Encoding.default_external
        path = "/tmp/monoruby_rw_read_enc_#{Process.pid}"
        res = []
        begin
          File.binwrite(path, "ab\ncd\nef\n")
          ["US-ASCII", "EUC-JP", "UTF-8"].each do |name|
            Encoding.default_external = name
            f = File.open(path, "r+")
            res << f.external_encoding.inspect << f.internal_encoding.inspect
            res << f.gets.encoding.name << f.getc.encoding.name << f.readchar.encoding.name
            res << f.readline.encoding.name << f.read.encoding.name << f.read(0).encoding.name
            f.rewind
            res << f.readlines.map { |l| l.encoding.name } << f.each_line.to_a
            f.rewind
            res << f.each_char.first(2).map { |c| c.encoding.name } << f.read(2).encoding.name
            f.close
            io = IO.new(IO.sysopen(path, "r+"), "r+")
            res << io.external_encoding.inspect << io.read.encoding.name
            io.close
            f = File.open(path, "a+")
            f.rewind
            res << f.external_encoding.inspect << f.read.encoding.name
            f.close
          end
          # The default is read at each read, not at the open.
          Encoding.default_external = "EUC-JP"
          f = File.open(path, "r+")
          res << f.gets.encoding.name
          Encoding.default_external = "Shift_JIS"
          res << f.gets.encoding.name << f.external_encoding.inspect
          f.rewind
          f.ungetc(0x41)
          res << f.getc.encoding.name
          # An encoding set on the stream wins; set back to nil, the default again.
          f.set_encoding("ISO-8859-1")
          res << f.gets.encoding.name
          f.set_encoding(nil)
          res << f.external_encoding.inspect << f.read.encoding.name
          f.close
          File.open(path, "w+") do |w|
            w.write("xy\nz")
            w.rewind
            res << w.external_encoding.inspect << w.gets.encoding.name << w.read.encoding.name
          end
          # A read-only stream follows the default too, and says so.
          File.open(path) { |r| res << r.external_encoding.name << r.read.encoding.name }
        ensure
          Encoding.default_external = saved
          $VERBOSE = verbose
          File.delete(path) rescue nil
        end
        res
        "##,
    );
}
