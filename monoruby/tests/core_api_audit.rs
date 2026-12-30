//! Classes, methods and constants of the core (and a few of the standard
//! library) that a comparison of every module, method and constant of
//! CRuby 4.0.9 with monoruby's found missing or different: methods that
//! were not defined, ones with another signature or visibility, methods
//! CRuby does not have, and constants with another value or home.
extern crate monoruby;
use monoruby::tests::*;

/// `Complex.convert` / `Rational.convert`: the private class methods
/// `Kernel#Complex` and `Kernel#Rational` are in CRuby (`nucomp_s_convert`,
/// `nurat_s_convert`). No `exception:` keyword.
#[test]
fn complex_and_rational_convert() {
    run_test_once(
        r##"
        res = []
        res << Complex.send(:convert, 1, 2) << Complex.send(:convert, "1+2i") << Complex.send(:convert, 3)
        res << Rational.send(:convert, 1, 3) << Rational.send(:convert, "2/4") << Rational.send(:convert, 0.5)
        res << (Complex.convert(1) rescue $!.class) << (Rational.convert(1) rescue $!.class)
        res << (Complex.send(:convert, nil) rescue $!.class) << (Rational.send(:convert, "x") rescue $!.class)
        res << (Complex.send(:convert, 1, exception: false) rescue $!.class)
        res << Complex.private_methods(false).include?(:convert) << Rational.private_methods(false).include?(:convert)
        res
        "##,
    );
}

/// `GC.verify_compaction_references`, `GC.verify_internal_consistency`,
/// `GC::OPTS` and `GC::INTERNAL_CONSTANTS` exist; their values describe
/// monoruby's own heap, so only the shape is compared.
#[test]
fn gc_verification_methods_and_constants() {
    run_test_once(
        r##"
        res = []
        res << GC.verify_internal_consistency
        res << GC.verify_compaction_references.keys << GC.verify_compaction_references(toward: :empty).class
        res << (GC.verify_compaction_references(1) rescue $!.class)
        res << (GC.verify_compaction_references(foo: 1) rescue $!.message)
        res << GC::OPTS.class << GC::OPTS.include?("USE_RGENGC") << GC::OPTS.all? { |s| s.is_a?(String) }
        res << GC::INTERNAL_CONSTANTS.keys << GC::INTERNAL_CONSTANTS.frozen?
        res << GC::INTERNAL_CONSTANTS.values_at(:DEBUG, :RVALUE_OLD_AGE)
        res << GC::INTERNAL_CONSTANTS.except(:DEBUG).values.all? { |v| v.is_a?(Integer) }
        res
        "##,
    );
}

/// `Ruby::Box` as CRuby has it when `RUBY_BOX` is not set: the class, its
/// `Loader` and `Entry`, `enabled?` false, `new` raising. `Method#box` is
/// nil then. `UnicodeNormalize` is the empty namespace CRuby makes at
/// start.
#[test]
fn ruby_box_is_there_and_disabled() {
    run_test_once(
        r##"
        res = []
        res << Ruby::Box.class << Ruby::Box.superclass << Ruby::Box.enabled? << Ruby::Box.current
        res << (Ruby::Box.new rescue [$!.class, $!.message])
        res << (Ruby::Box.allocate rescue $!.class)
        res << Ruby::Box::Loader.class << Ruby::Box::Entry.class << Ruby::Box::Entry.superclass
        res << Ruby::Box.instance_methods(false).sort
        res << Ruby::Box::Loader.singleton_methods.sort << Ruby::Box::Loader.private_instance_methods(false).sort
        res << Ruby::Box::Loader.require("set")
        res << 1.method(:+).box << Method.instance_method(:box).arity
        res << Ruby.constants.include?(:Box)
        res << [defined?(UnicodeNormalize), UnicodeNormalize.class, UnicodeNormalize.constants, UnicodeNormalize.singleton_methods]
        res
        "##,
    );
}

/// `Random#state` / `#left` and `Random.state` / `.left` (all private):
/// the Mersenne Twister's state as one Integer and the count of words
/// left in it, as `rand_mt_state` / `rand_mt_left` answer.
#[test]
fn random_state_and_left() {
    run_test_once(
        r##"
        res = []
        r = Random.new(42)
        res << r.send(:state) % 1_000_000_007 << r.send(:state).bit_length << r.send(:left)
        r.rand
        res << r.send(:state) % 1_000_000_007 << r.send(:left)
        700.times { r.rand(100) }
        res << r.send(:state) % 1_000_000_007 << r.send(:left)
        res << (r.state rescue $!.class) << (r.left rescue $!.class)
        res << (Random.state rescue $!.class) << (Random.left rescue $!.class)
        res << Random.send(:state).class << Random.send(:left).class
        d = Marshal.load(Marshal.dump(r))
        res << (d.send(:state) == r.send(:state)) << (d.send(:left) == r.send(:left)) << (d.rand == r.rand)
        res << r.dup.send(:left) << (Random.new(42).send(:state) == Random.new(43).send(:state))
        res
        "##,
    );
}

/// A resource limit is an unsigned `rlim_t`: `Process::RLIM_INFINITY` is
/// positive, and `setrlimit` takes it back, as an Integer or by name
/// (`:INFINITY`, `"SAVED_MAX"`). Live: the limits are the machine's.
#[test]
fn rlimit_values_are_unsigned() {
    run_test_once_live(
        r##"
        res = []
        res << (Process::RLIM_INFINITY > 0)
        res << (Process::RLIM_SAVED_MAX > 0) << (Process::RLIM_SAVED_CUR > 0)
        res << Process.getrlimit(:NOFILE).all? { |v| v.is_a?(Integer) && v >= 0 }
        cur, max = Process.getrlimit(:NOFILE)
        res << (Process.setrlimit(:NOFILE, cur, max) rescue $!.class) << (Process.getrlimit(:NOFILE) == [cur, max])
        res << (Process.setrlimit(:NOFILE, :BOGUS) rescue [$!.class, $!.message])
        res << (Process.setrlimit(:NOFILE, "bogus") rescue [$!.class, $!.message])
        res << (Process.setrlimit(:NOFILE, nil) rescue [$!.class, $!.message])
        res << (Process.setrlimit(:NOFILE, cur, Object.new) rescue [$!.class, $!.message])
        res << (Process.setrlimit(:NOFILE, 2**70) rescue $!.class)
        c = Process.getrlimit(:CORE)
        if c[1] == Process::RLIM_INFINITY
          res << (Process.setrlimit(:CORE, c[0], :INFINITY) rescue $!.class)
          res << (Process.setrlimit(:CORE, c[0], "INFINITY") rescue $!.class)
          res << (Process.setrlimit(:CORE, c[0], Process::RLIM_INFINITY) rescue $!.class)
          res << (Process.setrlimit(:CORE, c[0], "SAVED_MAX") rescue $!.class)
        end
        res << (Process.getrlimit(:CORE) == c)
        res
        "##,
    );
}

/// `IO::Buffer#hexdump(offset = 0, length = size - offset, width = 16)`.
#[test]
fn io_buffer_hexdump_takes_offset_length_width() {
    run_test_once(
        r##"
        res = []
        b = IO::Buffer.for("The quick brown fox jumps over the lazy dog")
        res << b.hexdump << b.hexdump(4) << b.hexdump(4, 10) << b.hexdump(0, 20, 8) << b.hexdump(40, 3, 4)
        res << b.hexdump(0, 0) << b.hexdump(43)
        res << (b.hexdump(44) rescue [$!.class, $!.message])
        res << (b.hexdump(0, 44) rescue [$!.class, $!.message])
        res << (b.hexdump(-1) rescue [$!.class, $!.message])
        res << (b.hexdump(0, -1) rescue [$!.class, $!.message])
        res << (b.hexdump(0, 4, 0) rescue [$!.class, $!.message])
        res << (b.hexdump(0, 4, -3) rescue [$!.class, $!.message])
        res << (b.hexdump("a") rescue [$!.class, $!.message])
        res << (b.hexdump(1, 2, 3, 4) rescue [$!.class, $!.message])
        res << b.hexdump(nil, nil, nil) rescue res << [$!.class, $!.message]
        res << IO::Buffer.new(0).hexdump
        res << IO::Buffer.instance_method(:hexdump).arity
        res
        "##,
    );
}

/// `Thread.each_caller_location` takes what `caller_locations` takes:
/// a start, a start and a length, or a Range.
#[test]
fn each_caller_location_takes_start_and_length() {
    run_test_once(
        r##"
        def ecl_a(*args) = ecl_b(*args)
        def ecl_b(*args) = ecl_c(*args)
        def ecl_c(*args)
          r = []
          Thread.each_caller_location(*args) { |l| r << l.label }
          r.grep(/ecl_/)
        end
        def ecl_nb(*args) = (Thread.each_caller_location(*args) rescue [$!.class, $!.message])
        res = []
        res << ecl_a << ecl_a(0) << ecl_a(1) << ecl_a(2) << ecl_a(3) << ecl_a(1, 1) << ecl_a(0, 0) << ecl_a(0, 2)
        res << ecl_a(0..1) << ecl_a(1..) << ecl_a(2..2) << ecl_a(100) << ecl_a(1.9)
        res << (ecl_a(-1) rescue [$!.class, $!.message])
        res << (ecl_a(1, -1) rescue [$!.class, $!.message])
        res << (ecl_a("a") rescue [$!.class, $!.message])
        res << ecl_nb << ecl_nb(0) << ecl_nb(1000) << ecl_nb(0, 0) << ecl_nb(-1)
        res << (ecl_a(1, foo: 1) rescue [$!.class, $!.message]) << (ecl_a(a: 1, b: 2) rescue [$!.class, $!.message])
        res << [Thread.each_caller_location { }]
        res << Thread.method(:each_caller_location).arity
        res
        "##,
    );
}

/// `Module.new` takes no argument, `subclasses` is `Class`'s and not
/// `Module`'s, `Refinement#import_methods` is private.
#[test]
fn module_new_arity_and_class_subclasses() {
    run_test_once(
        r##"
        class McA; end
        class McB < McA; end
        res = []
        res << (Module.new(1) rescue [$!.class, $!.message])
        res << Module.new.respond_to?(:subclasses) << Class.new.respond_to?(:subclasses)
        res << (Module.new.subclasses rescue $!.class) << (Comparable.subclasses rescue $!.class)
        res << McA.subclasses << McB.subclasses
        res << Class.instance_method(:subclasses).owner << Module.instance_methods(false).include?(:subclasses)
        res << Refinement.private_instance_methods(false).include?(:import_methods)
        res << Refinement.public_instance_methods(false).include?(:import_methods)
        res << Module.new { def initialize_arg = 1 }.instance_methods
        res << Module.private_instance_methods(false).include?(:initialize)
        res
        "##,
    );
}

/// `Numeric#<=>` is Numeric's own (0 for the same object, else nil).
/// `Numeric#to_r` and `Rational#gcd` / `#lcm` are not defined: a Numeric
/// subclass without `to_r` raises NoMethodError, it used to recurse to a
/// SystemStackError.
#[test]
fn numeric_cmp_and_no_to_r() {
    run_test_once(
        r##"
        class NcNum < Numeric; end
        res = []
        a = NcNum.new
        res << (a <=> a) << (a <=> NcNum.new) << (a <=> 1) << (a <=> nil)
        res << Numeric.instance_method(:<=>).owner << Numeric.instance_method(:<=>).arity
        res << (a.to_r rescue [$!.class, $!.message])
        res << Numeric.method_defined?(:to_r) << a.respond_to?(:to_r)
        res << (a.rationalize rescue $!.class)
        res << Rational(1, 2).respond_to?(:gcd) << Rational(1, 2).respond_to?(:lcm)
        res << (Rational(4, 1).gcd(2) rescue $!.class) << 4.gcd(6) << 4.lcm(6)
        res << 3.to_r << 1.5.to_r << (1 <=> 2) << (1.0 <=> "a") << (Rational(1, 2) <=> 0.5)
        res
        "##,
    );
}

/// `SystemCallError.===` compares `errno`s (`syserr_eqq`): a subclass with
/// the same `Errno` matches, so does any object answering `errno`, and
/// `SystemCallError` itself matches every SystemCallError. `rescue` goes
/// through it.
#[test]
fn system_call_error_case_equality() {
    run_test_once(
        r##"
        class ScE2 < SystemCallError; Errno = 2; end
        class ScE2b < ScE2; end
        class ScDuck; def initialize(n) = @n = n; def errno = @n; end
        res = []
        res << (SystemCallError === 1) << (SystemCallError === StandardError.new) << (SystemCallError === Errno::ENOENT.new)
        res << (Errno::ENOENT === Errno::ENOENT.new) << (Errno::ENOENT === Errno::EACCES.new)
        res << (Errno::ENOENT === SystemCallError.new("x", 2)) << (Errno::ENOENT === SystemCallError.new("x"))
        res << (Errno::EAGAIN === Errno::EWOULDBLOCK.new) << (Errno::EWOULDBLOCK === Errno::EAGAIN.new)
        res << (ScE2 === Errno::ENOENT.new) << (Errno::ENOENT === ScE2.new("x")) << (ScE2 === ScE2b.new("x"))
        res << (ScE2 === ScDuck.new(2)) << (ScE2 === ScDuck.new(3)) << (SystemCallError === ScDuck.new(2))
        res << (Errno::ENOENT === ScDuck.new(2)) << (Errno::ENOENT === Object.new) << (Errno::ENOENT === nil)
        res << (begin; raise ScE2, "x"; rescue Errno::ENOENT => e; e.class; end)
        res << (begin; File.read("/nonexistent/syserr"); rescue ScE2 => e; e.class; end)
        res << (begin; raise Errno::EACCES; rescue ScE2; 1; rescue SystemCallError; 2; end)
        res << SystemCallError.method(:===).owner.inspect << Errno::ENOENT.method(:===).arity
        res
        "##,
    );
}

/// `ARGF.to_write_io` exists and `ARGF.lines` (removed in Ruby 3.0) does
/// not. `$-W` reads the warning level off `$VERBOSE` and is read-only;
/// `$-i` is ARGF's in-place mode.
#[test]
fn argf_to_write_io_and_option_gvars() {
    run_test_once(
        r##"
        res = []
        res << ARGF.respond_to?(:lines) << ARGF.respond_to?(:to_write_io) << ARGF.respond_to?(:each_line)
        res << (ARGF.to_write_io rescue [$!.class, $!.message])
        v = $VERBOSE
        res << [nil, false, true].map { |x| $VERBOSE = x; $-W }
        $VERBOSE = v
        res << (eval("$-W = 1") rescue [$!.class, $!.message])
        res << $-i << ARGF.inplace_mode
        $-i = ".bak"
        res << $-i << ARGF.inplace_mode
        ARGF.inplace_mode = ".orig"
        res << $-i
        $-i = false
        res << $-i << ARGF.inplace_mode
        $-i = nil
        res << $-i
        res << (($-i = 1) rescue [$!.class, $!.message])
        $-i = nil
        res << global_variables.include?(:$-W) << global_variables.include?(:$-i)
        res
        "##,
    );
}

/// `global_variables` lists `$1`..`$n` for the groups of the last match,
/// and nothing of the interpreter's own (`Encoding.default_external`'s
/// store was `$DEFAULT_EXTERNAL`).
#[test]
fn global_variables_lists_the_matched_groups() {
    run_test_once(
        r##"
        res = []
        nth = -> { global_variables.grep(/\A\$\d+\z/) }
        res << nth.call
        "abc" =~ /(a)(x)?(c)/
        res << global_variables.grep(/\A\$\d+\z/)
        "abc" =~ /b/
        res << global_variables.grep(/\A\$\d+\z/)
        "abcdefghijkl" =~ /(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)(k)(l)/
        res << global_variables.grep(/\A\$\d+\z/)
        "x" =~ /y/
        res << global_variables.grep(/\A\$\d+\z/)
        res << nth.call
        res << global_variables.grep(/DEFAULT_|default_/)
        res << [Encoding.default_external.class, Encoding.default_internal]
        i = Encoding.default_internal
        Encoding.default_internal = "UTF-8"
        res << Encoding.default_internal.name << Encoding.find("internal").name
        Encoding.default_internal = i
        res << Encoding.find("external").class << Encoding.method(:default_internal).arity
        res << (global_variables - global_variables.grep(/\A\$/))
        res
        "##,
    );
}

/// The `RUBY_*` strings and File's separators are US-ASCII. The open(2)
/// flags are File::Constants' alone: `File.constants(false)` and
/// `IO.constants(false)` list none of them, and `IO.ancestors` is CRuby's.
#[test]
fn core_string_constants_and_file_constants() {
    run_test_once(
        r##"
        res = []
        res << [RUBY_VERSION, RUBY_PLATFORM, RUBY_ENGINE, RUBY_ENGINE_VERSION, RUBY_RELEASE_DATE, RUBY_COPYRIGHT, RUBY_DESCRIPTION].map { |s| [s.encoding.name, s.frozen?] }.uniq
        res << [File::SEPARATOR, File::Separator, File::PATH_SEPARATOR, File::NULL].map { |s| [s, s.encoding.name, s.frozen?] }
        res << File::SEPARATOR.equal?(File::Separator) << File::ALT_SEPARATOR
        res << File.constants(false).sort
        res << IO.constants(false).grep(/\A(RDONLY|WRONLY|RDWR|APPEND|CREAT|EXCL|TRUNC|NOCTTY|NONBLOCK|SYNC|DSYNC|NOFOLLOW|LOCK_|FNM_|NULL)/)
        res << %i[RDONLY WRONLY RDWR APPEND CREAT EXCL TRUNC NOCTTY NONBLOCK SYNC DSYNC NOFOLLOW LOCK_SH LOCK_EX LOCK_NB LOCK_UN FNM_PATHNAME NULL BINARY SHARE_DELETE].map { |c| File::Constants.const_defined?(c, false) }.uniq
        res << [File::RDONLY, File::WRONLY, File::RDWR, IO::RDONLY, File::Stat.const_defined?(:RDONLY)]
        res << (File::WRONLY | File::CREAT | File::TRUNC == IO::WRONLY | IO::CREAT | IO::TRUNC)
        res << File.ancestors.first(4) << IO.ancestors.first(3)
        res << IO.include?(File::Constants) << File::Constants.constants.grep(/\A[A-Z]+\z/).all? { |c| File.const_get(c).equal?(IO.const_get(c)) }
        res
        "##,
    );
}

/// strscan's private `scan_base10_integer` / `scan_base16_integer` (what
/// `scan_integer` is made of) and the deprecated top-level `ScanError`.
#[test]
fn strscan_integer_scanners_and_scan_error() {
    run_test_once(
        r##"
        require "strscan"
        res = []
        s = StringScanner.new("123abc -45 ff 0x1F zz")
        res << s.send(:scan_base10_integer) << s.pos << s.send(:scan_base10_integer) << s.pos
        s.scan(/abc /)
        res << s.send(:scan_base10_integer) << s.matched << s.pos
        s.scan(/ /)
        res << s.send(:scan_base16_integer) << s.pos
        s.scan(/ /)
        res << s.send(:scan_base16_integer) << s.pos
        s.scan(/ /)
        res << s.send(:scan_base16_integer) << s.send(:scan_base10_integer) << s.pos
        res << (s.scan_base10_integer rescue $!.class) << (s.scan_base16_integer rescue $!.class)
        res << StringScanner.new("+12_3").scan_integer << StringScanner.new("-0xfg").scan_integer(base: 16)
        res << (StringScanner.new("1").scan_integer(base: 8) rescue [$!.class, $!.message])
        v, $VERBOSE = $VERBOSE, nil
        res << Object.const_defined?(:ScanError) << ScanError.equal?(StringScanner::Error)
        $VERBOSE = v
        res
        "##,
    );
}

/// `IO::ConsoleMode::VERSION`.
#[test]
fn io_console_mode_version() {
    run_test_once(
        r##"
        require "io/console"
        [IO::ConsoleMode::VERSION.class, IO::ConsoleMode::VERSION.frozen?, IO::ConsoleMode::VERSION.match?(/\A\d+\.\d+\.\d+\z/)]
        "##,
    );
}

/// `Ripper.dedent_string`, `Ripper.slice`, `Ripper.token_match` and the
/// parser trace switches.
#[test]
fn ripper_dedent_string_and_token_patterns() {
    run_test_once(
        r##"
        require "ripper"
        res = []
        a = "  a\n   b"
        res << Ripper.dedent_string(a, 2) << a
        s = "\t  x"; res << Ripper.dedent_string(s, 9) << s
        s = " \tx"; res << Ripper.dedent_string(s, 4) << s
        s = "        x"; res << Ripper.dedent_string(s, 3) << s
        res << Ripper.dedent_string(+"  x", 0) << Ripper.dedent_string(+"", 4)
        res << (Ripper.dedent_string("    x".freeze, 2) rescue $!.class)
        res << (Ripper.dedent_string(:a, 1) rescue [$!.class, $!.message])
        res << (Ripper.dedent_string(+"a", "1") rescue [$!.class, $!.message])
        res << Ripper.slice("def m(a) nil end", "ident") << Ripper.slice("def m(a) nil end", "[ident lparen rparen]+")
        res << Ripper.slice("1 + 2", "ident") << Ripper.slice("1 + 2", "int sp op")
        m = Ripper.token_match("a = 1", "ident sp op")
        res << m.string << m.string(0) << Ripper.token_match("a = 1", "kw")
        res << (Ripper::TokenPattern.compile("%") rescue $!.class.name.split("::").last)
        res << Ripper.respond_to?(:token_match) << Ripper.respond_to?(:slice) << Ripper.respond_to?(:dedent_string)
        r = Ripper.new("1")
        res << r.yydebug << (r.yydebug = true) << r.yydebug << r.respond_to?(:debug_output) << r.respond_to?(:debug_output=)
        res
        "##,
    );
}

/// `Ractor._require` and the private `Ractor._activated`.
#[test]
fn ractor_require_hooks() {
    run_test_once(
        r##"
        res = []
        res << Ractor.respond_to?(:_require) << Ractor.private_methods(false).include?(:_activated)
        res << Ractor.method(:_require).arity << (Ractor._activated rescue $!.class)
        res
        "##,
    );
}

/// Constants defined in `builtins/*.rb` rather than by the core:
/// `Complex::I`, `IO::READABLE` and its relatives, IO::Buffer's flags and
/// byte orders, Encoding::Converter's flags, and the `Ruby` module's
/// names for the `RUBY_*` constants (the same objects). The core's own
/// numbers for the IO::Buffer and Converter flags are the same ones: a
/// buffer and a converter made with them behave as CRuby's. Float's and
/// Math's constants are the core's; their bits are compared too.
#[test]
fn constants_defined_in_ruby() {
    run_test_once(
        r##"
        res = []
        bits = ->(f) { [f].pack("G").unpack1("H*") }
        res << %i[RADIX MANT_DIG DIG MIN_EXP MAX_EXP MIN_10_EXP MAX_10_EXP].map { |c| Float.const_get(c) }
        res << %i[MIN MAX EPSILON INFINITY NAN].map { |c| bits[Float.const_get(c)] }
        res << [bits[Math::PI], bits[Math::E], Math.constants.sort, Float.constants.sort]
        res << [Complex::I, Complex::I.real.class, Complex::I.imaginary.class, Complex::I.frozen?, Complex::I * Complex::I]
        res << [IO::READABLE, IO::PRIORITY, IO::WRITABLE]
        res << %i[EXTERNAL INTERNAL MAPPED SHARED LOCKED PRIVATE READONLY LITTLE_ENDIAN BIG_ENDIAN NETWORK_ENDIAN DEFAULT_SIZE].map { |c| IO::Buffer.const_get(c) }
        res << [IO::Buffer::HOST_ENDIAN == ([1].pack("s") == [1].pack("v") ? IO::Buffer::LITTLE_ENDIAN : IO::Buffer::BIG_ENDIAN), IO::Buffer::PAGE_SIZE > 0]
        b = IO::Buffer.new(8)
        res << [b.internal?, b.external?, b.mapped?, b.locked?, b.readonly?, IO::Buffer.for("ab".freeze).readonly?]
        res << Encoding::Converter.constants.sort.map { |c| [c, Encoding::Converter.const_get(c)] }.select { |_, v| v.is_a?(Integer) }
        ec = Encoding::Converter.new("UTF-8", "ISO-8859-1", Encoding::Converter::UNDEF_REPLACE | Encoding::Converter::XML_TEXT_DECORATOR)
        res << ec.convert("a<b\u3042")
        res << Ruby.constants.sort.reject { |c| c == :Box }
        res << %i[VERSION PATCHLEVEL DESCRIPTION ENGINE ENGINE_VERSION PLATFORM COPYRIGHT RELEASE_DATE REVISION].map { |c| Ruby.const_get(c).equal?(Object.const_get(:"RUBY_#{c}")) }
        res
        "##,
    );
}

/// The Ruby-defined ones again, warm: `SystemCallError.===` through
/// `rescue`, `Numeric#<=>`, `Thread.each_caller_location`.
#[test]
fn ruby_defined_methods_warm() {
    run_test_with_prelude(
        r##"
        res = []
        res << (ScW2 === ScW2.new("x")) << (ScW2 === Errno::ENOENT.new) << (Errno::ENOENT === ScWDuck.new)
        res << (Errno::EACCES === ScW2.new("x")) << (SystemCallError === ScWDuck.new) << (ScW2 === 1)
        res << sc_w_rescue { raise ScW2, "x" } << sc_w_rescue { raise Errno::EACCES } << sc_w_rescue { 3 }
        a = ScWNum.new
        res << (a <=> a) << (a <=> 1) << (a <=> ScWNum.new)
        res << sc_w_outer << sc_w_outer(0, 1) << sc_w_outer(1..1)
        res
        "##,
        r##"
        class ScW2 < SystemCallError; Errno = 2; end
        class ScWDuck; def errno = 2; end
        class ScWNum < Numeric; end
        def sc_w_rescue
          yield
        rescue Errno::ENOENT => e
          e.class
        rescue SystemCallError
          :other
        end
        def sc_w_outer(*args) = sc_w_inner(*args)
        def sc_w_inner(*args)
          r = []
          Thread.each_caller_location(*args) { |l| r << l.label }
          r.grep(/sc_w_/)
        end
        "##,
    );
}

/// No constant `FatalError`, `Fiddle` or `Prism` at start (#3283): the
/// first is the class of monoruby's internal error, bound to no constant
/// as CRuby's `fatal` is; the other two are libraries that are not loaded
/// yet. A program is free to define a `FatalError` of its own.
#[test]
fn no_toplevel_constants_of_monoruby_s_own() {
    run_test_once(
        r##"
        res = []
        res << defined?(FatalError) << defined?(Fiddle) << defined?(Prism)
        res << %i[FatalError Fiddle Prism].map { |c| Object.const_defined?(c) }
        res << (Object.constants & %i[FatalError Fiddle Prism])
        class FatalError < StandardError; end
        res << (begin; raise FatalError, "x"; rescue => e; [e.class.name, e.message, FatalError.superclass.name]; end)
        res
        "##,
    );
}

/// `Fiddle` and `Prism` come with their libraries, natives included. The
/// reference Ruby runs without gems (fiddle is a bundled gem) and has
/// another prism, so this is monoruby's alone.
#[test]
fn fiddle_and_prism_are_defined_by_their_libraries() {
    run_test_no_result_check(
        r##"
        raise "Fiddle before require" if defined?(Fiddle)
        require "fiddle"
        raise "Fiddle" unless defined?(Fiddle) == "constant" && Fiddle::SIZEOF_VOIDP == 8
        ptr = Fiddle.malloc(8)
        Fiddle::Pointer.new(ptr)[0, 8] = "monoruby"
        raise "read" unless Fiddle::Pointer.new(ptr)[0, 8] == "monoruby"
        Fiddle.free(ptr)
        closure = Fiddle::Closure::BlockCaller.new(Fiddle::TYPE_INT, [Fiddle::TYPE_INT]) { |x| x + 1 }
        f = Fiddle::Function.new(closure, [Fiddle::TYPE_INT], Fiddle::TYPE_INT)
        raise "closure" unless f.call(41) == 42
        raise "not a module" unless (Kernel.__fiddle_setup(1) rescue $!.class) == TypeError

        raise "Prism before require" if defined?(Prism)
        require "prism"
        raise "Prism" unless defined?(Prism) == "constant" && Prism::AST_VERSION.is_a?(Integer)
        raise "parse" unless Prism.parse("1 + 2").success? && !Prism.parse("1 +").success?
        raise "not a module" unless (Kernel.__prism_setup(1) rescue $!.class) == TypeError
        "##,
    );
}

/// `clone` and `dup` are methods of Proc, Method, UnboundMethod and
/// Binding themselves and take no argument (#3284).
#[test]
fn proc_method_binding_clone_and_dup_take_no_argument() {
    run_test_once(
        r##"
        res = []
        [proc {}, 1.method(:+), 1.method(:+).unbind, binding].each do |o|
          res << (o.clone(freeze: true) rescue $!.message) << (o.clone(1) rescue $!.message)
          res << (o.dup(1) rescue $!.message) << (o.dup(freeze: true) rescue $!.message)
          res << [o.clone.class.name, o.dup.class.name]
        end
        [Proc, Method, UnboundMethod, Binding].each do |c|
          %i[clone dup].each { |m| im = c.instance_method(m); res << [im.owner.name, im.arity, im.parameters] }
        end
        res
        "##,
    );
}

/// What the copies are: a `clone` carries the singleton class and the
/// frozen state, a `dup` neither, both run the copy hooks, and a Proc is
/// `==` to its copies whether or not it has a singleton class (#3284).
#[test]
fn proc_method_binding_copies() {
    run_test(
        r##"
        res = []
        pr = lambda { |x| x * 2 }
        def pr.foo = 1
        res << [pr.clone == pr, pr.dup == pr, pr == pr.clone, pr == pr.dup, pr.clone.eql?(pr), pr.dup.eql?(pr)]
        res << [pr.clone.singleton_methods, pr.dup.singleton_methods, pr.clone.foo, pr.clone.lambda?, pr.dup.call(3)]
        h = { pr => 1 }
        res << [h[pr.dup], h[pr.clone], pr.hash == pr.clone.hash]
        res << [pr == lambda { |x| x * 2 }, pr.clone == proc {}, pr == 1]
        res << [pr.clone.frozen?, pr.dup.freeze.clone.frozen?, pr.dup.freeze.dup.frozen?]

        sub = Class.new(Proc) do
          def initialize_clone(orig, **kw) = ($copies << [:clone, kw, orig.equal?($orig)]; super)
          def initialize_dup(orig) = ($copies << [:dup, orig.equal?($orig)]; super)
        end
        $copies = []
        $orig = sub.new { 1 }
        res << [$orig.clone.class == sub, $orig.dup.class == sub, $orig.dup == $orig, $orig == proc { 1 }]
        res << $copies

        m = 1.method(:+)
        res << [m.clone == m, m.dup == m, m.clone.call(2), m.dup.call(2), m.unbind.clone == m.unbind, m.unbind.dup.bind_call(1, 2)]
        def m.foo = 2
        res << [m.clone == m, m.clone.eql?(m), m.clone.singleton_methods, m.clone.foo, { m => 1 }[m.clone]]

        b = binding
        def b.foo = 4
        res << [b.clone.singleton_methods, b.dup.singleton_methods, b.clone == b, b.dup == b]
        res << [b.clone.local_variable_get(:h) == h, b.dup.local_variable_defined?(:m)]
        res
        "##,
    );
}
