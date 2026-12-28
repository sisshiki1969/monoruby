//! Warnings CRuby prints while a program runs and monoruby did not
//! (#3156): methods redefined, undefined or removed, and a `/n` regexp
//! matched against a String of another encoding.

use monoruby::tests::*;

const CAPTURE: &str = r##"
        require "stringio"
        # What evaluating `src` in a new class prints. `rw.rb:LINE` is
        # where the source is.
        def warned(verbose, src, target = Class.new)
          saved, $stderr, saved_verbose, $VERBOSE = $stderr, StringIO.new, $VERBOSE, verbose
          begin
            target.class_eval(src, "rw.rb", 1)
          rescue NameError => e
            $stderr.puts e.class
          end
          $stderr.string.lines(chomp: true)
        ensure
          $stderr, $VERBOSE = saved, saved_verbose
        end
        "##;

/// `$VERBOSE = true`: "method redefined", with the place of the old one.
#[test]
fn method_redefined() {
    run_test_with_prelude(
        r##"
        [
          "def a = 1\ndef a = 2",
          "def a = 1\nprivate def a = 2",
          "def a = 1\nprivate :a\ndef a = 2",
          "def self.a = 1\ndef self.a = 2",
          "def a = 1\ndefine_method(:a) { 1 }\ndefine_method(:a) {\n 2 }\ndef a = 3",
          "attr_accessor :a\nattr_accessor :a\ndef a = 1\nattr_reader :a",
          "def a = 1\ndef b = 2\nalias a b\nalias a b\nalias_method :b, :a",
          "def a = 1\ndef b = 2\nalias_method :b, :a",
          "def a = 1\ndef b = 1\ndefine_method(:a, instance_method(:b))",
          # Nothing is lost by these.
          "def a = 1\nalias b a\ndef a = 2",
          "def a = 1\nalias a a\ndef a = 2",
          "def a = 1\nalias_method :a, :a\ndef a = 2",
          "def a = 1\ndefine_method(:a, instance_method(:a))",
          "def a = 1\nundef a\ndef a = 2",
          "def a = 1\nremove_method :a\ndef a = 2",
          "private :to_s\ndef to_s = 1",
          "def to_s = 1",
          "def initialize = 1\ndef initialize = 2",
        ].map { |src| [true, false, nil].map { |v| warned(v, src) } }
        "##,
        CAPTURE,
    );
}

#[test]
fn method_redefined_elsewhere() {
    run_test_with_prelude(
        r##"
        o = Object.new
        [
          warned(true, "def a = 1\ndef a = 2", Module.new),
          warned(true, "def a = 1\ndef a = 2", o.singleton_class),
          warned(true, "Struct.new(:x) {\ndef x = 1\ndef to_a = 1 }"),
          warned(true, "O = Object.new\ndef O.x = 1\ndef O.x = 2"),
          warned(true, "def a = 1\nclass << self\n def a = 1\n def a = 2\nend"),
          warned(true, "def a = 1\nmodule_function :a\ndef a = 2", Module.new),
          warned(true, "def a = 1\nmodule_function :a\ndef a = 2\ndef a = 3\nmodule_function :a", Module.new),
          warned(true, "def self.a = 0\ndef a = 1\nmodule_function :a", Module.new),
          # A subclass's alias of the method.
          warned(true, "def a = 1\nClass.new(self) { alias b a }\ndef a = 2\ndef a = 3"),
        ]
        "##,
        CAPTURE,
    );
}

#[test]
fn builtin_redefined() {
    run_test_once(
        r##"
        require "stringio"
        saved, $stderr, $VERBOSE = $stderr, StringIO.new, true
        eval("class String; def swapcase = 1; end", nil, "rw.rb")
        eval("class Hash\n def fetch = 1\n def fetch = 2\n end", nil, "rw.rb")
        out = $stderr.string
        $stderr, $VERBOSE = saved, false
        out
        "##,
    );
}

/// The methods an object cannot do without, unless `$VERBOSE` is nil.
#[test]
fn vital_methods() {
    run_test_with_prelude(
        r##"
        [
          "def object_id = 1",
          "def __id__ = 1",
          "def __send__(*) = 1",
          "def send(*) = 1",
          "def self.object_id = 1",
          "define_method(:object_id) { 1 }",
          "define_method(:object_id, instance_method(:to_s))",
          "attr_reader :object_id",
          "alias object_id to_s",
          "\nalias_method :object_id, :to_s",
          "def x = 1\n\nalias object_id x",
          "def object_id = 1\ndef object_id = 2",
          "Struct.new(:object_id)",
          "undef object_id",
          "\nundef_method :__id__",
          "send(:undef_method, :initialize)\nmethod(:remove_method).call(:object_id)",
          "undef object_id\ndef object_id = 1",
          "undef initialize",
          "undef to_s",
          "remove_method :object_id",
          "def __send__ = 1\nremove_method :__send__",
          "def initialize = 1\n\nremove_method :initialize",
        ].flat_map { |src| [true, false, nil].map { |v| warned(v, src) } } + [
          warned(false, "def object_id = 1", Module.new),
          warned(false, "def object_id = 1", Class.new(BasicObject)),
          warned(false, "undef object_id", Class.new(BasicObject)),
        ]
        "##,
        CAPTURE,
    );
}

/// `alias` and `undef` in compiled code.
#[test]
fn vital_methods_compiled() {
    run_test_with_prelude(
        r##"
        src = "\n40.times do |i|\n  Class.new {\n    alias object_id to_s\n    undef __id__\n  }\nend"
        warned(false, src).tally
        "##,
        CAPTURE,
    );
}

#[test]
fn object_methods() {
    run_test_once(
        r##"
        require "stringio"
        saved, $stderr, $VERBOSE = $stderr, StringIO.new, false
        eval("class Object\n def initialize(*) = nil\n def respond_to_missing?(*) = false\n end", nil, "rw.rb")
        eval("class BasicObject\n def initialize(*) = nil\n end", nil, "rw.rb")
        out = $stderr.string
        $stderr = saved
        out
        "##,
    );
}

const BINARY: &str = r##"
        module RwLog
          LOG = []
          def warn(msg, category: nil) = msg.include?("historical") ? LOG << msg : super
        end
        Warning.singleton_class.prepend(RwLog)
        def logged(line = 1)
          RwLog::LOG.clear
          yield
          RwLog::LOG.map { |m| m.sub(/\A.*?:\d+: /, "FILE: ") }
        end
        SUBJECTS = {
          U: "あa", U7: "a", E: "\xA4\xA2a".dup.force_encoding("EUC-JP"),
          E7: "a".encode("EUC-JP"), B: "\xffa".b, B7: "a".b,
          A: "a".encode("US-ASCII"), S: "\x82\xa0".dup.force_encoding("Shift_JIS"),
        }
        "##;

/// Once per encoding the regexp meets.
#[test]
fn binary_regexp_sequences() {
    run_test_with_prelude(
        r##"
        %w[U,U U,E7,E U,B7,E U,E7,U E7,E U,A,U U,B,U U7,U U,U7,U B,U A,E7,E B7,E
           U,S,U U,A,E7,E E7,U7,U B,B7,U B,E7,E B,B U7,U7].map do |seq|
          re = Regexp.new("a", Regexp::NOENCODING)
          logged { seq.split(",").each { |k| re =~ SUBJECTS[k.to_sym] } }
        end
        "##,
        BINARY,
    );
}

#[test]
fn binary_regexp_methods() {
    run_test_with_prelude(
        r##"
        u = "éa"
        [
          ->(r) { r =~ u }, ->(r) { u =~ r }, ->(r) { r.match(u) }, ->(r) { u.match(r) },
          ->(r) { r.match?(u) }, ->(r) { u.match?(r) }, ->(r) { r === u },
          ->(r) { r =~ :éa }, ->(r) { u !~ r }, ->(r) { $_ = u; ~r },
          ->(r) { u[r] }, ->(r) { u[r, 0] }, ->(r) { u.slice(r) }, ->(r) { u.dup.slice!(r) },
          ->(r) { v = u.dup; v[r] = "b" }, ->(r) { u.index(r) }, ->(r) { u.rindex(r) },
          ->(r) { u.byteindex(r) }, ->(r) { u.byterindex(r) }, ->(r) { u.sub(r, "b") },
          ->(r) { u.sub(r) { "b" } }, ->(r) { u.gsub(r, "b") }, ->(r) { u.gsub(r) { "b" } },
          ->(r) { u.gsub(r, {}) }, ->(r) { u.scan(r) }, ->(r) { u.scan(r) { } },
          ->(r) { u.split(r) }, ->(r) { u.start_with?(r) }, ->(r) { u.partition(r) },
          ->(r) { u.rpartition(r) }, ->(r) { [u].grep(r) }, ->(r) { [u].any?(r) },
          ->(r) { case u when r then 1 end },
        ].map { |f| logged { f.(Regexp.new("a", Regexp::NOENCODING)) }.first }
        "##,
        BINARY,
    );
}

/// The warning can re-enter Ruby while the subject exists only as the
/// result of converting a Symbol or calling to_str. Each fresh /n regexp
/// warns on its first non-ASCII UTF-8 subject.
#[test]
fn binary_regexp_keeps_converted_subjects_alive() {
    run_test_once(
        r#"
        module Warning
          def self.warn(message, **)
            $calls << :warn if message.include?("historical")
            /nested/.match("nested")
            GC.start
          end
        end
        class Subject
          def initialize(list = nil) = @list = list
          def to_str = (@list&.clear; $calls << :to_str; "éa".dup)
          def label = :original
        end
        class Position
          def to_int = ($calls << :to_int; GC.start; 0)
        end
        def binary = Regexp.new("a", Regexp::NOENCODING)
        $calls = []
        s = Subject.new
        pos = Position.new
        results = [binary =~ :éa, binary === s, binary.match(s, pos)&.to_s,
                   binary.match?(:éa, pos), [s].grep(binary).size,
                   binary.match(nil, pos), binary.match?(nil, pos)]
        list = []
        list << Subject.new(list)
        results << list.grep(binary) { |item| item.label }
        [results, $calls]
        "#,
    );
}

/// The warning says where the match was called.
#[test]
fn binary_regexp_place() {
    run_test_with_prelude(
        r##"
        warned(false, "\n'é' =~ /a/n\n/a/n.match?('é')\n'é'.sub(/b/n) { 1 }") +
          warned(nil, "'é' =~ /a/n")
        "##,
        CAPTURE,
    );
}

/// The library that replaces a method of the core as it loads says nothing.
#[test]
fn libraries() {
    let script = r#"require "pp"; require "time"; gem "json"; pp Pathname("a")"#;
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .args(["-w", "-e", script])
        .output()
        .unwrap();
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "#<Pathname:a>\n");
}
