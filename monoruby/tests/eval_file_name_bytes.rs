//! The file name given to an `eval` is that String, whatever its bytes are
//! (#3150): it was used as escaped text when they are not valid UTF-8.

use monoruby::tests::*;

const NAMES: &str = r##"
        class EfnName
          def initialize(s) = (@s = s)
          def to_str = @s
        end
        EUC = "\u3042".encode("EUC-JP")
        NAMES = [EUC, "\xFF/x".b, "\u3042", "\xFF", "\u00E9".encode("ISO-8859-1"), "x", EfnName.new(EUC)]
        def show(*list) = list.flatten.map { |s| s.is_a?(String) ? [s.b, s.encoding.to_s] : s }
        "##;

#[test]
fn file() {
    run_test_with_prelude(
        r##"
        NAMES.map do |f|
          show(
            eval("__FILE__", nil, f),
            binding.eval("__FILE__", f),
            Object.new.instance_eval("__FILE__", f),
            Object.class_eval("__FILE__", f),
            eval("__dir__", nil, f),
          )
        end
        "##,
        NAMES,
    );
}

/// The name an `eval` in such a source gets, and one that only looks like it.
#[test]
fn default_name() {
    run_test_with_prelude(
        r##"
        NAMES.map do |f|
          show(
            eval("eval('__FILE__')", nil, f),
            eval("binding.eval('__FILE__')", nil, f),
            eval("instance_eval('__FILE__')", nil, f),
            eval("Object.class_eval('__FILE__')", nil, f),
          )
        end + show(eval("__FILE__", nil, "(eval at z)"), eval("__FILE__", nil, "(eval at z)".b))
        "##,
        NAMES,
    );
}

#[test]
fn locations() {
    run_test_with_prelude(
        r##"
        NAMES.map do |f|
          l = eval("caller_locations(0, 1)[0]", nil, f, 7)
          m = eval("def efn = 1; Object.instance_method(:efn)", nil, f, 7)
          pr = eval("proc {}", nil, f, 7)
          show(
            l.path, l.absolute_path, l.to_s.encoding.to_s, l.to_s.b[/\A.*:7:/n], l.lineno,
            (eval("raise 'x'", nil, f, 7) rescue $@[0].b[/\A.*:7:/n]),
            pr.source_location, pr.inspect.encoding.to_s, pr.inspect.b.sub(/0x\h+/, ""),
            m.source_location, m.inspect,
          )
        end
        "##,
        NAMES,
    );
}

/// A method whose name does not go with the file's shows both.
#[test]
fn inspect_of_two_encodings() {
    run_test_with_prelude(
        r##"
        m = eval("def efn_\u3042 = 1; Object.instance_method(:efn_\u3042)", nil, EUC, 7)
        [m.inspect.encoding.to_s, m.inspect.start_with?("#<UnboundMethod: Object#efn_\u3042() ")]
        "##,
        NAMES,
    );
}

#[test]
fn syntax_error() {
    run_test_with_prelude(
        r##"
        NAMES.map do |f|
          ["1 +", "yield"].map do |code|
            eval(code, TOPLEVEL_BINDING, f, 7)
          rescue SyntaxError => e
            show(e.message.lines[0], e.path)
          end
        end
        "##,
        NAMES,
    );
}

/// `const_source_location` (#3157).
#[test]
fn constants() {
    run_test_with_prelude(
        r##"
        NAMES.map do |f|
          m = Module.new
          m.module_eval("K = 1", f, 3)
          m.module_eval("class C; end\nmodule D; end", f, -7)
          m.module_eval("const_set(:E, 1)", f, 9)
          m.module_eval("autoload :F, '/efn_nosuch'", f, 11)
          show(*%i[K C D E F].map { |c| m.const_source_location(c) })
        end + [show(Object.const_source_location(:String))]
        "##,
        NAMES,
    );
}

#[test]
fn redefined_constant() {
    run_test_with_prelude(
        r##"
        [["efn1.rb", 1], ["efn2.rb", -3]].map do |f, l|
          m = Module.new
          saved, $stderr = $stderr, Object.new.tap { |o| def o.write(s) = (@s ||= +"") << s; def o.s = @s }
          m.module_eval("K = 1", f, l)
          m.module_eval("K = 2", f, l + 1)
          out = $stderr.s
          $stderr = saved
          out.gsub(/#<Module:0x\h+>/, "M")
        end
        "##,
        NAMES,
    );
}
