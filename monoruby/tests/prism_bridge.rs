extern crate monoruby;
use monoruby::tests::*;

// The Ruby-level `Prism` module (`gem/prism`: the prism 2.3.0 gem's Ruby
// half over `src/builtins/prism.rs`, which serializes with the libprism
// monoruby links) and the Ripper it provides (`Prism::Translation::Ripper`).
// Compare shared behavior with the CRuby oracle. It runs CRuby with
// `--disable=gems`, i.e. its *default* prism (1.8.2 on Ruby 4.0.9), so the
// comparisons stay to what has not changed between that and the vendored
// 2.3.0 (`Prism.lex_compat` gained `on_sp` tokens in between, and the
// serialization format changed, so `Prism.dump`'s size is not compared; the
// Ripper test covers lexing against CRuby's own Ripper instead).

#[test]
fn prism_parses_lexes_and_queries() {
    run_test_once(
        r##"
        require "prism"
        require "tmpdir"
        r = []
        res = Prism.parse("a = 1 + 2\nputs a # done")
        r << res.class.name << res.success? << res.value.class.name
        r << res.value.statements.body.map { |n| n.class.name }
        r << res.comments.map(&:slice) << res.value.location.start_line
        call = res.value.statements.body.last
        r << call.name << call.arguments.arguments.first.class.name << call.message_loc.slice
        r << Prism.lex("x = 1").value.map { |tok, _| [tok.type, tok.value] }
        r << Prism.parse_success?("def") << Prism.parse_failure?("def")
        r << Prism.parse("def").errors.map(&:message)
        r << Prism.parse("x = 1\nx.foo(2) { |y| y }", line: 10).value.statements.body.last.location.start_line
        r << [Prism::StringQuery.local?("foo"), Prism::StringQuery.local?("Foo"), Prism::StringQuery.constant?("Foo"), Prism::StringQuery.method_name?("foo?"), Prism::StringQuery.method_name?("1a")]
        r << Prism.parse_comments("# one\n1 # two\n=begin\nthree\n=end\n").map { |c| [c.class.name, c.slice] }
        r << Prism.dump("1")[0, 5]
        r << Prism.parse_lex("1 + 2").value.last.map { |tok, _| tok.type }
        r << Prism.parse("é = 1").value.statements.body.first.name
        r << Prism.parse("x", scopes: [[:x]]).value.statements.body.first.class.name
        r << Prism.parse("x").value.statements.body.first.class.name
        r << Prism.parse("foo 1, *a, k: 2, &b").value.statements.body.first.arguments.arguments.map { |n| n.class.name }
        r << Prism.parse("if x then 1 else 2 end").value.statements.body.first.class.name
        path = File.join(Dir.tmpdir, "monoruby_prism_bridge_#{$$}.rb")
        File.write(path, "class C\n  def m(x) = x * 2\nend\n")
        f = Prism.parse_file(path)
        r << f.value.statements.body.first.class.name << f.source.lines.size << Prism.parse_file_success?(path) << Prism.lex_file(path).value.size
        r << Prism.parse_file_comments(path).size
        File.delete(path)
        r << (begin; Prism.parse_file(Dir.tmpdir); rescue SystemCallError => e; e.class.name; end)
        r << (begin; Prism.parse_file(File.join(Dir.tmpdir, "no-such-file-#{$$}")); rescue SystemCallError => e; e.class.name; end)
        r
        "##,
    );
}

#[test]
fn prism_versioned_queries_and_options() {
    // The oracle's older prism lacks versioned string queries.
    let v = run_test_no_result_check(
        r##"
        require "prism"
        r = []
        r << Prism::StringQuery.new("foo").local?(version: "current")
        r << Prism::StringQuery.keyword?("end", version: "4.0")
        r << Prism::StringQuery.constant?("foo", version: "latest")
        r << %w[3.3 3.4 4.1].map { |v| Prism::StringQuery.method_name?("foo?", version: v) }
        r << (begin; Prism::StringQuery.local?("x", version: "9.9"); rescue ArgumentError => e; e.message; end)
        r << Prism.parse('"x"', frozen_string_literal: false).value.statements.body.first.mutable?
        r << Prism.parse('"x"', frozen_string_literal: true).value.statements.body.first.frozen?
        expected = [true, true, false, [true, true, true], "invalid version: 9.9", true, true]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "##,
    );
    assert_eq!(v.try_fixnum(), Some(7));
}

#[test]
fn prism_native_half_rejects_bad_arguments() {
    // The `Prism.__*` builtins are monoruby's own (CRuby has the C
    // extension instead), so this one is not oracle-checked: an unknown
    // serializer / query kind and a NUL in the encoding name are
    // ArgumentErrors, and the version is the linked library's.
    let v = run_test_no_result_check(
        r##"
        require "prism"
        r = []
        r << (begin; Prism.__serialize(9, "1", ""); rescue ArgumentError => e; e.message; end)
        r << (begin; Prism.__string_query(9, "x", "UTF-8"); rescue ArgumentError => e; e.message; end)
        r << (begin; Prism.__string_query(0, "x", "UTF\0-8"); rescue ArgumentError => e; e.message; end)
        r << (begin; Prism.__string_query(0, "x", "UTF-8", 99); rescue ArgumentError => e; e.message; end)
        r << (Prism.__version == Prism::VERSION)
        r << Prism.__parse_success?("1", "") << Prism.__parse_success?("def", "")
        r << Prism.__serialize(3, "# c\n", "").encoding.to_s
        expected = ["unknown serializer 9", "unknown query 9", "encoding name contains a NUL", "invalid version: 99", true, true, false, "ASCII-8BIT"]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "##,
    );
    assert_eq!(v.try_fixnum(), Some(8));
}

#[test]
fn prism_loader_reads_through_the_ruby_byte_reader() {
    // `Prism::Serialize::Loader` reads the serialized tree a byte at a
    // time. The gem gives it `::StringIO` on every engine but
    // TruffleRuby; on monoruby that is a C extension behind the C API
    // layer, so the stand-in for the gem's extension re-registers
    // `Prism::Serialize`'s autoload to `prism/serialize_reader`, which
    // swaps in a pure-Ruby reader. Monoruby's own arrangement, so not
    // oracle-checked — what the loader then builds is, by the tests
    // around this one.
    let v = run_test_no_result_check(
        r##"
        require "prism"
        r = []
        r << Prism.autoload?(:Serialize)
        res = Prism.parse("# c\nx = [1, 2.5, 3r, 4i, 10**30, :sym, 'str', /re/, \"é\"]\n")
        r << res.value.statements.body[0].value.elements.map { |n| n.class.name.sub("Prism::", "") }
        r << res.comments.size << res.value.statements.body[0].value.elements[1].value
        ser = Prism.send(:const_get, :Serialize)
        reader = ser.send(:const_get, :FastStringIO)
        r << reader.name << (ser.constants & [:FastStringIO, :ByteReader])
        io = reader.new("ab\xFFcdef".b)
        r << io.getbyte << io.getbyte << io.getbyte << io.pos << io.read(2) << io.eof?
        io.pos -= 1
        r << io.read(3) << io.eof? << io.getbyte << io.read(1)
        expected = [
          "prism/serialize_reader",
          %w[IntegerNode FloatNode RationalNode ImaginaryNode CallNode SymbolNode StringNode RegularExpressionNode StringNode],
          1, 2.5,
          "Prism::Serialize::ByteReader", [],
          97, 98, 255, 3, "cd", false,
          "def", true, nil, nil,
        ]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "##,
    );
    assert_eq!(v.try_fixnum(), Some(16));
}

#[test]
fn prism_visitors_and_translations_load() {
    // The pure-Ruby layers over the tree: a Visitor walk, the pattern
    // matcher, `Prism::Translation::Ripper` (§ below) and the node
    // inspector all run on the deserialized tree.
    run_test_once(
        r##"
        require "prism"
        r = []
        names = []
        visitor = Class.new(Prism::Visitor) do
          define_method(:visit_call_node) { |node| names << node.name; super(node) }
        end
        Prism.parse("foo(bar(1)); baz").value.accept(visitor.new)
        r << names
        r << Prism.parse("1 + 2").value.inspect.lines.size
        r << Prism::Pattern.new("CallNode[name: :foo]").scan(Prism.parse("foo; bar; foo").value).map { |n| n.location.start_offset }
        r << Prism.parse("x = 1").value.statements.body.first.child_nodes.map { |n| n&.class&.name }
        r
        "##,
    );
}

#[test]
fn ripper_is_prisms_translation() {
    // `require "ripper"` answers `Prism::Translation::Ripper`: the class
    // API, the event tables, S-expressions, tokens, and the `on_*`
    // subclass protocol Rails' render/annotation parsers rely on.
    run_test_once(
        r##"
        require "ripper"
        r = []
        r << Ripper.sexp("1 + a") << Ripper.sexp_raw("[1]") << Ripper.sexp("def m(x) = x")
        r << Ripper.sexp("foo(1, k: 2) { |y| y }")
        r << Ripper.lex("x = 1").map { |pos, type, tok, state| [pos, type, tok, state.to_s] }
        r << Ripper.tokenize("a.b(1)")
        r << Ripper::PARSER_EVENT_TABLE[:binary] << Ripper::PARSER_EVENT_TABLE.size << Ripper::SCANNER_EVENTS.include?(:int)
        r << Ripper::PARSER_EVENTS.include?(:command) << Ripper::EVENTS.size
        parser = Class.new(Ripper) do
          Ripper::PARSER_EVENTS.each do |event|
            module_eval("begin; undef on_#{event}; rescue NameError; end\ndef on_#{event}(*args); [:#{event}, *args]; end")
          end
          Ripper::SCANNER_EVENTS.each do |event|
            module_eval("def on_#{event}(tok); [:@#{event}, tok, [lineno, column]]; end")
          end
        end
        r << parser.new("render 'x', y: 1").parse
        calls = []
        finder = Class.new(Ripper) do
          define_method(:on_fcall) { |name| calls << [:fcall, name]; nil }
          define_method(:on_command) { |name, *| calls << [:command, name]; nil }
        end
        finder.new("foo(1)\nbar 2\nbaz.qux").parse
        r << calls
        r << Ripper.new("x").filename
        r << (Ripper.sexp("def") == nil) << Ripper.new("def").tap(&:parse).error?
        r << Ripper.lex_state_name(Ripper::Lexer::State.new(1).to_int) rescue r << $!.class.name
        r
        "##,
    );
}

#[test]
fn ast_option_dumps_prisms_tree_and_its_errors() {
    // `monoruby --ast` prints prism's own tree (and any parse error, with
    // its byte range) to stderr and exits without running the script.
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .args(["--disable=gems", "--ast", "-e", "puts 1 +"])
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert!(out.stdout.is_empty(), "{out:?}");
    let err = String::from_utf8_lossy(&out.stderr);
    // Each `-e` is a line, so the script ends with a newline and the
    // end-of-input token spans it.
    assert!(
        err.contains("prism error at 8..9: unexpected end-of-input"),
        "{err}"
    );
    assert!(err.contains("ProgramNode"), "{err}");
}

#[test]
fn ast_option_stops_at_prisms_depth_limit() {
    // The recovery tree is as deep as the limit: it is not printed, and
    // neither are the errors that follow the one about the depth (#2867).
    let params = format!("{}a{}", "(".repeat(30_000), ")".repeat(30_000));
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .args(["--disable=gems", "--ast", "-e"])
        .arg(format!("def f({params}); end"))
        .output()
        .unwrap();
    assert!(out.status.success(), "{:?}", out.status);
    let err = String::from_utf8_lossy(&out.stderr);
    let last = err.lines().last().unwrap_or_default();
    assert!(last.ends_with(": nesting too deep"), "{last}");
    assert!(!err.contains("ProgramNode"));
}

/// #2867. Run in a child so a native stack overflow fails just this test.
#[test]
fn deeply_destructured_parameters_hit_prisms_depth_limit() {
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .args(["--disable=gems", "-e", r#"
            require "prism"
            def check(src)
              eval(src)
              raise "accepted deeply nested parameters"
            rescue SyntaxError => e
              raise unless e.message.include?("nesting too deep")
            end
            params = "(" * 30_000 + "a" + ")" * 30_000
            check("def f(" + params + "); end")
            Fiber.new {
              src = "proc { |" + params + "| }"
              check(src)
              raise if Prism.parse_success?(src)
              raise unless eval("proc { |(a, (b, c))| c }.call([1, [2, 3]])") == 3
            }.resume
            puts :ok
        "#])
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(out.stdout, b"ok\n");
}
