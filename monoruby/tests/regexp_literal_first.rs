extern crate monoruby;
use monoruby::tests::*;

// Patterns that naraku searches by the literal every match contains, whose
// way through the engine the patches of monoruby's fork of it changed
// (`doc/runtime_optimization/regexp.md` §1.1): `.*` before the literal (the
// literal is looked for first, and only its line is tried), and groups before
// the literal (tried first where the literal is near, and again after a
// failure in a walk). A search in more than 4,096 bytes comes first each
// time, for the full compile, which is the one with a DFA.
//
// The last test is about the JIT's search of the patterns that begin with
// `^`, which goes from line to line and looks for the literal in between.

#[test]
fn dot_star_before_a_literal() {
    run_test_once(
        r##"
        line = ->(i, hit) { "2026-12-26 #{i} #{hit ? 'ERROR' : 'INFO'} job #{i * 37} done" }
        lines = ->(sep, &hit) { (0...40).map { |i| line[i, hit[i]] }.join(sep) }
        texts = [
          lines["\n"] { false }, lines["\n"] { _1 == 39 }, lines["\n"] { _1 == 0 } + "\n",
          lines["\r\n"] { _1 % 3 == 1 }, lines["\n\n"] { (10..24) === _1 }, lines["\n"] { true },
          "ERROR\nERRORERROR x ERROR\n\nERRO\nR ERROR", "エラー ERROR 発生\n正常\nERROR 終了\n" * 5,
          "x" * 300 + "ERROR" + "y" * 300 + "\nERROR", "ERRO", "\n", "",
        ]
        [
          /.*ERROR/, /.*ERROR.*/, /^.*ERROR.*$/, /.*ERROR.*\n/, /.*error/i, /(.*)ERROR(.*)/,
          /.*(?:ERROR|done)/, /.*?ERROR/, /.*R\nE/, /.*[OR]R\b/, /.*終/, /.*ERROR/m,
        ].map do |re|
          [("x\n" * 2100) =~ re] + texts.map do |s|
            spans = []
            s.scan(re) { spans << $~.offset(0) }
            walk = s.scan(re)
            last = $~ && $~.offset(0)
            [
              spans.size, spans.first, spans.last, spans.flatten.sum, walk.flatten.join("|").sum(32), last,
              s =~ re, s.index(re, 40), s.match?(re, 25), s.gsub(re, '<\0>').sum(32), s.split(re).size,
            ]
          end
        end
        "##,
    );
}

#[test]
fn groups_before_a_literal() {
    run_test_once(
        r##"
        log = (0...30).map { |i|
          "2026-12-26 02:35:#{10 + i} #{%w[INFO DEBUG ERROR][i % 3]} worker[#{i}]: job #{i * 37} in #{i * 3}ms (id=#{i}, k=v)\n"
        }.join
        texts = [
          log, "plain words without any of them " * 12, "a[1]b[22]c[333] " * 10, "name=alice; age=30; city=tokyo; " * 5,
          "x" * 200 + "[7] " + "y" * 100 + "=z", "日本語[1] = 値=2 (é) ", "[1] =x (y) - 3-4", "",
        ]
        [
          /(\w+)\[(\d+)\]/, /(\w+)=(\w+)/, /(\d+)-(\d+)-(\d+)/, /(\w+) \(([^)]*)\)/, /(\d+)ms/,
          /([a-z]+)(\[|=)/, /(\p{Alpha}+)\[/, /(?<k>\w+)=(?<v>\w+)/,
        ].map do |re|
          [("x\n" * 2100) =~ re] + texts.map do |s|
            spans = []
            s.scan(re) { spans << $~.offset(0) << $~.offset(1) }
            walk = s.scan(re)
            last = $~ && $~.offset(1)
            at = 0
            from = []
            while (m = s.match(re, at)) do from << m.begin(0); at = m.end(0) end
            [
              spans.size, spans.first, spans.last, spans.flatten.sum, walk.flatten.join("|").sum(32), last,
              from.size, from.sum, s[re, 1], s.gsub(re, '#').sum(32), s.split(re).size, s.sub(re) { $1.upcase }.sum(32),
            ]
          end
        end
        "##,
    );
}

#[test]
fn line_start_before_a_literal() {
    run_test_once(
        r##"
        ruby = <<~TEXT * 6
          class A < B
            def show(id, format: "html")
              @user = find(id) || raise(NotFound, "no user")

              render json: { name: @user.name }
            end
          end
        TEXT
        ini = "name = alice\nage = 30\n\n# note\nlang: ruby\n"
        far = "a line of words\r\n\r\n" * 30
        texts = [
          ruby, ruby + "\n  \n  module Foo\n", "module Foo\n" + ruby, ruby + "x module Foo\nmodule\n\n Bar = 1",
          ini * 8, ini + far + ini, far, far + "12:00 ERROR: no such file, sorry\n", far + "ERROR",
          ("w " * 100 + "\n") * 5 + "é = ü, ö\n値 = 1, ERROR\n", "\n" * 300 + "module B\n" + " \n" * 80 + "#",
          "Host: a\r\n" * 20 + "Content-LENGTH: 12\r\n\r\nx", "module A", "# = :", "\n", "",
        ]
        [
          /^\s*module\s+(\w+)/, /^\s*def\s+(\w+)/, /^module\s*$/, /^#/, /^end$/, /^(\w+) = (.*)$/, /^(\w+) = \d\d\d$/,
          /^(\w+): (.*)$/, /^([^:]+): /, /^(.*?), (.*)$/, /^.*ERROR.*$/, /^.*(?:ERROR|module)/, /^.*error/i,
          /^content-length:\s*(\d+)/i, /^(?!.*x)\s*module/, /^(?:x|\s*)\bmodule/, /^.+?\n.*module/, /^.{4}\d ERROR/,
        ].map do |re|
          [("x\n" * 2100) =~ re, (1..1100).count { |i| re.match?(texts[i % texts.size]) }] + texts.map do |s|
            spans = []
            s.scan(re) { spans << $~.offset(0) << $~.offset($~.size - 1) }
            walk = s.scan(re)
            last = $~ && $~.offset(0)
            [
              spans.size, spans.first, spans.last, spans.flatten.compact.sum, walk.flatten.join("|").sum(32), last,
              s =~ re, $1, s.index(re, 40), s.match?(re, 25), s.gsub(re, '<\0>').sum(32), s.split(re).size,
            ]
          end
        end
        "##,
    );
}
