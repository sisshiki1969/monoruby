use crate::tests::*;
#[test]
fn symbol_cmp() {
    run_binop_tests2(
        &[":aaa", ":xxx", ":妖精"],
        &["<=>", "===", "==", "!="],
        &[":aaa", ":xxx", "nil", "3"],
    );
}

/// CRuby defines no `Symbol#!=`: `sym != x` is `BasicObject#!=` (#1938).
#[test]
fn symbol_has_no_neq_of_its_own() {
    run_test_once(
        r##"
        [
          Symbol.instance_method(:!=).owner,
          :a.method(:!=).owner,
          Symbol.instance_methods(false).include?(:!=),
          Symbol.method_defined?(:!=),
        ]
        "##,
    );
}

/// `sym != x` at a site that has only seen Symbol receivers is a compare
/// of the two words in JIT code (the default `!=`'s inline generator),
/// fused into the branch of an `if`, whatever the argument is.
#[test]
fn symbol_neq_jit_inline() {
    run_test(
        r##"
        def ne(x, y) = [x != y, x != :a, :a != x, x.!=(y)]
        def br(x, y)
          if x != y then 1 else 2 end
        end
        def cnt(x, ys)
          n = 0
          ys.each { |y| n += 1 if x != y }
          n
        end
        def lit
          a = :a
          [a != :a, a != :b]
        end
        syms = [:a, :b, :c]
        others = [:a, :b, nil, 1, "a", 1.5, []]
        first = nil
        unstable = 0
        30.times do
          res = []
          syms.each { |x| others.each { |y| res << ne(x, y) << br(x, y) } }
          res << cnt(:a, others) << cnt(:b, syms) << lit
          first ||= res
          unstable += 1 unless res == first
        end
        [first, unstable]
        "##,
    );
}

/// `!=` is `!(a == b)`: a redefined `Symbol#==` changes its answer, at a
/// site compiled before the redefinition and at one compiled under it,
/// and a `Symbol#!=` defined later is called.
#[test]
fn symbol_neq_sees_redefined_eq() {
    run_test_once(
        r##"
        def ne(x, y) = x != y
        def br(x, y)
          if x != y then 1 else 2 end
        end
        res = []
        30.times { res << ne(:a, :a) << ne(:a, :b) << br(:a, :a) << br(:a, :b) }
        class Symbol
          alias_method :__sym_eq, :==
          def ==(o) = false
        end
        res << ne(:a, :a) << ne(:a, :b) << br(:a, :a) << br(:a, :b)
        def ne2(x, y) = x != y
        def br2(x, y)
          if x != y then 1 else 2 end
        end
        30.times { res << ne2(:a, :a) << ne2(:a, :b) << br2(:a, :a) << br2(:a, :b) }
        class Symbol
          alias_method :==, :__sym_eq
          remove_method :__sym_eq
        end
        30.times { res << ne(:a, :a) << ne2(:a, :a) << br(:a, :a) << br2(:a, :b) }
        class Symbol
          def !=(o) = :custom
        end
        res << ne(:a, :a) << ne2(:a, :b) << br(:a, :a) << br2(:a, :b)
        class Symbol
          remove_method :!=
        end
        30.times { res << ne(:a, :a) << ne2(:a, :b) << br(:a, :a) << br2(:a, :b) }
        res
        "##,
    );
}

/// A site that has seen receivers of many classes compares through the
/// generic helper, which computes `!(a == b)` for the default `!=`: a
/// redefined `Symbol#==` is seen there.
#[test]
fn symbol_neq_in_generic_comparison() {
    run_test_once(
        r##"
        def any_ne(a, b) = a != b
        vals = [nil, :a, :b, true, 1, 2.5, "a", [1], {}, 1..2, Object.new, 1r]
        r = []
        5.times { vals.each { |y| vals.each { |x| r << any_ne(x, y) } } }
        class Symbol
          alias_method :__sym_eq, :==
          def ==(o) = false
        end
        res = [any_ne(:a, :a), any_ne(:a, :b), any_ne(:a, 1)]
        class Symbol
          alias_method :==, :__sym_eq
          remove_method :__sym_eq
        end
        r << res << any_ne(:a, :a) << any_ne(:a, :b)
        r
        "##,
    );
}

/// `Symbol#==` / `#===` are an identity compare in JIT code, fused
/// into the branch of a `case` / `if`.
#[test]
fn symbol_eq_jit_inline() {
    run_test(
        r##"
        def kind(x)
          case x
          when :a then 1
          when :b then 2
          else 3
          end
        end
        def eq(x, y) = [x == y, x === y, x == :a, :a == x, (x == y) ? 1 : 0]
        res = []
        30.times do
          res << [kind(:a), kind(:b), kind(:c), kind(1), kind(nil), kind("a")]
          res << eq(:a, :a) + eq(:a, :b) + eq(:a, 1) + eq(:a, nil)
        end
        res
        "##,
    );
}

#[test]
fn symbol_eq_redefined_after_jit() {
    run_test_once(
        r##"
        def kind(x)
          case x
          when :a then 1
          else 2
          end
        end
        def eq(x) = x == :b
        res = []
        30.times { res << kind(:a) << kind(:z) << eq(:b) << eq(:c) }
        class Symbol
          def ===(other) = true
          def ==(other) = :redefined
        end
        res << kind(:a) << kind(:z) << eq(:b) << eq(:c)
        res
        "##,
    );
}

#[test]
fn symbol_match() {
    run_tests(&[
        r#":hello.match?(/ell/)"#,
        r#":hello.match?(/xyz/)"#,
        r#":hello.match?(/\A[a-z]+\z/)"#,
    ]);
}

#[test]
fn symbol_methods() {
    run_tests(&[
        r#":hello.upcase"#,
        r#":hello.downcase"#,
        r#":hello.capitalize"#,
        r#":hElLo.swapcase"#,
        r#":hello.size"#,
        r#":hello.length"#,
        r#":hello.empty?"#,
        r#":"".empty?"#,
        r#":hello.start_with?("he")"#,
        r#":hello.end_with?("lo")"#,
        r#":hello.succ"#,
        r#":hello.next"#,
        r#":hello.id2name"#,
        r#":hello.name"#,
        r#":hello.name.frozen?"#,
        r#":hello.intern"#,
        r#":hello.to_sym"#,
        r#":hello =~ /ell/"#,
        r#":hello[1]"#,
        r#":hello[1,3]"#,
        r#":abc.casecmp(:ABC)"#,
        r#":abc.casecmp(:abd)"#,
        r#":abc.casecmp?(:ABC)"#,
        r#":abc.casecmp("abc")"#,
    ]);
}

#[test]
fn symbol_all_symbols() {
    run_tests(&[
        r#"Symbol.all_symbols.is_a?(Array)"#,
        r#"Symbol.all_symbols.all? { |s| s.is_a?(Symbol) }"#,
        r#"Symbol.all_symbols.include?(:to_s)"#,
    ]);
}

#[test]
fn symbol_to_proc() {
    run_tests(&[
        r#":to_i.to_proc.call("42")"#,
        r#":to_i.to_proc["ff", 16]"#,
        r#"(1..3).collect(&:to_s)"#,
    ]);
}

#[test]
fn yield_distinguishes_symbol_from_a_block_body() {
    // Exercise the same yield sites with a bare Symbol, a materialized
    // Symbol proc and a normal block. The first two consume the first
    // argument as the receiver, including on the generic yield path.
    run_test(
        r#"
        def one(x) = yield x
        def two(x, y) = yield x, y
        def dispatch(sym, op)
          [one(2, &sym), one(3, &sym.to_proc), one(4) { |n| n + 1 },
           two(7, 3, &op), two(7, 3, &op.to_proc), two(7, 3) { |x, y| x * y }]
        end
        [dispatch(:even?, :-), dispatch(:odd?, :+), [1, 2].map(&:even?)]
        "#,
    );
}

#[test]
fn symbol_to_s_encoding() {
    run_tests(&[
        r#":hello.to_s.encoding.to_s"#,
        r#":"日本語".to_s.encoding.to_s"#,
    ]);
}

#[test]
fn symbol_match_with_matchdata() {
    run_tests(&[
        r#":hello.match(/ell/).class"#,
        r#":hello.match(/ell/)[0]"#,
        r#":hello.match(/xyz/)"#,
    ]);
}

#[test]
fn the_empty_method_name_is_just_undefined() {
    // The Enumerator adapters and the Proc bodies are entered by
    // FuncId and are not methods of Object, so `send("")` finds
    // nothing rather than one of them (#1621).
    crate::tests::run_test_once(
        r##"
            r = [(Object.new.send("") rescue $!.class), (:"".to_proc.call(Struct.new(:x).new(1)) rescue $!.class),
                 Object.new.respond_to?(""), Object.instance_methods.include?(:""), Object.new.methods.include?(:"")]
            r << [1,2].each.with_index(1).to_a << [1,2].each.with_object([]) { |x, m| m << x * 2 }
            r << ->(a,b,c){a+b+c}.curry[1][2][3] << %w[a b].map(&:upcase) << [1,2].map(&1.method(:+))
            e = Enumerator.new { |y| y << 1; y.yield 2, 3 }; r << e.to_a << e.next
            def mm(*a, **k, &b) = [a, k, b&.call]
            r << method(:mm).to_proc.call(1, k: 2) { 3 } << "ab".each_char.with_index(10).to_a
            "##,
    );
}

#[test]
fn symbol_to_proc_via_define_method() {
    // Regression: `define_method` wrapping a Symbol#to_proc must
    // resolve the symbol from the proc's outer_lfp, not from the
    // method receiver which is not a Symbol.
    run_test(
        r#"
            symbol_proc = :+.to_proc
            klass = Class.new { define_method :foo, &symbol_proc }
            klass.new.foo(1, 2)
            "#,
    );
}

#[test]
fn symbol_to_proc_public_send() {
    // to_proc should use public_send and forward blocks
    run_tests(&[
        r#"[1, 2, 3].map(&:to_s)"#,
        r#"["a", "b", "c"].map(&:upcase)"#,
    ]);
}

#[test]
fn symbol_comparable() {
    // Comparable methods derived from <=>
    run_tests(&[
        r#":abc < :abd"#,
        r#":abd > :abc"#,
        r#":abc >= :abc"#,
        r#":abc <= :abc"#,
        r#":bbb.between?(:aaa, :ccc)"#,
        r#":aaa.between?(:bbb, :ccc)"#,
        r#":ddd.clamp(:bbb, :ccc)"#,
        r#":aaa.clamp(:bbb, :ccc)"#,
        r#":bbb.clamp(:aaa, :ccc)"#,
    ]);
}

#[test]
fn symbol_name_identity() {
    // Symbol#name returns the same frozen String object each time
    run_tests(&[
        r#":hello.name.equal?(:hello.name)"#,
        r#":hello.name.frozen?"#,
        r#":world.name.equal?(:world.name)"#,
    ]);
}

#[test]
fn symbol_new_error() {
    // Symbol.new raises NoMethodError, Symbol.allocate raises TypeError
    run_test_error(r#"Symbol.new"#);
    run_test_error(r#"Symbol.allocate"#);
}

#[test]
fn symbol_global_var_literal() {
    run_tests(&[
        // :$name symbol literals
        r#":$ruby"#,
        r#":$0"#,
        r#":$~"#,
        r#":$&"#,
        r#":$'"#,
        r#":$+"#,
        // :$-w style
        r#":$-w"#,
        // :@name and :@@name
        r#":@ruby"#,
        r#":@@ruby"#,
    ]);
}

#[test]
fn symbol_binary() {
    // Binary (ASCII-8BIT) string can be converted to symbol and back
    run_tests(&[
        r#""\xC3".b.to_sym.to_s.encoding.to_s"#,
        r#""\xC3".b.to_sym.to_s == "\xC3".b"#,
        r#""\xC3".b.to_sym == "\xC3".b.to_sym"#,
    ]);
    // Binary and UTF-8 symbols with same bytes are distinct
    run_test_no_result_check(r#""\xC3\xA3".to_sym != "\xC3\xA3".b.to_sym"#);
}

#[test]
fn symbol_inspect_unquoted() {
    run_tests(&[
        // Plain identifiers
        r#":hello.inspect"#,
        r#":Fred.inspect"#,
        r#":_abc.inspect"#,
        r#":fred?.inspect"#,
        r#":fred!.inspect"#,
        r#":BAD!.inspect"#,
        r#":_BAD!.inspect"#,
        // Global / ivar / cvar
        r#":$ruby.inspect"#,
        r#":@ruby.inspect"#,
        r#":@@ruby.inspect"#,
        r#":$-w.inspect"#,
        // Special single-char globals
        r#":$+.inspect"#,
        r#":$~.inspect"#,
        r#":$?.inspect"#,
        r#":$!.inspect"#,
        // $digits
        r#":$0.inspect"#,
        r#":$1234.inspect"#,
        // Operators
        r#":+.inspect"#,
        r#":-.inspect"#,
        r#":*.inspect"#,
        r#":**.inspect"#,
        r#":+@.inspect"#,
        r#":-@.inspect"#,
        r#":<=>.inspect"#,
        r#":==.inspect"#,
        r#":===.inspect"#,
        r#":=~.inspect"#,
        r#":[].inspect"#,
        r#":[]=.inspect"#,
        r#":"<<".inspect"#,
        r#":">>".inspect"#,
        // Non-ASCII letters are valid identifier chars
        r#":"ê".inspect"#,
        r#":"日本語".inspect"#,
    ]);
}

#[test]
fn symbol_inspect_quoted() {
    run_tests(&[
        // $ followed by non-simple content
        r#":"$ruby!".inspect"#,
        r#":"@ruby!".inspect"#,
        r#":"@@ruby!".inspect"#,
        r#":"$-ww".inspect"#,
        r#":"$".inspect"#,
        // Non-identifier, non-operator sequences
        r#":"foo bar".inspect"#,
        r#":"9".inspect"#,
        r#":"*foo".inspect"#,
        r#":"foo ".inspect"#,
        r#":" foo".inspect"#,
        r#":" ".inspect"#,
        r#":"&&".inspect"#,
        r#":"||".inspect"#,
        r#":"|||".inspect"#,
        r#":"++".inspect"#,
        r#":":".inspect"#,
        r#":"::".inspect"#,
        r#":",".inspect"#,
        r#":".".inspect"#,
        r#":"..".inspect"#,
        r#":"...".inspect"#,
        r#":";".inspect"#,
        r#":"=".inspect"#,
        r#":"=>".inspect"#,
        r#":"?".inspect"#,
        r#":"@".inspect"#,
        // Escaped characters inside quoted form
        r#":"\"".inspect"#,
        r#":"\"\"".inspect"#,
        r#":"'".inspect"#,
        // Binary symbol gets quoted with escape
        r#""foo\xA4".b.to_sym.inspect"#,
    ]);
}

#[test]
fn symbol_to_proc_metadata() {
    run_tests(&[
        // Arity is -2 (one required + rest)
        r#":to_i.to_proc.arity"#,
        // Parameters is [[:req], [:rest]] with no names (native builtin body)
        r#":to_i.to_proc.parameters"#,
        // Source location is nil (not an ISeq)
        r#":to_i.to_proc.source_location"#,
        // It is a lambda
        r#":to_i.to_proc.lambda?"#,
        // It is a Proc
        r#":to_i.to_proc.is_a?(Proc)"#,
    ]);
}

#[test]
fn symbol_to_proc_block_forwarding() {
    // A block passed to Proc#call on a Symbol-derived proc must be
    // forwarded to the underlying method.
    run_test(
        r#"
            klass = Class.new do
              def m
                yield
              end
            end
            :m.to_proc.call(klass.new) { :value }
            "#,
    );
}

#[test]
fn symbol_to_proc_no_receiver_raises() {
    // Proc#call with no receiver argument raises ArgumentError.
    run_test_error(r#":object_id.to_proc.call"#);
}

/// A `yield` to `&:sym` calls the named method straight from the
/// yielding frame, with no frame for the block between — as CRuby's
/// `vm_yield_with_symbol` does — so a backtrace shows none, and every
/// argument shape the yield can take reaches the method as its
/// arguments: the receiver first, then the rest, splats expanded,
/// keywords as keywords, a single Array left whole. Each yielder is
/// called enough to be JIT-compiled, so the VM's `vm_yield` and the
/// JIT's generic `Yield` are both exercised.
#[test]
fn symbol_to_proc_yield_pushes_no_frame() {
    run_test(
        r##"
        class C
          def m = caller(0).first(2).map { |l| l[/in '(.*)'/, 1] }
          def kw(x, k: 0) = [self.class, x, k]
          def mm = :mm
          private def priv = :priv
          protected def pro = :pro
          def method_missing(name, *a) = name == :ghost ? [:ghost, a] : super
          def respond_to_missing?(name, priv = false) = name == :ghost || super
          # `&:sym` calls as `public_send`: a protected method is refused
          # even from inside its own class, where `self.pro` is allowed —
          # and a refusal from here must not be what a later call from
          # outside gets either way (the resolution is cached per class).
          def from_inside
            [(tap(&:pro) rescue $!.class), self.pro, ([self].map(&:pro) rescue $!.class)]
          end
        end
        def y1; yield C.new; end
        def y2; yield C.new, 1; end
        def y_splat; yield(*[C.new, 2]); end
        def y_ary; yield [C.new, 3]; end
        def y_kw; yield C.new, 4, k: 5; end
        def y_kw_splat(h); yield C.new, 6, **h; end
        def y_kw_only; yield k: 8; end
        def y_none; yield; end
        def t
          yield
        rescue => e
          "#{e.class}: #{e.message}"
        end
        res = []
        30.times do
          r = []
          r << y1(&:m)
          r << y2(&:kw)
          r << y_splat(&:kw)
          r << t { y_ary(&:kw) }
          r << y_kw(&:kw)
          r << y_kw_splat({k: 7}, &:kw)
          r << y_kw_splat({}, &:kw)
          r << y_kw_only(&:to_s)
          r << y_kw_only(&:itself)
          r << t { y_none(&:m) }
          r << t { y1(&:priv) }
          r << C.new.from_inside
          r << t { y1(&:pro) }
          r << t { [C.new].map(&:pro) }
          r << y1(&:mm)
          r << y2(&:ghost)
          r << t { y1(&:nope) }
          pr = :m.to_proc
          r << y1(&pr)
          res = r
        end
        res
        "##,
    );
}

#[test]
fn symbol_to_s_chilled_basics() {
    run_tests(&[
        // Symbol#to_s returns a mutable string (chilled, not frozen).
        r#":hello.to_s.frozen?"#,
        // dup clears the chilled bit so mutation is silent.
        r#"s = :hello.to_s.dup; s << "X"; s"#,
        // Each call returns a fresh string instance.
        r#":hello.to_s.equal?(:hello.to_s)"#,
        // Mutation succeeds (warning or not) and the string changes.
        r#"
            Warning[:deprecated] = false
            s = :bad!.to_s
            s.upcase!
            s
            "#,
    ]);
}

#[test]
fn symbol_to_s_chilled_dup_silent() {
    // With Warning[:deprecated]=true and a StringIO'd $stderr, dup'd
    // chilled strings must not emit a warning on mutation.
    run_test_once(
        r#"
            require 'stringio'
            old_stderr = $stderr
            old_dep = Warning[:deprecated]
            begin
              $stderr = StringIO.new
              Warning[:deprecated] = true
              :hello.to_s.dup << "X"
              $stderr.string
            ensure
              $stderr = old_stderr
              Warning[:deprecated] = old_dep
            end
            "#,
    );
}

#[test]
fn symbol_to_s_chilled_suppressed() {
    // Warning[:deprecated]=false suppresses the mutation warning.
    run_test_once(
        r#"
            require 'stringio'
            old_stderr = $stderr
            old_dep = Warning[:deprecated]
            begin
              $stderr = StringIO.new
              Warning[:deprecated] = false
              :bad!.to_s.upcase!
              $stderr.string
            ensure
              $stderr = old_stderr
              Warning[:deprecated] = old_dep
            end
            "#,
    );
}

#[test]
fn symbol_end_with_encoding_compat() {
    // PR #361: encoding incompatibility raises Encoding::CompatibilityError.
    // `String#encode(Encoding::EUC_JP)` updates the encoding tag, so the
    // pat ends up incompatible with a UTF-8 hash key/string and a
    // CompatibilityError surfaces from Symbol#end_with?.
    run_test(
        r#"
            pat = "ア".encode(Encoding::EUC_JP)
            begin
              "あれ".to_sym.end_with?(pat)
              :no_error
            rescue Encoding::CompatibilityError
              :ok
            end
            "#,
    );
}

#[test]
fn symbol_preserves_source_encoding() {
    // `String#to_sym` records a non-default source encoding
    // (UTF-16/32) so Symbol#{to_s,name,encoding,inspect,end_with?}
    // round-trip it. ASCII / UTF-8 keep the default derivation.
    run_tests(&[
        r#""foo".encode("UTF-16LE").to_sym.encoding.name"#,
        r#""foo".encode("UTF-16LE").to_sym.inspect"#,
        r#""foo".encode("UTF-16LE").to_sym.to_s.encoding.name"#,
        r#""foo".encode("UTF-16LE").to_sym.name.encoding.name"#,
        r#""abç".encode("UTF-16BE").to_sym.inspect"#,
        r#""x".encode("UTF-32LE").to_sym.encoding.name"#,
        r#"s = "\xd8\x00\xdc\x00".dup.force_encoding("UTF-16BE").to_sym
               s.end_with?("\xdc\x00".dup.force_encoding("UTF-16BE"))"#,
        r#""abcd".encode("UTF-16BE").to_sym.end_with?("cd".encode("UTF-16BE"))"#,
        // ASCII / UTF-8 unchanged
        r#""abc".to_sym.encoding.name"#,
        r#":café.encoding.name"#,
    ]);
}

#[test]
fn chilled_symbol_to_s_mutation_reinterns_by_encoding() {
    // Mutating a `Symbol#to_s` chilled string emits the
    // "will be frozen" deprecation (gated on Warning[:deprecated])
    // after re-interning the symbol. Exercises all three
    // re-intern branches of `emit_chilled_string_mutation_warning`
    // (ASCII via get_id, non-ASCII-compat via get_id_from_bytes,
    // binary bytes via the Ascii8 fallback). Execute-only: the
    // message text/stream differs from CRuby's, so no comparison.
    run_test_no_result_check(
        r#"
            Warning[:deprecated] = true
            cap = Object.new
            def cap.write(*a) (@b ||= +""); @b << a.join; end
            def cap.b; @b || ""; end
            old = $stderr
            $stderr = cap
            begin
              a = :hello.to_s;                       a << "x"
              b = "foo".encode("UTF-16LE").to_sym.to_s; b.upcase!
              c = "\xA9".b.to_sym.to_s;              c << "z"
            ensure
              $stderr = old
            end
            msg = cap.b
            raise "ascii branch"   unless msg.include?("string returned by :hello.to_s")
            raise "utf16 branch"   unless msg.include?(%q{:"foo".to_s})
            raise "binary branch"  unless msg.include?(%q{:"\xA9".to_s})
            :ok
            "#,
    );
}

#[test]
fn symbol_per_bytes_encoding_identity() {
    // Symbols are interned per (bytes, encoding): same bytes under
    // different (ASCII-incompatible / non-UTF-8) encodings are
    // distinct symbols; ASCII content in an ASCII-compatible
    // encoding collapses to the US-ASCII symbol.
    run_tests(&[
        r#""あ".encode("UTF-16LE").to_sym == "あ".encode("UTF-16BE").to_sym"#,
        r#""あ".encode("UTF-16LE").to_sym.equal?("あ".encode("UTF-16LE").to_sym)"#,
        r#"["abcd".force_encoding("UTF-7").to_sym.inspect,
               "abcd".force_encoding("CP50221").to_sym.inspect,
               "abcd".force_encoding("UTF-7").to_sym ==
                 "abcd".force_encoding("CP50221").to_sym]"#,
        r#""a".force_encoding("KOI8-R").to_sym == :a"#,
        r#""a".force_encoding("UTF-7").to_sym == :a"#,
        r#""foo".encode("UTF-16LE").to_sym == :foo"#,
        r#":café.encoding.name"#,
        r#":foo == :foo"#,
        r#":hello.upcase"#,
    ]);
}

#[test]
fn to_s_fresh_chilled_string_across_inline_boundary() {
    let result = run_test_no_result_check(
        r##"
        def names_for_copy
          [:"".to_s, :short_name.to_s, :あ.to_s,
           :abcdefghijklmnopqrstuvwxyz123456.to_s,
           :abcdefghijklmnopqrstuvwxyz1234567.to_s]
        end
        2000.times { names_for_copy }
        a = names_for_copy
        GC.start
        b = names_for_copy
        a.map(&:bytesize) == [0, 10, 3, 32, 33] &&
          a.each_with_index.all? { |s,i|
            s == b[i] && !s.frozen? && !s.equal?(b[i]) &&
              s.encoding == (i == 2 ? Encoding::UTF_8 : Encoding::US_ASCII) &&
              (s << "x") != b[i]
          }
        "##,
    );
    assert!(result.as_bool());
}

#[test]
fn runtime_symbol_to_s_preserves_bytes_after_gc() {
    let result = run_test_no_result_check(
        r##"
        syms = Array.new(300) { |i| ("\xff".b + "runtime_name_#{i}").to_sym }
        GC.start
        syms.all? { |s|
          v = s.to_s
          v.encoding == Encoding::BINARY && v == s.name && !v.equal?(s.name) &&
            (v << "x") != s.name
        }
        "##,
    );
    assert!(result.as_bool());
}

#[test]
fn long_symbol_to_s_shares_the_name_until_mutation() {
    let result = run_test_no_result_check(
        r##"
        Warning[:deprecated] = false
        symbols = [:abcdefghijklmnopqrstuvwxyz1234567, ("あ" * 64).to_sym,
                   ("\xff".b * 64).to_sym]
        symbols.map { |sym|
          copy = sym.to_s
          peer = sym.to_s
          copy.setbyte(0, 65)
          [sym.name, peer, copy]
        } << :abcdefghijklmnopqrstuvwxyz123456.to_s
        "##,
    );
    let items = result.as_array();
    for group in items.iter().take(3) {
        let values = group.as_array();
        let name = values[0];
        let peer = values[1];
        let changed = values[2];
        assert_ne!(peer.id(), name.id());
        assert_eq!(peer.as_rstring_inner().shared_root(), Some(name));
        assert_eq!(
            peer.as_rstring_inner().as_bytes().as_ptr(),
            name.as_rstring_inner().as_bytes().as_ptr()
        );
        assert!(peer.is_chilled());
        assert!(!changed.as_rstring_inner().is_shared());
        assert_ne!(
            changed.as_rstring_inner().as_bytes(),
            name.as_rstring_inner().as_bytes()
        );
    }
    assert!(!items[3].as_rstring_inner().is_shared());
}

#[test]
fn shared_symbol_copy_survives_collection_of_the_symbol() {
    let result = run_test_no_result_check(
        r##"
        def transient_copy(i)
          s = ("transient_symbol_copy_#{i}" * 8).to_sym
          [s.object_id, s.to_s]
        end
        id, copy = transient_copy(173)
        2.times { GC.start }
        gone = begin
          ObjectSpace._id2ref(id)
          false
        rescue RangeError
          true
        end
        expected = "transient_symbol_copy_173" * 8
        gone && copy == expected && (copy << "!") == expected + "!"
        "##,
    );
    assert!(result.as_bool());
}

#[test]
fn dynamic_symbol_to_s_across_gc_and_promotion() {
    let result = run_test_no_result_check(
        r##"
        Warning[:deprecated] = false
        def copy_name_at_runtime(sym)
          sym.to_s
        end
        def check_copy(sym)
          x = copy_name_at_runtime(sym)
          y = copy_name_at_runtime(sym)
          raise 'identity' if x.equal?(y) || x.frozen? || x.equal?(sym.name)
          raise 'content' unless x == sym.name && x.encoding == sym.name.encoding && x.valid_encoding?
          x.setbyte(0, 65) unless x.empty?
          raise 'modified' unless y == sym.name
        end
        keys = Array.new(512) { |i| "rt_jit_#{i}".to_sym }
        keys.concat([:foo, :"", ("s"*32).to_sym, ("s"*33).to_sym, ("あ"*10).to_sym, ("\xff".b*12).to_sym, "日本".encode("UTF-16LE").to_sym])
        4.times do
          keys.each { |s| check_copy(s) }
          GC.start
        end
        klass = Class.new
        klass.define_method(keys[0]) { 42 }
        GC.start
        keys.each { |s| check_copy(s) }
        raise unless klass.new.send(keys[0]) == 42
        true
        "##,
    );
    assert!(result.as_bool());
}

#[test]
fn jit_symbol_name_and_cow_share_the_vm_name() {
    let result = run_test_no_result_check(
        r##"
        def name_and_copy(s)
          [s.name, s.to_s]
        end
        def long_literal_pair
          [:literal_abcdefghijklmnopqrstuvwxyz.name, :literal_abcdefghijklmnopqrstuvwxyz.to_s]
        end
        xs = [("s"*33).to_sym, ("あ"*64).to_sym, ("\xff".b*40).to_sym,
              :literal_abcdefghijklmnopqrstuvwxyz]
        names = xs.map(&:name)
        3000.times { |i| name_and_copy(xs[i % 4]); long_literal_pair }
        GC.start
        pairs = xs.map { |s| name_and_copy(s) } << long_literal_pair
        pairs.each_with_index { |(name, copy), i|
          raise unless name.equal?(names[[i, 3].min]) && name.frozen?
          raise unless copy.encoding == name.encoding && copy == name && !copy.frozen?
        }
        pairs
        "##,
    );
    for pair in result.as_array().iter() {
        let values = pair.as_array();
        let (name, copy) = (values[0], values[1]);
        assert_ne!(name.id(), copy.id());
        assert_eq!(copy.as_rstring_inner().shared_root(), Some(name));
        assert!(copy.is_chilled());
    }
}
