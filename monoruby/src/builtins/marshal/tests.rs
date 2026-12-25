use crate::tests::*;

/// `Marshal.load` 'C' (TYPE_USERCLASS) and 'e' (TYPE_EXTENDED)
/// tag readers. The dump side is unchanged — only the load
/// dispatch is exercised here.
///
/// CRuby generates 'C'-tagged bytes for any built-in (`String`,
/// `Array`, `Hash`, …) instance whose actual class is a user
/// subclass, and 'e'-tagged bytes when the instance has been
/// `obj.extend(Module)`'d. monoruby's reader now reconstructs
/// `Marshal.load` 'u' (TYPE_USERDEF) reader: read the length-
/// prefixed payload (a raw byte string, *not* a nested marshal
/// value), then call the class's `_load` class method with it.
/// The earlier stub mis-decoded the payload as a nested value,
/// so the length byte was reinterpreted as a tag and the next
/// dispatch raised
/// `unsupported marshal type tag: 0xNN ('?')`.
#[test]
fn marshal_load_user_def() {
    run_test(
        r##"
            class UD
              def _dump(level); "payload-data"; end
              def self._load(s); n = new; n.instance_variable_set(:@x, s); n; end
            end
            # CRuby-produced bytes for `UD.new`'s _dump value.
            bytes = "\x04\x08\x49\x75\x3a\x07\x55\x44\x11\x70\x61\x79\x6c\x6f\x61\x64\x2d\x64\x61\x74\x61\x06\x3a\x06\x45\x46"
            o = Marshal.load(bytes)
            [o.class, o.instance_variable_get(:@x)]
            "##,
    );
}

/// the inner natively, then swaps class / drives `extend` so the
/// `Marshal.load` 'U' (TYPE_USRMARSHAL) reader: allocate an
/// instance of the named class and drive its `marshal_load`
/// with the inner value. CRuby preserves the call shape
/// (the return value of `marshal_load` is ignored — the
/// instance itself is the result).
#[test]
fn marshal_load_usr_marshal() {
    run_test(
        r##"
            class UMS
              def marshal_dump; "hello-data"; end
              def marshal_load(d); @loaded = d; end
            end
            # CRuby-produced bytes for `UMS.new`'s marshal_dump
            # ("hello-data" packed as an IVar-wrapped String).
            bytes = "\x04\x08\x55\x3a\x08\x55\x4d\x53\x49\x22\x0f\x68\x65\x6c\x6c\x6f\x2d\x64\x61\x74\x61\x06\x3a\x06\x45\x46"
            o = Marshal.load(bytes)
            [o.class, o.instance_variable_get(:@loaded)]
            "##,
    );
}

/// loaded object is an instance of the user class / extended
/// with the named module.
#[test]
fn marshal_load_regexp() {
    // CRuby-produced bytes for `/abc/i`: header / 'I' wrap / '/' tag /
    // length(3) / "abc" / 0x01 (=/i) / 1 ivar (E => false). The
    // assertion checks the user-visible state (class / source /
    // options), not Regexp#== — internal-flag round-tripping is
    // out of scope for this load-side test.
    run_test(
        r##"
            bytes = "\x04\x08\x49\x2f\x08\x61\x62\x63\x01\x06\x3a\x06\x45\x46"
            r = Marshal.load(bytes)
            [r.class, r.source, r.options]
            "##,
    );
    // Multi-flag: `/foo/imx` ⇒ flags byte 0x07.
    run_test(
        r##"
            bytes = "\x04\x08\x49\x2f\x08\x66\x6f\x6f\x07\x06\x3a\x06\x45\x46"
            r = Marshal.load(bytes)
            [r.source, r.options]
            "##,
    );
}

#[test]
fn marshal_load_userclass_and_extended() {
    run_test(
        r##"
            class MarshalUC < String; end
            # CRuby-produced bytes for `MarshalUC.new("hi")` (the I'/C
            # wrapper carries the encoding ivar; we only care that the
            # loaded value is an MS instance with the right content).
            bytes = "\x04\x08\x49\x43\x3a\x0e\x4d\x61\x72\x73\x68\x61\x6c\x55\x43\x22\x07\x68\x69\x06\x3a\x06\x45\x46"
            l = Marshal.load(bytes)
            [l, l.class]
            "##,
    );
    run_test(
        r##"
            module MarshalExt; end
            # CRuby-produced bytes for `"x".extend(MarshalExt)`.
            bytes = "\x04\x08\x49\x65\x3a\x0f\x4d\x61\x72\x73\x68\x61\x6c\x45\x78\x74\x22\x06\x78\x06\x3a\x06\x45\x46"
            l = Marshal.load(bytes)
            [l, l.singleton_class.ancestors.include?(MarshalExt)]
            "##,
    );
}

/// Error arms of `read_user_class` / `read_extended` —
/// the constant lookup miss and the "constant exists but is not
/// a class/module" branches that 88.88% patch coverage flagged.
#[test]
fn marshal_load_userclass_and_extended_errors() {
    // 'C' tag naming a constant that does not exist on Object.
    run_test_error(
        r##"
            bytes = "\x04\x08\x49\x43\x3a\x16\x4d\x61\x72\x73\x68\x61\x6c\x55\x43\x5f\x4d\x69\x73\x73\x69\x6e\x67\x22\x07\x68\x69\x06\x3a\x06\x45\x46"
            Marshal.load(bytes)
            "##,
    );
    // 'e' tag naming a missing module.
    run_test_error(
        r##"
            bytes = "\x04\x08\x49\x65\x3a\x0d\x4d\x5f\x65\x5f\x6d\x69\x73\x73\x22\x06\x78\x06\x3a\x06\x45\x46"
            Marshal.load(bytes)
            "##,
    );
    // 'C' tag pointing at a constant that exists but isn't a class.
    run_test_error(
        r##"
            MARSHAL_NOT_A_CLASS = 42
            bytes = "\x04\x08\x49\x43\x3a\x18\x4d\x41\x52\x53\x48\x41\x4c\x5f\x4e\x4f\x54\x5f\x41\x5f\x43\x4c\x41\x53\x53\x22\x07\x68\x69\x06\x3a\x06\x45\x46"
            Marshal.load(bytes)
            "##,
    );
}

/// 'S' (TYPE_STRUCT) round-trip and the CRuby-shaped errors:
/// member-count mismatch and member-name mismatch both raise
/// `TypeError`. Also exercises the qualified-path lookup
/// (`Struct::Useful`) via `Struct.new("Name", ...)`.
#[test]
fn marshal_struct() {
    // Round-trip a named struct via `Struct.new("Name", ...)`.
    // The qualified path `Struct::Useful` round-trips through
    // the symbol payload and is resolved by the path walker.
    run_test_with_prelude(
        r##"
            s = Struct::MStructA.new(1, "two")
            t = Marshal.load(Marshal.dump(s))
            [t.class.name, t.a, t.b]
            "##,
        r##"
            Struct.new("MStructA", :a, :b)
            "##,
    );
    // Round-trip a top-level struct constant. monoruby's
    // `get_class_name` returns the bare name, which the path
    // walker resolves directly off Object.
    run_test_with_prelude(
        r##"
            s = MStructB.new(:sym, [1, 2, 3])
            t = Marshal.load(Marshal.dump(s))
            [t.class.name, t.x, t.y]
            "##,
        r##"
            MStructB = Struct.new(:x, :y)
            "##,
    );
    // Wrong member count ⇒ TypeError.
    run_test_error(
        r##"
            MStructC = Struct.new(:a, :b)
            bytes = Marshal.dump(MStructC.new(1, 2))
            Object.send(:remove_const, :MStructC)
            MStructC = Struct.new(:a, :b, :c)
            Marshal.load(bytes)
            "##,
    );
    // Member name mismatch ⇒ TypeError.
    run_test_error(
        r##"
            MStructD = Struct.new(:a, :b)
            bytes = Marshal.dump(MStructD.new(1, 2))
            Object.send(:remove_const, :MStructD)
            MStructD = Struct.new(:a, :z)
            Marshal.load(bytes)
            "##,
    );
    // Class name in marshal data refers to a constant that
    // exists but is not a Struct ⇒ TypeError.
    run_test_error(
        r##"
            MStructE = Struct.new(:a)
            bytes = Marshal.dump(MStructE.new(1))
            Object.send(:remove_const, :MStructE)
            MStructE = 42
            Marshal.load(bytes)
            "##,
    );
    // Anonymous Struct dump ⇒ TypeError (no constant path to
    // serialize). Covers the `class_name.starts_with("#<")` arm
    // on the dump side.
    run_test_error(
        r##"
            anon = Struct.new(:a)
            Marshal.dump(anon.new(1))
            "##,
    );
    // Class name in marshal data does not resolve to any
    // constant ⇒ ArgumentError. Hand-crafted 'S' payload naming
    // an undefined `MStructMissing`.
    run_test_error(
        r##"
            bytes = "\x04\x08S:\x14MStructMissing\x06:\x06ai\x06"
            Marshal.load(bytes)
            "##,
    );
    // Class resolves to a regular (non-Struct) class without
    // `/members` ⇒ TypeError "is not a Struct". Covers the
    // `lookup_struct_members` miss arm. Hand-crafted bytes
    // (symbol length 17 ⇒ marshal_int 0x16).
    run_test_error(
        r##"
            class MStructNotAStruct; end
            bytes = "\x04\x08S:\x16MStructNotAStruct\x06:\x06ai\x06"
            Marshal.load(bytes)
            "##,
    );
    // Round-trip a *direct* subclass of a `Struct.new`-produced
    // class (`/members` lives on the anonymous superclass).
    // Regression guard: a non-walking lookup raised `TypeError:
    // ... is not a Struct` on load and panicked on dump.
    // The superclass is hoisted to a constant so the JIT
    // warm-up reruns don't trip `superclass mismatch`.
    run_test(
        r##"
            MStructBase ||= Struct.new(:p, :q)
            class MStructInherited < MStructBase; end unless defined?(MStructInherited)
            s = MStructInherited.new("a", "b")
            t = Marshal.load(Marshal.dump(s))
            [t.class.name, t.p, t.q]
            "##,
    );
}

/// 'd' (TYPE_DATA): allocate the named class and drive
/// `instance._load_data(value)`. The class must define
/// `_load_data` (else `TypeError`). CRuby only emits this tag
/// for `T_DATA` objects, so the load path is exercised with
/// hand-crafted bytes (monoruby-only assertions).
#[test]
fn marshal_load_data() {
    // 'd' + symbol("MDataOk") (len 7 ⇒ 0x0c) + Fixnum 1.
    let v = run_test_no_result_check(
        r##"
            class MDataOk
              def _load_data(v); @v = v; end
            end
            obj = Marshal.load("\x04\x08d:\x0cMDataO" + "k" + "i\x06")
            raise "bad class" unless obj.class.name == "MDataOk"
            raise "bad value" unless obj.instance_variable_get(:@v) == 1
            obj.instance_variable_get(:@v)
            "##,
    );
    // _load_data received Fixnum 1.
    assert_eq!(v.try_fixnum(), Some(1));
    // Missing `_load_data` ⇒ TypeError.
    run_test_error(
        r##"
            class MDataNo; end
            Marshal.load("\x04\x08d:\x0cMDataN" + "o" + "i\x06")
            "##,
    );
    // Class name not resolvable ⇒ ArgumentError "undefined
    // class/module" (the resolve_class_path miss arm).
    run_test_error(
        r##"
            Marshal.load("\x04\x08d:\x12MDataNeverDef" + "i\x06")
            "##,
    );
}

/// The instance a 'd' (TYPE_DATA) record makes takes no slot of the
/// link table, so it is held until the load is over: here it is a
/// Hash key, waiting while its value is read, whose `marshal_load`
/// collects. Freed, it was the dead key the pair was stored under.
/// Monoruby-only, as `marshal_load_data` is: CRuby takes a 'd'
/// record only for a T_DATA class.
#[test]
fn marshal_load_data_instance_survives_collection() {
    // '{' + 1 pair: 'd' + symbol("MDataGc") (len 7 ⇒ 0x0c) + the
    // payload "p1", then the value.
    let v = run_test_no_result_check(
        r##"
            class MDataGc
              def _load_data(v) = @v = v
              attr_reader :v
            end
            class MDataGcOnLoad
              def marshal_dump = 0
              def marshal_load(_) = (GC.start; $md_junk = Array.new(20000) { MDataGc.allocate }; nil)
            end
            blob = "\x04\x08{\x06d:\x0cMDataGc".b + Marshal.dump("p1".b)[2..] + Marshal.dump(MDataGcOnLoad.new)[2..]
            r = 3.times.map { Marshal.load(blob).keys.map { [_1.class.name, _1.v] } }.uniq
            raise r.inspect unless r == [[["MDataGc", "p1"]]]
            1
            "##,
    );
    assert_eq!(v.try_fixnum(), Some(1));
}

/// 'c' (TYPE_CLASS), 'm' (TYPE_MODULE) and 'M' (TYPE_MODULE_OLD)
/// references: round-trip yields the same object (`.equal?`) and
/// the tag/type mismatch arms both raise `TypeError`.
#[test]
fn marshal_class_and_module() {
    // Round-trip a class via 'c'.
    run_test(
        r##"
            bytes = Marshal.dump(String)
            t = Marshal.load(bytes)
            [t.equal?(String), bytes.bytes[2].chr]
            "##,
    );
    // Round-trip a module via 'm'.
    run_test(
        r##"
            bytes = Marshal.dump(Enumerable)
            t = Marshal.load(bytes)
            [t.equal?(Enumerable), bytes.bytes[2].chr]
            "##,
    );
    // 'M' (TYPE_MODULE_OLD) accepts both classes and modules.
    // Hand-crafted bytes since CRuby no longer emits this tag.
    run_test(
        r##"
            # 'M' + length(6 ⇒ marshal_int 0x0b) + "String"
            class_bytes  = "\x04\x08M\x0bString"
            # 'M' + length(10 ⇒ marshal_int 0x0f) + "Enumerable"
            module_bytes = "\x04\x08M\x0fEnumerable"
            [Marshal.load(class_bytes).equal?(String),
             Marshal.load(module_bytes).equal?(Enumerable)]
            "##,
    );
    // 'c' naming a Module ⇒ TypeError.
    run_test_error(
        r##"
            Marshal.load(Marshal.dump(Enumerable).sub("m", "c"))
            "##,
    );
    // 'm' naming a Class ⇒ TypeError.
    run_test_error(
        r##"
            Marshal.load(Marshal.dump(String).sub("c", "m"))
            "##,
    );
    // 'c' naming a constant that does not exist ⇒ ArgumentError.
    run_test_error(
        r##"
            # 'c' + length(13 ⇒ marshal_int 0x12) + "MMissingClass"
            Marshal.load("\x04\x08c\x12MMissingClass")
            "##,
    );
    // 'm' naming a missing constant ⇒ ArgumentError. Same shape
    // as the 'c' case, just under the module reader.
    run_test_error(
        r##"
            # 'm' + length(13 ⇒ marshal_int 0x12) + "MMissingModul"
            Marshal.load("\x04\x08m\x12MMissingModul")
            "##,
    );
    // 'M' (TYPE_MODULE_OLD) naming a missing constant ⇒ ArgumentError.
    run_test_error(
        r##"
            # 'M' + length(13 ⇒ marshal_int 0x12) + "MMissingThing"
            Marshal.load("\x04\x08M\x12MMissingThing")
            "##,
    );
    // Dump of an anonymous class ⇒ TypeError.
    run_test_error(
        r##"
            Marshal.dump(Class.new)
            "##,
    );
    // Dump of an anonymous module ⇒ TypeError.
    run_test_error(
        r##"
            Marshal.dump(Module.new)
            "##,
    );
}

/// CRuby's `Marshal.dump(obj, port=nil, level=-1)` accepts 1..3
/// args, with an Integer second arg being interpreted as the
/// recursion-depth limit (not a port). `Marshal.load` accepts
/// `(source, proc=nil)`. Cover both arity arms and the IO-port
/// write-back form.
#[test]
fn marshal_dump_load_arity() {
    run_test_with_prelude(
        r##"
            res = []
            # (obj, level) — Integer 2nd arg is the depth limit, NOT a port.
            res << (Marshal.dump(123, -1) == Marshal.dump(123))
            # (obj, port) — bytes flow to the writer; the call returns the writer.
            io = StringIO.new
            ret = Marshal.dump([1, 2, 3], io)
            res << ret.equal?(io)
            res << (Marshal.load(io.string) == [1, 2, 3])
            # (obj, port, level) — the level is accepted (and ignored).
            io2 = StringIO.new
            Marshal.dump("hi", io2, -1)
            res << (Marshal.load(io2.string) == "hi")
            # Non-writer port ⇒ TypeError, matching CRuby's text.
            begin
              Marshal.dump(1, Object.new)
            rescue TypeError => e
              res << e.message
            end
            # Marshal.load accepts a proc as the second arg (ignored).
            res << Marshal.load(Marshal.dump(:sym), proc { |_| })
            res
            "##,
        r##"require "stringio""##,
    );
}

#[test]
fn marshal_dump_load() {
    //run_test("Marshal.dump(-0.0)"); // monoruby doesn't preserve -0.0 literal yet
    run_tests(&[
        "Marshal.dump(nil)",
        "Marshal.dump(true)",
        "Marshal.dump(false)",
        "Marshal.dump(0)",
        "Marshal.dump(1)",
        "Marshal.dump(-1)",
        "Marshal.dump(5)",
        "Marshal.dump(-5)",
        "Marshal.dump(122)",
        "Marshal.dump(-123)",
        "Marshal.dump(123)",
        "Marshal.dump(-124)",
        "Marshal.dump(255)",
        "Marshal.dump(256)",
        "Marshal.dump(65535)",
        "Marshal.dump(65536)",
        "Marshal.dump(0xffffff)",
        "Marshal.dump(0x1000000)",
        "Marshal.dump(0x3fffffff)",
        "Marshal.dump(-0x40000000)",
        "Marshal.dump(0x40000000)",
        "Marshal.dump(-0x40000001)",
        "Marshal.dump(2**64)",
        "Marshal.dump(-(2**64))",
        "Marshal.dump(0.0)",
        "Marshal.dump(1.0)",
        "Marshal.dump(-1.5)",
        "Marshal.dump(1.0/0)",
        "Marshal.dump(-1.0/0)",
        "Marshal.dump(0.0/0.0)",
        "Marshal.dump(3.14159265358979)",
        "Marshal.dump(100.0)",
        "Marshal.dump(12.0)",
        "Marshal.dump(0.1)",
        "Marshal.dump(0.001)",
        "Marshal.dump(1.23e5)",
        "Marshal.dump(1.23e-5)",
        "Marshal.dump(1.7976931348623157e308)",
        "Marshal.dump(0.0001)",
        "Marshal.dump(0.00001)",
        "Marshal.dump(-100.0)",
        "Marshal.dump(-1.23e-5)",
        "Marshal.dump(2.718281828459045)",
        "Marshal.dump(10.0)",
        "Marshal.dump(1000.0)",
        "Marshal.dump(:hello)",
        "Marshal.dump(:foo)",
        "Marshal.dump(:\"\")",
        "Marshal.dump(:a)",
        "Marshal.dump(:marshal_test_symbol)",
        r#"Marshal.dump("hello")"#,
        r#"Marshal.dump("")"#,
        r#"Marshal.dump("a")"#,
        r#"Marshal.dump("hello world")"#,
        r#"Marshal.dump("hello".b)"#,
        r#"Marshal.dump("".b)"#,
        "Marshal.dump([])",
        "Marshal.dump([1, 2, 3])",
        r#"Marshal.dump([1, "hello", :foo, nil, true, false])"#,
        "Marshal.dump([[1, 2], [3, 4]])",
        "Marshal.dump({})",
        r#"Marshal.dump({a: 1, b: 2})"#,
        r#"Marshal.dump({"key" => "value"})"#,
        "Marshal.load(Marshal.dump(nil))",
        "Marshal.load(Marshal.dump(true))",
        "Marshal.load(Marshal.dump(false))",
        "Marshal.load(Marshal.dump(0))",
        "Marshal.load(Marshal.dump(1))",
        "Marshal.load(Marshal.dump(-1))",
        "Marshal.load(Marshal.dump(122))",
        "Marshal.load(Marshal.dump(-123))",
        "Marshal.load(Marshal.dump(123))",
        "Marshal.load(Marshal.dump(-124))",
        "Marshal.load(Marshal.dump(255))",
        "Marshal.load(Marshal.dump(256))",
        "Marshal.load(Marshal.dump(65535))",
        "Marshal.load(Marshal.dump(65536))",
        "Marshal.load(Marshal.dump(0xffffff))",
        "Marshal.load(Marshal.dump(0x1000000))",
        "Marshal.load(Marshal.dump(0x3fffffff))",
        "Marshal.load(Marshal.dump(-0x40000000))",
        "Marshal.load(Marshal.dump(0x40000000))",
        "Marshal.load(Marshal.dump(-0x40000001))",
        "Marshal.load(Marshal.dump(2**64))",
        "Marshal.load(Marshal.dump(-(2**64)))",
        "Marshal.load(Marshal.dump(0.0))",
        "Marshal.load(Marshal.dump(1.0))",
        "Marshal.load(Marshal.dump(-1.5))",
        "Marshal.load(Marshal.dump(3.14159265358979))",
        "Marshal.load(Marshal.dump(100.0))",
        "Marshal.load(Marshal.dump(0.1))",
        "Marshal.load(Marshal.dump(:hello))",
        "Marshal.load(Marshal.dump(:foo))",
        "Marshal.load(Marshal.dump(:a))",
        r#"Marshal.load(Marshal.dump("hello"))"#,
        r#"Marshal.load(Marshal.dump(""))"#,
        r#"Marshal.load(Marshal.dump("hello world"))"#,
        r#"Marshal.load(Marshal.dump("hello".b))"#,
        "Marshal.load(Marshal.dump([]))",
        "Marshal.load(Marshal.dump([1, 2, 3]))",
        r#"Marshal.load(Marshal.dump([1, "hello", :foo, nil, true, false]))"#,
        "Marshal.load(Marshal.dump([[1, 2], [3, 4]]))",
        "Marshal.load(Marshal.dump({}))",
        r#"Marshal.load(Marshal.dump({a: 1, b: 2}))"#,
        r#"Marshal.load(Marshal.dump({"key" => "value"}))"#,
        r#"Marshal.load(Marshal.dump({a: [1, 2, 3], b: "hello", c: {d: :e}}))"#,
    ]);
}

#[test]
fn marshal_dump_user_object() {
    run_test(
        r#"
            class Foo
              def initialize(x, y)
                @x = x
                @y = y
              end
            end
            Marshal.dump(Foo.new(1, 2))
        "#,
    );
    run_test(
        r#"
            class Bar
              def initialize
                @name = "hello"
                @value = 42
                @items = [1, 2, 3]
              end
            end
            Marshal.dump(Bar.new)
        "#,
    );
}

#[test]
fn marshal_roundtrip_user_object() {
    run_test(
        r#"
            class Foo
              attr_accessor :x, :y
              def initialize(x, y)
                @x = x
                @y = y
              end
            end
            obj = Marshal.load(Marshal.dump(Foo.new(1, 2)))
            [obj.class.name, obj.x, obj.y]
        "#,
    );
    run_test(
        r#"
            class Baz
              attr_accessor :name, :items
              def initialize
                @name = "test"
                @items = [1, :foo, nil]
              end
            end
            obj = Marshal.load(Marshal.dump(Baz.new))
            [obj.name, obj.items]
        "#,
    );
}

#[test]
fn marshal_load_errors() {
    // Empty data
    run_test_error(r#"Marshal.load("")"#);
    // Too short (only 1 byte)
    run_test_error(r#"Marshal.load("\x04")"#);
    // Wrong version
    run_test_error(r#"Marshal.load("\x03\x08")"#);
    // Unsupported type tag
    run_test_error(r#"Marshal.load("\x04\x08Q")"#);
}

#[test]
fn marshal_dump_regexp() {
    run_tests(&[
        // Regexp now round-trips through the '/' dump tag.
        r#"Marshal.dump(/foo/im).bytes"#,
        r#"
            r = Marshal.load(Marshal.dump(/foo/im))
            [r.source, r.options]
            "#,
        r#"Marshal.load(Marshal.dump(/foo/n)).source"#,
    ]);
}

#[test]
fn marshal_dump_cyclic_array() {
    // CRuby resolves self-references through the object link table,
    // so a recursive array round-trips instead of raising.
    run_test(
        r#"
            a = []
            a << a
            b = Marshal.load(Marshal.dump(a))
            b.equal?(b[0])
            "#,
    );
}

#[test]
fn marshal_dump_cyclic_hash() {
    run_test(
        r#"
            h = {}
            h[:self] = h
            g = Marshal.load(Marshal.dump(h))
            g.equal?(g[:self])
            "#,
    );
}

#[test]
fn marshal_dump_marshal_dump_protocol() {
    // #marshal_dump / #marshal_load round-trip through the 'U' tag.
    run_test(
        r#"
            class MDProto
              attr_reader :x
              def initialize(x); @x = x; end
              def marshal_dump; [@x, "extra"]; end
              def marshal_load(a); @x = a[0]; end
            end
            Marshal.load(Marshal.dump(MDProto.new(42))).x
            "#,
    );
    // #marshal_dump takes precedence and shares a link slot on reuse.
    run_test(
        r#"
            class MDProto2
              def initialize(x); @x = x; end
              def marshal_dump; @x; end
              def marshal_load(a); @x = a; end
            end
            m = MDProto2.new(1)
            Marshal.dump([m, m]).bytes
            "#,
    );
}

#[test]
fn marshal_dump_dump_protocol() {
    // #_dump / ._load round-trip through the 'u' tag.
    run_test(
        r#"
            class UDProto
              attr_reader :s
              def initialize(s); @s = s; end
              def _dump(level); @s.to_s; end
              def self._load(str); UDProto.new(str.to_i); end
            end
            Marshal.load(Marshal.dump(UDProto.new(7))).s
            "#,
    );
    run_test(
        r#"
            class UDProto2
              def initialize(s); @s = s; end
              def _dump(level); @s; end
              def self._load(str); UDProto2.new(str); end
            end
            u = UDProto2.new("hi")
            Marshal.dump([u, u]).bytes
            "#,
    );
    // A #_dump that returns a non-String raises TypeError.
    run_test_error(
        r#"
            class BadDump
              def _dump(level); 123; end
            end
            Marshal.dump(BadDump.new)
            "#,
    );
}

#[test]
fn marshal_load_freeze() {
    run_tests(&[
        // `freeze: true` deep-freezes reconstructed objects but leaves
        // classes/modules mutable.
        r#"Marshal.load(Marshal.dump("foo"), freeze: true).frozen?"#,
        r#"Marshal.load(Marshal.dump([1, 2, 3]), freeze: true).frozen?"#,
        r#"Marshal.load(Marshal.dump({foo: 42}), freeze: true).frozen?"#,
        r#"
            o = Object.new
            a = Marshal.load(Marshal.dump([o]), freeze: true)
            [a.frozen?, a[0].frozen?]
            "#,
        r#"Marshal.load(Marshal.dump(String), freeze: true).frozen?"#,
        r#"Marshal.load(Marshal.dump("bar")).frozen?"#,
    ]);
}

#[test]
fn marshal_load_float_mantissa_extension() {
    run_tests(&[
        // CRuby appends a legacy '\0' + mantissa blob after the decimal
        // text; the load path must parse the textual prefix and ignore
        // the trailing raw bytes.
        r#"Marshal.load("\x04\bf\v1.3\x00\xcc\xcd")"#,
        r#"Marshal.load(Marshal.dump(1.3)) == 1.3"#,
    ]);
}

#[test]
fn marshal_time_roundtrip() {
    // Time is serialized via its private #_dump / ._load hooks; the
    // core wall-clock fields must survive a round-trip.
    run_test(
        r#"
            t = Time.utc(2020, 1, 2, 3, 4, 5)
            r = Marshal.load(Marshal.dump(t))
            [r.year, r.month, r.day, r.hour, r.min, r.sec, r.utc?]
            "#,
    );
}

/// The sub-microsecond part of a `Time` dump older than the
/// `:nano_num` / `:nano_den` pair.
///
/// Ruby 1.9.1 and older wrote only `:submicro`, up to three decimal
/// digits packed two to a byte, and CRuby still reads it when the
/// pair is absent. The dumps here are real ones with that pair cut
/// out, so the field is the only record of anything finer than a
/// microsecond.
#[test]
fn marshal_time_submicro_only() {
    run_test(
        r#"
            def as_191(t)
              d = Marshal.dump(t)
              i = d.index(":\rnano_num")
              j = d.index(":\rsubmicro")
              return nil unless i && j
              # the ivar count sits just before the first ivar
              head = d[0, i]
              head = head[0..-2] + (head[-1].ord - 2).chr
              head + d[j..-1]
            end
            [1, 12, 123, 333333333, 999999999, 123456789, 500000001].map do |ns|
              t = Time.at(0, ns, :nanosecond).utc
              d = as_191(t)
              d.nil? ? nil : Marshal.load(d).nsec
            end
            "#,
    );
    // A `:nano_num` that is not an Integer at all is no record
    // either, so the same fallback answers.
    run_test(
        r#"
            t = Time.at(0) + Rational(1, 3)
            d = Marshal.dump(t)
            i = d.index("nano_num")
            [Marshal.load(d[0, i + 8] + "0" + d[(i + 12)..-1]).nsec, t.nsec]
            "#,
    );
}

#[test]
fn marshal_nested_class_roundtrip() {
    // A '`o`'/'`u`'/'`U`'-tagged object whose class lives under a
    // namespace must resolve via the full `::` path on load.
    run_test(
        r#"
            module MShip
              class Widget
                attr_reader :n
                def initialize(n); @n = n; end
              end
            end
            Marshal.load(Marshal.dump(MShip::Widget.new(3))).n
            "#,
    );
    run_test(
        r#"
            module MShip2
              class Blob
                def _dump(l); "z"; end
                def self._load(s); Blob.new; end
              end
            end
            Marshal.load(Marshal.dump(MShip2::Blob.new)).class.to_s
            "#,
    );
}

#[test]
fn marshal_builtin_ivars() {
    run_tests(&[
        // Array / Hash / String carrying user instance variables dump
        // with an 'I' wrapper and round-trip.
        r#"
            a = [1, 2]
            a.instance_variable_set(:@foo, 5)
            Marshal.dump(a).bytes
            "#,
        r#"
            a = [1, 2]
            a.instance_variable_set(:@foo, 5)
            r = Marshal.load(Marshal.dump(a))
            [r, r.instance_variable_get(:@foo)]
            "#,
        r#"
            h = {a: 1}
            h.instance_variable_set(:@foo, 5)
            r = Marshal.load(Marshal.dump(h))
            [r, r.instance_variable_get(:@foo)]
            "#,
        r#"
            s = "str"
            s.instance_variable_set(:@foo, 5)
            r = Marshal.load(Marshal.dump(s))
            [r, r.instance_variable_get(:@foo)]
            "#,
    ]);
}

#[test]
fn marshal_builtin_subclass() {
    // A subclass of a built-in dumps with the 'C' tag and reloads as
    // the subclass.
    run_test(
        r#"
            class MyArr < Array; end
            Marshal.dump(MyArr.new([1, 2])).bytes
            "#,
    );
    run_test(
        r#"
            class MyArr2 < Array; end
            r = Marshal.load(Marshal.dump(MyArr2.new([1, 2])))
            [r.class.to_s, r.to_a]
            "#,
    );
    run_test(
        r#"
            class MyStr < String; end
            r = Marshal.load(Marshal.dump(MyStr.new("hi")))
            [r.class.to_s, r.to_s]
            "#,
    );
}

#[test]
fn marshal_extended_object() {
    // An object extended with a module dumps with the 'e' tag and
    // the extension survives a round-trip.
    run_test(
        r#"
            module MExt; end
            a = [9]
            a.extend(MExt)
            Marshal.dump(a).bytes
            "#,
    );
    run_test(
        r#"
            module MExt2; end
            a = [9]
            a.extend(MExt2)
            r = Marshal.load(Marshal.dump(a))
            [r, r.singleton_class.include?(MExt2)]
            "#,
    );
}

#[test]
fn marshal_coverage_extras() {
    // Named (non UTF-8/US-ASCII) string encoding → `:encoding "name"`.
    run_test(r#"Marshal.dump("a".encode("EUC-JP")).bytes"#);
    run_test(r#"Marshal.load(Marshal.dump("a".encode("EUC-JP"))).encoding.to_s"#);
    // Struct extended with a module.
    run_test(
        r#"
            module MSx; end
            SX = Struct.new(:a)
            s = SX.new(1)
            s.extend(MSx)
            r = Marshal.load(Marshal.dump(s))
            [r.a, r.singleton_class.include?(MSx)]
            "#,
    );
    // Object extended with a module, round-tripped.
    run_test(
        r#"
            module MOx; end
            o = Object.new
            o.extend(MOx)
            r = Marshal.load(Marshal.dump(o))
            r.singleton_class.include?(MOx)
            "#,
    );
    // Hash / Regexp subclasses reload as the subclass.
    run_test(
        r#"
            class HSub < Hash; end
            h = HSub.new
            h[:a] = 1
            r = Marshal.load(Marshal.dump(h))
            [r.class.to_s, r[:a]]
            "#,
    );
    run_test(
        r#"
            class RSub < Regexp; end
            r = Marshal.load(Marshal.dump(RSub.new("x")))
            [r.class.to_s, r.source]
            "#,
    );
    // Anonymous Struct subclass cannot be dumped.
    run_test_error(r#"Marshal.dump(Struct.new(:a).new(1))"#);
}

#[test]
fn marshal_load_proc_containers() {
    run_tests(&[
        // The proc visits hash keys/values and struct members, and works
        // together with freeze: true.
        r#"
            ret = []
            Marshal.load(Marshal.dump({a: 1, b: 2}), proc { |o| ret << o.inspect; o })
            ret
            "#,
        r#"
            S = Struct.new(:a, :b)
            ret = []
            Marshal.load(Marshal.dump(S.new(1, 2)), proc { |o| ret << o.inspect; o })
            ret.size
            "#,
        r#"
            ret = []
            r = Marshal.load(Marshal.dump([1, "x"]), proc { |o| ret << o.frozen?; o }, freeze: true)
            [r.frozen?, ret.last]
            "#,
    ]);
}

#[test]
fn marshal_load_proc() {
    run_tests(&[
        // The load proc is called on every reconstructed value, children
        // before their parent.
        r#"
            ret = []
            Marshal.load(Marshal.dump([1, 2]), proc { |o| ret << o.inspect; o })
            ret
            "#,
        r#"
            ret = []
            Marshal.load(Marshal.dump([[1], 2]), proc { |o| ret << o.inspect; o })
            ret
            "#,
        // A self-reference into an object still being built is not visited.
        r#"
            a = [1]
            a << a
            ret = []
            Marshal.load(Marshal.dump(a), proc { |o| ret << o.inspect; o })
            ret.size
            "#,
        // Object links are visited; symbol links are not.
        r#"
            s = "x"
            ret = []
            Marshal.load(Marshal.dump([s, s]), proc { |o| ret << o.inspect; o })
            ret
            "#,
    ]);
}

#[test]
fn marshal_restore_alias() {
    run_tests(&[
        // Marshal.restore is the very same method object as Marshal.load.
        r#"Marshal.method(:restore) == Marshal.method(:load)"#,
        r#"Marshal.restore(Marshal.dump([1, 2, 3]))"#,
    ]);
}

#[test]
fn marshal_range_bytes() {
    run_tests(&[
        // Range dumps as an 'o' object with :excl, :begin, :end (in that
        // order) and round-trips.
        r#"Marshal.dump(1..10).bytes"#,
        r#"Marshal.dump(1...5).bytes"#,
        r#"
            r = Marshal.load(Marshal.dump(1...5))
            [r.begin, r.end, r.exclude_end?]
            "#,
    ]);
}

#[test]
fn marshal_struct_ivars() {
    run_tests(&[
        // A Struct that carries user ivars dumps with an 'I' wrapper.
        r#"
            S = Struct.new(:a, :b)
            s = S.new(1, 2)
            s.instance_variable_set(:@x, 9)
            Marshal.dump(s).bytes
            "#,
        r#"
            S2 = Struct.new(:a, :b)
            s = S2.new(1, 2)
            s.instance_variable_set(:@x, 9)
            r = Marshal.load(Marshal.dump(s))
            [r.a, r.b, r.instance_variable_get(:@x)]
            "#,
    ]);
}

#[test]
fn marshal_symbol_load_encoding() {
    run_tests(&[
        // A plain non-ASCII symbol loads as binary; an 'I'-wrapped one
        // loads under its recorded encoding (and a UTF-8 one is identity-
        // equal to the same literal symbol).
        r#"Marshal.load("\x04\b:\b\xE2\x86\x92".b).encoding.to_s"#,
        r#"
            s = Marshal.load("\x04\bI:\b\xE2\x86\x92\x06:\x06ET".b)
            [s.to_s, s.encoding.to_s, s == "→".to_sym]
            "#,
        // Two UTF-8 symbols sharing the encoding link.
        r#"
            dump = "\x04\b[\aI:\t\xE2\x82\xACa\x06:\x06ETI:\t\xE2\x82\xACb\x06;\x06T".b
            Marshal.load(dump).map { |s| [s.to_s, s.encoding.to_s] }
            "#,
    ]);
}

#[test]
fn marshal_load_malformed() {
    // Reader error paths: unsupported tag, truncated data, wrong
    // version header, bad symbol/object back-references.
    run_test_error(r#"Marshal.load("\x04\bx".b)"#);
    run_test_error(r#"Marshal.load("\x04".b)"#);
    run_test_error(r#"Marshal.load("\x03\bi\x06".b)"#);
    run_test_error(r#"Marshal.load("\x04\b;\x00".b)"#);
    run_test_error(r#"Marshal.load("\x04\b@\x00".b)"#);
}

#[test]
fn marshal_numeric_edges() {
    run_tests(&[
        // Float special values and a large Bignum round-trip.
        r#"Marshal.load(Marshal.dump(Float::INFINITY)) == Float::INFINITY"#,
        r#"Marshal.load(Marshal.dump(-Float::INFINITY)) == -Float::INFINITY"#,
        r#"Marshal.load(Marshal.dump(Float::NAN)).nan?"#,
        r#"Marshal.load(Marshal.dump(0.0)) == 0.0"#,
        r#"Marshal.load(Marshal.dump(-0.0)).to_s"#,
        r#"Marshal.load(Marshal.dump(10 ** 100)) == 10 ** 100"#,
        r#"Marshal.load(Marshal.dump(-(2 ** 80))) == -(2 ** 80)"#,
    ]);
}

#[test]
fn marshal_time_zone_offset() {
    run_tests(&[
        // A UTC time dumps `:zone "UTC"` and reloads as UTC.
        r#"
            t = Time.utc(2012, 1, 1)
            r = Marshal.load(Marshal.dump(t))
            [r.utc?, r.year, r.month, r.day]
            "#,
        // A fixed-offset time records `:offset` and keeps it on reload.
        r#"
            t = Time.new(2007, 11, 1, 15, 25, 0, "+09:00")
            Marshal.load(Marshal.dump(t)).utc_offset
            "#,
        // Sub-microsecond nanoseconds survive via the :nano_num ivar.
        r#"
            t = Time.now
            Marshal.load(Marshal.dump(t)).nsec == t.nsec
            "#,
        // Time carrying a user ivar round-trips it, without leaking the
        // internal :offset/:zone ivars.
        r#"
            t = Time.now
            t.instance_variable_set(:@foo, "bar")
            r = Marshal.load(Marshal.dump(t))
            [r.instance_variable_get(:@foo), r.instance_variables.include?(:@zone)]
            "#,
        r#"
            Marshal.load(Marshal.dump(Time.now)).instance_variables.empty?
            "#,
        // A UTC time also keeps its nanoseconds (Utc branch of the loader).
        r#"
            t = Time.now.utc
            r = Marshal.load(Marshal.dump(t))
            [r.utc?, r.nsec == t.nsec]
            "#,
    ]);
}

#[test]
fn marshal_multibyte_class_name() {
    // A class/module whose name has non-ASCII bytes is dumped with an
    // 'I' encoding wrapper (`I c … :E T`) and round-trips.
    run_test(
        r#"
            module MBSpec; end
            name = "WideあClass"
            MBSpec.const_set(name, Class.new)
            k = MBSpec.const_get(name)
            Marshal.dump(k).bytes
            "#,
    );
    run_test(
        r#"
            module MBSpec2; end
            name = "Wideあmod"
            MBSpec2.const_set(name, Module.new)
            m = MBSpec2.const_get(name)
            Marshal.load(Marshal.dump(m)).equal?(m)
            "#,
    );
}

#[test]
fn marshal_compare_by_identity() {
    // A compare_by_identity hash is marked with a `C :Hash` wrapper
    // and reloads with the flag set.
    run_test(r#"Marshal.dump({a: 1}.compare_by_identity).bytes"#);
    run_test(
        r#"
            h = {a: 1}.compare_by_identity
            Marshal.load(Marshal.dump(h)).compare_by_identity?
            "#,
    );
    run_test(
        r#"
            class HCbi < Hash; end
            h = HCbi.new
            h[:a] = 1
            h.compare_by_identity
            r = Marshal.load(Marshal.dump(h))
            [r.class.to_s, r.compare_by_identity?]
            "#,
    );
}

#[test]
fn marshal_class_module_ref_errors() {
    // A 'c' (class) tag naming a Module — or an 'm' tag naming a
    // Class — raises ArgumentError, as in CRuby.
    run_test_error(r#"Marshal.load("\x04\bc\vKernel")"#);
    run_test_error(r#"Marshal.load("\x04\bm\vString")"#);
}

#[test]
fn marshal_object_non_ascii_ivar() {
    run_tests(&[
        // An instance-variable name with non-ASCII bytes is written as an
        // encoding-wrapped symbol key and read back through `read_symbol`.
        r#"
            o = Object.new
            ivar = "@é".dup.force_encoding("UTF-8").to_sym
            o.instance_variable_set(ivar, 1)
            Marshal.dump(o).bytes
            "#,
        r#"
            o = Object.new
            ivar = "@é".dup.force_encoding("UTF-8").to_sym
            o.instance_variable_set(ivar, 1)
            r = Marshal.load(Marshal.dump(o))
            [r.instance_variables.map(&:to_s), r.instance_variable_get(ivar)]
            "#,
    ]);
}

#[test]
fn marshal_extended_nested_module() {
    // An object extended by a namespaced module round-trips (the 'e'
    // reader resolves the `::` path).
    run_test(
        r#"
            module MNs; module Ext; end; end
            o = Object.new
            o.extend(MNs::Ext)
            r = Marshal.load(Marshal.dump(o))
            r.singleton_class.include?(MNs::Ext)
            "#,
    );
    // An anonymous Range subclass cannot be dumped.
    run_test_error(r#"Marshal.dump(Class.new(Range).new(1, 2))"#);
}

#[test]
fn marshal_symbol_encoding() {
    run_tests(&[
        // A UTF-8 symbol carries an encoding ivar; a binary one does not.
        r#"Marshal.dump("→".to_sym).bytes"#,
        r#"Marshal.dump("→".dup.force_encoding("binary").to_sym).bytes"#,
        r#"Marshal.dump([:"→", :"→"]).bytes"#,
        r#"Marshal.load(Marshal.dump("→".to_sym)).to_s"#,
    ]);
}

#[test]
fn marshal_hash_default() {
    // A hash with a default value dumps with the '}' tag and the
    // default survives a round-trip.
    run_test(r#"Marshal.dump(Hash.new(0)).bytes"#);
    run_test(
        r#"
            h = Hash.new(7)
            h[:a] = 1
            r = Marshal.load(Marshal.dump(h))
            [r[:a], r[:missing]]
            "#,
    );
}

#[test]
fn marshal_dump_anonymous_errors() {
    // Anonymous classes / modules cannot be dumped.
    run_test_error(r#"Marshal.dump(Class.new(Object).new)"#);
    run_test_error(r#"Marshal.dump(Class.new(Array).new)"#);
    run_test_error(
        r#"
            o = Object.new
            o.extend(Module.new)
            Marshal.dump(o)
            "#,
    );
}

#[test]
fn marshal_freeze_subclass_with_ivars() {
    // freeze: true must freeze a built-in subclass instance that also
    // carries instance variables (the ivars are applied before the
    // freeze takes effect).
    run_test(
        r#"
            class US < String; end
            s = US.new("x")
            s.instance_variable_set(:@foo, "bar")
            r = Marshal.load(Marshal.dump(s), freeze: true)
            [r.class.to_s, r.frozen?, r.instance_variable_get(:@foo)]
            "#,
    );
}

#[test]
fn marshal_nested_builtin_subclass() {
    // The 'C' (user-class) tag names its class by *qualified path*,
    // like every other tag that names one. Resolving it as a single
    // constant on Object made a nested subclass of a built-in fail to
    // load — `Marshal.load` raised `undefined class/module` on a dump
    // monoruby had just written. `ActiveSupport::SafeBuffer` is that
    // shape, so every Rails fragment cache missed on every read.
    run_test(
        r#"
            module MNs
              class MStr < String; end
              class MAry < Array; end
              class MHsh < Hash; end
            end
            s = Marshal.load(Marshal.dump(MNs::MStr.new("x")))
            a = Marshal.load(Marshal.dump(MNs::MAry.new([1, 2])))
            h = MNs::MHsh.new
            h[:k] = :v
            h2 = Marshal.load(Marshal.dump(h))
            [s.class.to_s, s, a.class.to_s, a.to_a, h2.class.to_s, h2[:k]]
            "#,
    );
    // Doubly nested, and a subclass of a subclass, both by path.
    run_test(
        r#"
            module MOuter
              module MInner
                class Deep < String; end
              end
            end
            class MSub < MOuter::MInner::Deep; end
            d = Marshal.load(Marshal.dump(MOuter::MInner::Deep.new("d")))
            u = Marshal.load(Marshal.dump(MSub.new("u")))
            [d.class.to_s, d, u.class.to_s, u]
            "#,
    );
}

#[test]
fn marshal_user_class_type_mismatch() {
    // Resolving the 'C' tag's qualified path (above) made the
    // constant it names reachable again — and with it a dump whose
    // class no longer has the payload's shape, because the constant
    // was reassigned between dump and load. Retagging a Hash as an
    // Array subclass left an RValue whose class said Array over
    // storage that was a Hash, so the next `Array#size` on it read
    // the wrong union arm and aborted the process. CRuby raises
    // `ArgumentError: dump format error (user class)`; so does this.
    run_test(
        r#"
            module MSwap
              def self.set(k)
                send(:remove_const, :Swapped) if const_defined?(:Swapped, false)
                const_set(:Swapped, k)
              end
            end
            MSwap.set(Class.new(Hash))
            data = Marshal.dump(MSwap::Swapped.new)
            out = []
            [Class.new(Array), Class.new(String), Class.new].each do |k|
              MSwap.set(k)
              begin
                Marshal.load(data)
                out << :loaded
              rescue ArgumentError => e
                out << e.message
              end
            end
            out
            "#,
    );
    // The pairing the tag exists for still loads: same shape, and a
    // subclass of the payload's own class.
    run_test(
        r#"
            class MKeep < Hash; end
            h = MKeep.new
            h[:k] = :v
            r = Marshal.load(Marshal.dump(h))
            [r.class.to_s, r[:k]]
            "#,
    );
}

#[test]
fn marshal_exception() {
    // Exceptions serialize as generic 'o' objects with :mesg / :bt
    // ivars (plus any user ivars) and round-trip.
    run_test(r#"Marshal.dump(Exception.new).bytes"#);
    run_test(r#"Marshal.dump(Exception.new("foo")).bytes"#);
    run_test(
        r#"
            e = RuntimeError.new("boom")
            r = Marshal.load(Marshal.dump(e))
            [r.class.to_s, r.message]
            "#,
    );
    run_test(
        r#"
            e = Exception.new("x")
            e.instance_variable_set(:@ivar, 7)
            Marshal.dump(e).bytes
            "#,
    );
    run_test(
        r#"
            e = Exception.new
            r = Marshal.load(Marshal.dump([e, e]))
            r[0].equal?(r[1])
            "#,
    );
    // Anonymous exception subclass cannot be dumped.
    run_test_error(r#"Marshal.dump(Class.new(Exception).new)"#);
}

#[test]
fn marshal_singleton() {
    // An object that merely *has* a singleton class (created by calling
    // `singleton_class`, with no singleton methods or ivars) dumps as a
    // plain object.
    run_test(
        r#"
            o = Object.new
            o.singleton_class
            Marshal.dump(o).bytes
            "#,
    );
    run_test(
        r#"
            o = Object.new
            o.singleton_class
            Marshal.load(Marshal.dump(o)).class == Object
            "#,
    );
    // A singleton method makes the object undumpable.
    run_test_error(
        r#"
            o = Object.new
            def o.foo; end
            Marshal.dump(o)
            "#,
    );
    // A singleton-class instance variable likewise.
    run_test_error(
        r#"
            o = Object.new
            class << o
              @v = 1
            end
            Marshal.dump(o)
            "#,
    );
    // The singleton class itself cannot be dumped.
    run_test_error(r#"Marshal.dump(class << Object.new; self; end)"#);
    // `extend`ed modules keep dumping via the 'e' wrapper — a singleton
    // class whose methods live on an iclass is not "singleton state".
    run_test(
        r#"
            module MarshalSingletonExt; def hi; end; end
            o = Object.new
            o.extend(MarshalSingletonExt)
            Marshal.dump(o).bytes
            "#,
    );
    run_test(
        r#"
            module MarshalSingletonExt2; def hi; end; end
            o = Object.new
            o.extend(MarshalSingletonExt2)
            Marshal.load(Marshal.dump(o)).singleton_class.include?(MarshalSingletonExt2)
            "#,
    );
}

#[test]
fn marshal_rational_complex() {
    run_tests(&[
        // Rational / Complex serialize via the 'U' (marshal_dump) tag and
        // round-trip through their Kernel constructors.
        r#"Marshal.dump(Rational(2, 3)).bytes"#,
        r#"Marshal.dump(Complex(2, 5)).bytes"#,
        r#"Marshal.load(Marshal.dump(Rational(2, 3)))"#,
        r#"Marshal.load(Marshal.dump(Complex(2, 5)))"#,
        r#"
            r = Rational(2, 3)
            Marshal.load(Marshal.dump([r, r]))
            "#,
    ]);
}

#[test]
fn marshal_dump_string_encoding() {
    run_tests(&[
        // US-ASCII strings carry a `:E false` ivar; UTF-8 carries
        // `:E true`; binary strings carry no ivar.
        r#"Marshal.dump("abc".force_encoding("US-ASCII")).bytes"#,
        r#"Marshal.dump("abc".force_encoding("BINARY")).bytes"#,
        r#"Marshal.dump("abc").bytes"#,
        r#"
            s = Marshal.load(Marshal.dump("abc".force_encoding("US-ASCII")))
            s.encoding.to_s
            "#,
    ]);
}

#[test]
fn marshal_dump_object_links() {
    run_tests(&[
        // Repeated non-immediate objects share one link slot.
        r#"
            s = "string"
            Marshal.dump([s, s]).bytes
            "#,
        r#"
            s = "abc"
            a = Marshal.load(Marshal.dump([s, s]))
            a[0].equal?(a[1])
            "#,
        r#"
            a = [1]
            arr = Marshal.load(Marshal.dump([a, a, a]))
            [arr[0].equal?(arr[1]), arr[1].equal?(arr[2])]
            "#,
    ]);
}

#[test]
fn marshal_range_roundtrip() {
    // A Range reconstructed from the 'o' format should behave as a
    // real Range (responds to begin/end/exclude_end?).
    run_tests(&[
        r#"
            r = Marshal.load(Marshal.dump(1..10))
            [r.class.to_s, r.begin, r.end, r.exclude_end?]
            "#,
        r#"
            r = Marshal.load(Marshal.dump(1...10))
            [r.begin, r.end, r.exclude_end?]
            "#,
    ]);
}

#[test]
fn data_define_basic() {
    // Data.define returns a class with attribute readers for each
    // given field name.
    run_test(
        r#"
            klass = Data.define(:a, :b)
            inst = klass.new(1, 2)
            [inst.a, inst.b]
            "#,
    );
    run_test(r#"Data.define.is_a?(Class)"#);
}

#[test]
fn marshal_version_constants() {
    run_tests(&[
        r##"Marshal::MAJOR_VERSION"##,
        r##"Marshal::MINOR_VERSION"##,
        r##"[Marshal::MAJOR_VERSION, Marshal::MINOR_VERSION]"##,
    ]);
}
#[test]
fn undumpable_receivers() {
    // A hash with a default *proc* has no wire form, and the thread
    // primitives carry native state CRuby refuses to dump — each
    // with its own wording.
    run_tests(&[
        r#"h = Hash.new { |hh, k| k }; (Marshal.dump(h) rescue [$!.class, $!.message])"#,
        r#"(Marshal.dump(Mutex.new) rescue [$!.class, $!.message])"#,
        r#"(Marshal.dump(Thread::Queue.new) rescue [$!.class, $!.message])"#,
        r#"(Marshal.dump(Thread::SizedQueue.new(1)) rescue [$!.class, $!.message])"#,
        r#"(Marshal.dump(Thread::ConditionVariable.new) rescue [$!.class, $!.message])"#,
        // A hash with a default *value* still round-trips.
        r#"h = Hash.new(7); h[:a] = 1; l = Marshal.load(Marshal.dump(h)); [l, l[:zz], l.default]"#,
        r#"l = Marshal.load(Marshal.dump({a: 1, b: [2]})); l"#,
    ]);
}

#[test]
fn dump_depth_limit_and_object_table_slots() {
    // `Marshal.dump(obj, limit)`'s second argument was parsed and
    // then ignored. A fixnum too big for the 30-bit wire form goes
    // out as a bignum and — unlike a fixnum — takes a slot in the
    // object table, so every later link index shifts by one.
    // A BINARY Regexp carries no encoding ivar (and so no `I`
    // wrapper), a bare `/` payload loads back as BINARY rather than
    // US-ASCII, and both a Regexp and an ivar-carrying String take
    // their link slot *before* their ivars: without that a dump
    // holding the same Regexp twice failed to load outright, and one
    // holding a String with an object ivar loaded back with that
    // object in the String's place.
    run_test_once(
        r##"
            r = []
            h = {'one' => {'two' => {'three' => 0}}}
            [[h, 3], [[h], 4], [[], 0], [[[[]]], 1]].each do |o, l|
              begin
                Marshal.dump(o, l)
                r << :no_raise
              rescue => e
                r << [e.class, e.message]
              end
            end
            r << Marshal.dump(h, 10).bytesize
            obj = Object.new
            r << Marshal.dump([obj, obj])
            r << Marshal.dump([2**64, obj, obj])
            r << Marshal.dump([2**48, obj, obj])
            r << Marshal.dump([2**32, obj, obj])
            o = Regexp.new("".dup.force_encoding("binary"), Regexp::FIXEDENCODING)
            r << Marshal.dump(o)
            r << Marshal.load(Marshal.dump(o)).source.encoding.to_s
            so = Regexp.new("a".encode("utf-32le"))
            lo = Marshal.load(Marshal.dump(so))
            r << [lo.encoding.to_s, lo.source.bytes]
            q = /a/
            r << Marshal.load(Marshal.dump([q, q])).map(&:source)
            s = +"x"
            s.instance_variable_set(:@a, Object.new)
            l = Marshal.load(Marshal.dump([s, s]))
            r << [l[0], l[1], l[0].equal?(l[1])]
            r
            "##,
    );
}

#[test]
fn load_from_a_reader_and_dump_to_a_port() {
    // `Marshal.load` took only a String: an IO — a `StringIO`, a
    // `File` — raised "no implicit conversion". CRuby accepts any
    // reader with `#getbyte` and `#read`, puts it in binary mode
    // first, and reports a stream that has nothing left with
    // `EOFError` rather than "marshal data too short". `Marshal.dump`
    // likewise calls `#binmode` on a port that has one, and a
    // `StringIO` (a T_DATA in CRuby) is not dumpable at all.
    run_test_once(
        r##"
            require 'stringio'
            r = []
            r << Marshal.load(StringIO.new(Marshal.dump("a string")))
            io = StringIO.new("\x04\b:\vsymbol")
            def io.binmode; raise "binmode"; end
            begin; Marshal.load(io); r << :no_raise; rescue => e; r << [e.class, e.message]; end
            begin
              Marshal.load(StringIO.new(""))
              r << :no_raise
            rescue => e
              r << [e.class, e.message]
            end
            [123, nil, :sym, Object.new, "", "\x04"].each do |x|
              begin; Marshal.load(x); r << :no_raise; rescue => e; r << [e.class, e.message]; end
            end
            begin; Marshal.dump(StringIO.new); r << :no_raise; rescue => e; r << [e.class, e.message]; end
            class MarshalPort
              attr_reader :binmodes
              def initialize; @binmodes = 0; @buf = +""; end
              def write(s); @buf << s; end
              def binmode; @binmodes += 1; end
            end
            w = MarshalPort.new
            r << Marshal.dump("test", w).equal?(w)
            r << w.binmodes
            class MarshalToStr; def to_str; Marshal.dump(42); end; end
            r << Marshal.load(MarshalToStr.new)
            r
            "##,
    );
}

#[test]
fn load_freezing_and_data_values() {
    // A `Data` a load rebuilds is frozen (a `Struct` is not), and
    // `freeze: true` hands back *interned* Strings so two equal ones
    // are the same object. Interning must skip a String that is
    // about to become a built-in subclass instance (`'C'`) or to
    // take instance variables — it would otherwise re-class or
    // decorate an object shared out of the fstring table.
    run_test_once(
        r##"
            D = Data.define(:a)
            S = Struct.new(:b)
            r = []
            r << Marshal.load(Marshal.dump(D.new(1))).frozen?
            r << Marshal.load(Marshal.dump(S.new(1))).frozen?
            ob = Marshal.load(Marshal.dump(["foo" + "bar", "foobar"]), freeze: true)
            r << [ob[0].equal?(ob[1]), ob[0].frozen?]
            class US < String; end
            u = US.new("x")
            u.instance_variable_set(:@foo, "bar")
            lu = Marshal.load(Marshal.dump(u), freeze: true)
            r << [lu.class.to_s, lu.frozen?, lu.instance_variable_get(:@foo), lu]
            s = +"x"
            s.instance_variable_set(:@a, 1)
            l = Marshal.load(Marshal.dump([s, +"x"]), freeze: true)
            r << [l[0].equal?(l[1]), l[0].frozen?, l[0].instance_variable_get(:@a)]
            r << Marshal.load(Marshal.dump("bin".b), freeze: true).encoding.to_s
            r
            "##,
    );
}

#[test]
fn user_defined_dump_payload_ivars() {
    // A String returned by `#_dump` may carry instance variables of
    // its own. They were dropped: only the payload's encoding ever
    // reached the wire. CRuby writes them in the same `I` block
    // (encoding first) and indexes their values in the object table
    // *before* the object itself — so a later back-reference to the
    // object is one index higher than it used to be here.
    run_test_once(
        r##"
            class MarshalDumpIvar
              def _dump(depth)
                s = +"<dump>"
                s.instance_variable_set(:@foo, "bar")
                s
              end
              def self._load(str) = new
            end
            class MarshalDumpIvarShared
              def initialize(s, v); @s = s; @v = v; end
              def _dump(depth)
                s = @s.dup
                s.instance_variable_set(:@foo, @v)
                s
              end
              def self._load(str) = new(str, nil)
            end
            class MarshalDumpPlain
              def _dump(depth) = "plain".b
              def self._load(str) = new
            end
            r = []
            a = MarshalDumpIvar.new
            r << Marshal.dump([a, a])
            value = "<foo>"
            obj = MarshalDumpIvarShared.new(+"string", value)
            r << Marshal.dump([obj, obj, value])
            # No ivars and a BINARY payload: no `I` wrapper at all.
            r << Marshal.dump(MarshalDumpPlain.new)
            r << Marshal.load(Marshal.dump(a)).class.to_s
            r
            "##,
    );
}

#[test]
fn load_proc_and_object_links() {
    // `Marshal.load(src, proc)` fires the proc where an object is
    // *built*, and again for each back-reference to it — except a
    // reference to something the user protocol built (`'u'` /
    // `'U'`), which CRuby hands over once however often it occurs.
    // monoruby fired it for every occurrence of everything, so a
    // `#_dump` object appearing four times arrived four times.
    run_test_once(
        r##"
            class MProcUD
              def _dump(depth); "p".b; end
              def self._load(s); new; end
            end
            class MProcUM
              attr_reader :d
              def initialize(d = "x"); @d = d; end
              def marshal_dump; @d; end
              def marshal_load(o); @d = o; end
            end
            def tr(dump)
              n = []
              Marshal.load(dump, Proc.new { |o| n << o.class.to_s; o })
              n
            end
            r = []
            b = "x".b
            r << tr(Marshal.dump([b, b, b]))
            o = Object.new
            r << tr(Marshal.dump([o, o, o]))
            d = MProcUD.new
            r << tr(Marshal.dump([d, d, d]))
            u = MProcUM.new
            r << tr(Marshal.dump([u, u]))
            r << tr(Marshal.dump("hi"))
            r << tr(Marshal.dump([1, 2]))
            s = +"hi"
            r << tr(Marshal.dump([s, s]))
            r << tr(Marshal.dump({ k: 1 }))
            r
            "##,
    );
}

#[test]
fn exception_message_encoding_and_cause() {
    // The `:mesg` field carries the message String's *own* bytes and
    // encoding, so a BINARY message dumps as a bare string (no
    // `I…:E` wrapper) and loads back BINARY — it used to be rebuilt
    // as UTF-8 in both directions. `#cause` lives in the internal
    // `/cause` slot, which the generic ivar walk hides, so it needed
    // its own field: CRuby writes `:cause` only when one is set.
    run_test_once(
        r##"
            r = []
            e = Exception.new("foo".b)
            r << Marshal.dump(e)
            r << Marshal.load(Marshal.dump(e)).message.encoding.to_s
            r << Marshal.dump(Exception.new("foo"))
            e2 = Exception.new("foo".b)
            e2.set_backtrace(["foo/bar.rb:10".b])
            r << Marshal.dump(e2)
            e3 = Exception.new("foo".b)
            e3.instance_variable_set(:@ivar, 1)
            r << Marshal.dump(e3)
            r << Marshal.dump(Exception.new)
            begin
              begin
                raise StandardError, "the cause"
              rescue StandardError
                raise RuntimeError, "the consequence"
              end
            rescue RuntimeError => ex
              l = Marshal.load(Marshal.dump(ex))
              r << [l.class.name, l.message, l.cause.class.name, l.cause.message, l.cause.cause]
            end
            r << Marshal.load(Marshal.dump(Exception.new("foo"))).cause
            r
            "##,
    );
}

#[test]
fn marshal_extended_and_links() {
    run_test_once(
        r##"
            module MarshalExtMod; def ext_m = 1; end
            class MarshalExtUser
              attr_reader :seen
              def marshal_dump = :data
              def marshal_load(d) = (@seen = respond_to?(:ext_m))
            end
            r = []
            o = Marshal.load("\x04\be:\x12MarshalExtModU:\x13MarshalExtUser:\tdata")
            r << o.seen << o.is_a?(MarshalExtMod)
            t = Time.at(1_700_000_000, 123_456_789, :nsec)
            t1, t2 = Marshal.load(Marshal.dump([t, t]))
            r << t1.equal?(t2) << (t1 == t)
            r << (Marshal.load("\x04\be:\x16NonExistentModuleo:\vObject\x00") rescue [$!.class, $!.message])
            r << (Marshal.load("\x04\be:\vStringo:\vObject\x00") rescue [$!.class, $!.message])
            m = Module.new
            module m::N; end
            r << (Marshal.dump(m::N) rescue $!.message.sub(/0x\h+/, "X"))
            r << (Marshal.dump(Class.new) rescue $!.message.sub(/0x\h+/, "X"))
            r
            "##,
    );
}

/// `Marshal.dump` keeps what it writes, and what it is still to
/// write, reachable until it is done: what a `marshal_dump` answers,
/// a fresh `#backtrace`, and the rest of an object's instance
/// variables or an Array's / a Hash's elements once a nested
/// `marshal_dump` has taken them away. Each `marshal_dump` here
/// collects. A freed object's id stayed in the link table, and the
/// next one made in its cell was written as a link to it.
#[test]
fn marshal_dump_survives_collection_in_user_code() {
    run_test_once(
        r##"
            class MdGcA
              def initialize(n) = @n = n
              def marshal_dump = (GC.start; [@n, "s#{@n}"])
              def marshal_load(a) = @a = a
              attr_reader :a
            end
            class MdGcB
              def initialize(n) = @n = n
              def marshal_dump = (GC.start; $md_junk = Array.new(2000) { [_1] }; @n)
              def marshal_load(n) = @n = n
              def to_s = "B#{@n}"
            end
            class MdGcNested
              def initialize(n) = @n = n
              def marshal_dump = [MdGcB.new(1), "str#{@n}", MdGcB.new(2), [3, "x#{@n}"], {"k" => "v#{@n}"}]
              def marshal_load(a) = @a = a
              attr_reader :a
            end
            class MdGcTakeAway
              def initialize(&b) = @b = b
              def marshal_dump = (@b.call; GC.start; $md_junk = Array.new(2000) { "z" * 30 }; 0)
              def marshal_load(_) = nil
            end
            class MdGcErr < StandardError
              def backtrace = ["a:1", "b:2"].map { _1 + "" }
            end
            class MdGcHolder; end
            r = []
            r << Marshal.load(Marshal.dump((1..6).map { MdGcA.new(_1) })).map(&:a)
            r << Marshal.load(Marshal.dump(MdGcNested.new(99))).a.map { _1.is_a?(MdGcB) ? _1.to_s : _1 }
            r << Marshal.load(Marshal.dump(MdGcErr.new(MdGcB.new(3)))).backtrace
            h = MdGcHolder.new
            h.instance_variable_set(:@a, MdGcTakeAway.new { h.remove_instance_variable(:@b) })
            h.instance_variable_set(:@b, "bee" * 5)
            r << Marshal.load(Marshal.dump(h)).instance_variable_get(:@b)
            # CRuby refuses an Array changed while it is dumped, and writes
            # fewer pairs than it announced for such a Hash; monoruby writes
            # what they held. Either way nothing freed is read.
            arr = []
            arr << MdGcTakeAway.new { arr.clear }
            arr.concat((1..5).map { "str#{_1}" * 3 })
            r << begin
              Marshal.dump(arr)
              :dumped
            rescue RuntimeError
              :dumped
            end
            hsh = {a: MdGcTakeAway.new { hsh.clear }}
            5.times { |i| hsh["k#{i}" * 3] = "v#{i}" * 3 }
            Marshal.dump(hsh)
            r << :dumped
            r
            "##,
    );
}

/// `Marshal.load(source, proc)`: what the proc answers stands in for
/// what was read — a Hash key, an object's or a String's instance
/// variable — and stays reachable while the rest is read and the
/// proc, which collects here, runs again.
#[test]
fn marshal_load_proc_results_survive_collection() {
    run_test_once(
        r##"
            class MlGcFoo
              def initialize(a, b, c) = (@a = a; @b = b; @c = c)
              attr_reader :a, :b, :c
            end
            # A String the proc gets is replaced, unless it carries
            # instance variables, whose values are then replaced.
            pr = lambda do |x|
              GC.start
              junk = Array.new(20) { "j" * 40 }
              x.is_a?(String) && x.instance_variables.empty? ? x + "!" : x
            end
            s = "str".dup
            s.instance_variable_set(:@x, "one")
            s.instance_variable_set(:@y, "two")
            h = o = t = nil
            10.times do
              h = Marshal.load(Marshal.dump({"a" => "b", "c" => "d", "e" => "f"}), pr)
              o = Marshal.load(Marshal.dump(MlGcFoo.new("x", "y", "z")), pr)
              t = Marshal.load(Marshal.dump(s), pr)
            end
            [h, [o.a, o.b, o.c], [t, t.instance_variable_get(:@x), t.instance_variable_get(:@y)]]
            "##,
    );
}

/// `Marshal.dump` of an exception reads its fields, then calls its
/// `#backtrace`, which here initializes it again and collects. The
/// fields read before stay reachable, and are what is written, as
/// CRuby (which calls no `#backtrace`) writes them.
#[test]
fn marshal_dump_exception_fields_survive_reinitialize_in_backtrace() {
    run_test_once(
        r##"
            class MdBtKeyErr < KeyError
              def backtrace
                if $md_bt_reinit
                  $md_bt_reinit = false
                  send(:initialize, "m", receiver: Array.new(3) { "n" * 20 }, key: Array.new(3) { "k" * 20 })
                  GC.start
                  $md_junk = Array.new(20000) { ["j" * 30] }
                end
                super
              end
            end
            # Made in a method, so that no frame here holds the fields.
            def md_bt_key_err(i) = MdBtKeyErr.new("m", receiver: ["recv#{i}", "x"].map { _1 * 2 }, key: {"key#{i}" => [i]})
            r = []
            5.times do |i|
              $md_bt_reinit = true
              l = Marshal.load(Marshal.dump(md_bt_key_err(i)))
              r << [l.receiver, l.key, l.message]
            end
            r
            "##,
    );
}

/// A NameError the VM raised has its message written as a
/// `NameError::message`. The message is read before `#backtrace`
/// runs, together with the flags that choose that form, so a
/// `#backtrace` that gives the exception a message of another kind
/// cannot contradict them.
#[test]
fn marshal_dump_exception_message_read_before_backtrace() {
    run_test_once(
        r##"
            class NameError
              def backtrace
                if $md_bt_reinit_name
                  $md_bt_reinit_name = false
                  send(:initialize, 42)
                end
                super
              end
            end
            e = begin
              md_bt_undefined_name
            rescue NameError => ex
              ex
            end
            $md_bt_reinit_name = true
            l = Marshal.load(Marshal.dump(e))
            [l.class, l.message]
            "##,
    );
}

/// What an Array, a Hash or a Set held when its writing began is
/// held until it is written, a big one's (more than
/// `MARSHAL_SNAPSHOT_PUSH_MAX` values) by one Array: the first
/// value's `marshal_dump` replaces the rest with copies (for the Set,
/// takes them out of it) and collects. CRuby writes the copies (for
/// the Set, the members it gathered before it writes any), which are
/// equal to what was replaced.
#[test]
fn marshal_dump_holds_container_values_while_written() {
    run_test_once(
        r##"
            class MdGcSwap
              def initialize(&b) = @b = b
              def marshal_dump = (@b.call; GC.start; $md_junk = Array.new(2000) { "z" * 30 }; 0)
              def marshal_load(_) = nil
            end
            r = []
            [5, 300].each do |n|
              arr = [MdGcSwap.new { arr.map! { _1.is_a?(String) ? _1.dup : _1 } }]
              arr.concat((1..n).map { "a#{_1}" * 3 })
              r << Marshal.load(Marshal.dump(arr)).drop(1)
              hsh = {a: MdGcSwap.new { hsh.transform_values! { _1.is_a?(String) ? _1.dup : _1 } }}
              n.times { |i| hsh[i] = "v#{i}" * 3 }
              r << Marshal.load(Marshal.dump(hsh)).values.drop(1)
              set = Set[MdGcSwap.new { set.clear }]
              n.times { |i| set << "m#{i}" * 3 }
              r << Marshal.load(Marshal.dump(set)).grep(String)
            end
            r.map { [_1.size, _1.first, _1.last, _1.uniq.size] }
            "##,
    );
}

/// An object written through its `_dump` takes its link slot only
/// after the ivars of the String `_dump` answered (CRuby's
/// TYPE_USERDEF), so while those are written nothing but the dump
/// holds an object a `marshal_dump` made: here one of them collects.
/// Freed, the object's cell went to another, which was then written
/// as a link to it.
#[test]
fn marshal_dump_holds_userdef_object_while_written() {
    run_test_once(
        r##"
            class MdGcCollect
              def marshal_dump = (GC.start; $md_junk = Array.new(2000) { MdGcUd.allocate }; 0)
              def marshal_load(_) = nil
            end
            class MdGcUd
              def initialize(n) = @n = n
              attr_reader :n
              def _dump(_)
                s = "ud#{@n}".dup
                s.instance_variable_set(:@g, MdGcCollect.new)
                s
              end
              def self._load(s) = new(s.to_s)
            end
            class MdGcWrap
              def initialize(n) = @n = n
              def marshal_dump = MdGcUd.new(@n)
              def marshal_load(ud) = @ud = ud
              attr_reader :ud
            end
            r = []
            3.times do
              ws = (1..6).map { MdGcWrap.new(_1) }
              r << Marshal.load(Marshal.dump(ws + ws)).map { _1.ud.n }
            end
            r.uniq
            "##,
    );
}

/// A Struct class's members Array is an ordinary one too, which
/// `ObjectSpace.each_object` finds. A member's `marshal_dump` grows
/// it, moving its buffer, while the dump walked the member names
/// through a borrow of the old one: it read garbage and panicked
/// (`try_symbol().unwrap()`), with no collection needed. The names
/// are now read out before the walk. CRuby's members Array is
/// hidden, so it grows nothing. Only the dump is compared: here the
/// grown Array is the class's members from then on, so a load of the
/// dump would see a struct of another size.
#[test]
fn marshal_dump_struct_members_grown_by_ruby() {
    run_test_once(
        r##"
            class MdGrowMembers
              def marshal_dump
                ObjectSpace.each_object(Array) do |a|
                  a.concat(Array.new(64) { :pad }) if !a.frozen? && a.size == 2 && a[0] == :a && a[1] == :b
                end
                1
              end
              def marshal_load(x) = nil
            end
            r = 3.times.map do |i|
              s = Object.const_set("MdGrowMembers#{i}", Struct.new(:a, :b))
              d = Marshal.dump(s.new(MdGrowMembers.new, "bee"))
              d.sub(/MdGrowMembers\d/, "MdGrowMembers").unpack1("H*")
            end
            r.uniq
            "##,
    );
}

/// The Array a big container's values are held by while it is
/// written is an ordinary one, which `ObjectSpace.each_object` finds.
/// The first value's `marshal_dump` grows every Array of the
/// container's size it finds, which moves that one's buffer, and
/// collects: the walk read the rest through a borrow of the old
/// buffer, freed by then. CRuby has no such Array, so it grows none
/// of its own.
#[test]
fn marshal_dump_snapshot_grown_by_ruby() {
    run_test_once(
        r##"
            class MdEoGrow
              def initialize(n) = @n = n
              def marshal_dump
                ObjectSpace.each_object(Array) do |a|
                  a.concat(Array.new(50000, 7)) if a.size == @n && !a.equal?($md_eo_arr) && !a.frozen?
                end
                GC.start
                $md_junk = Array.new(20000) { "j" * 30 }
                0
              end
              def marshal_load(_) = nil
            end
            r = []
            3.times do
              $md_eo_arr = [MdEoGrow.new(301)] + (1..300).map { "s#{_1}" * 3 }
              l = Marshal.load(Marshal.dump($md_eo_arr))
              r << [l.size, l[1], l[-1]]
              h = {MdEoGrow.new(302) => 1}
              150.times { |i| h["k#{i}"] = "v#{i}" }
              l = Marshal.load(Marshal.dump(h))
              r << [l.size, l.keys.last, l.values.last]
              s = Set[MdEoGrow.new(301)]
              300.times { |i| s << "m#{i}" }
              l = Marshal.load(Marshal.dump(s))
              r << [l.size, l.to_a.last]
            end
            r.uniq
            "##,
    );
}

/// The same Array, emptied instead, after the first value's
/// `marshal_dump` has replaced the rest of the container's values
/// with copies, so that only that Array held them; then it collects.
/// The walk went on with the values it had been holding, freed by
/// then. Now a value Ruby took out of the Array is written as nil;
/// CRuby, which finds no such Array, writes the copies.
#[test]
fn marshal_dump_snapshot_emptied_by_ruby() {
    run_test_once(
        r##"
            class MdEoEmpty
              def initialize(&b) = @b = b
              def marshal_dump
                @b.call
                ObjectSpace.each_object(Array) { |a| a.clear if a.size == 301 && !a.equal?($md_eo_arr) && !a.frozen? }
                GC.start
                $md_junk = Array.new(20000) { "j" * 30 }
                0
              end
              def marshal_load(_) = nil
            end
            r = []
            3.times do
              $md_eo_arr = [MdEoEmpty.new { $md_eo_arr.map! { String === _1 ? _1.dup : _1 } }] + (1..300).map { "s#{_1}" * 3 }
              l = Marshal.load(Marshal.dump($md_eo_arr))
              r << [l.size, l.drop(1).all? { _1.nil? || (String === _1 && _1.start_with?("s")) }]
            end
            r.uniq
            "##,
    );
}

/// The link table and the Array a big container's values are held by
/// are ordinary Arrays, which `ObjectSpace.each_object` finds. A
/// `marshal_dump` freezes each and keeps a slice of it: a frozen
/// Array is the root of the slices taken of it, which view its
/// buffer. The dump then moved the link table's buffer as it grew,
/// and freed the other's once the container was written, so the
/// slices read freed memory after the collection that follows. In
/// CRuby neither is found, and the slices stay nil.
#[test]
fn marshal_dump_tables_frozen_by_ruby() {
    run_test_once(
        r##"
            class MdEoFreeze
              def initialize(&b) = @b = b
              def marshal_dump
                ObjectSpace.each_object(Array) { |a| @b.call(a) if !a.frozen? && !a.equal?($md_eo_root) }
                0
              end
              def marshal_load(_) = nil
            end
            r = []
            3.times do
              $md_eo_sv = $md_eo_lv = nil
              e1 = MdEoFreeze.new { |a| ($md_eo_sv = a.freeze[0, a.size]) if a.size == 342 && a[0].equal?(e1) }
              e2 = MdEoFreeze.new { |a| ($md_eo_lv = a.freeze[0, a.size]) if a.size >= 16 && a[0].equal?($md_eo_root) }
              $md_eo_root = [e1] + (1..40).map { "s#{_1}" * 2 } + [e2] + (1..300).map { "t#{_1}" * 2 }
              size = Marshal.load(Marshal.dump($md_eo_root)).size
              GC.start
              $md_junk = Array.new(20000) { "j" * 30 }
              sv = $md_eo_sv.nil? || ($md_eo_sv.size == 342 && $md_eo_sv.all? { MdEoFreeze === _1 || String === _1 })
              lv = $md_eo_lv.nil? || $md_eo_lv.all? { _1.equal?($md_eo_root) || MdEoFreeze === _1 || String === _1 }
              r << [size, sv, lv]
            end
            r.uniq
            "##,
    );
}

/// `Marshal.load(source, proc)`: an answer of the proc that stands in
/// for a Hash key is held while the value is read, whose
/// `marshal_load` empties every Array holding such an answer that
/// `ObjectSpace.each_object` finds, and collects. The load held the
/// answers in one of those. An answer that is the value itself is
/// held by the link table.
#[test]
fn marshal_load_holds_proc_answers_out_of_ruby_reach() {
    run_test_once(
        r##"
            class MlEoKey
              def initialize(s) = @s = s
              attr_reader :s
              def hash = @s.hash
              def eql?(o) = o.is_a?(MlEoKey) && o.s == @s
            end
            class MlEoVal
              def marshal_dump = 0
              def marshal_load(_)
                ObjectSpace.each_object(Array) { |a| a.clear if !a.frozen? && a.any? { MlEoKey === _1 } }
                GC.start
                $ml_junk = Array.new(20000) { "j" * 30 }
              end
            end
            r = []
            3.times do
              d = Marshal.dump({"a" => MlEoVal.new, "b" => MlEoVal.new})
              h = Marshal.load(d, ->(x) { String === x && x.size == 1 ? MlEoKey.new(x * 2) : x })
              r << h.keys.map { _1.is_a?(MlEoKey) ? _1.s : _1.class }
              r << Marshal.load(d, ->(x) { x }).keys
            end
            r.uniq
            "##,
    );
}

/// What the malformed-data tests run each case through: the value and
/// the message of the exception as `inspect` shows them.
const MALFORMED_PRELUDE: &str = r##"
    class MfObj; end
    class MfSub < String; end
    MfStruct = Struct.new(:a)
    class MfPrivLoad; class << self; private def _load(s) = [s]; end; end
    class MfNoLoad; def self._load(s) = [s]; def self.respond_to?(n, all) = false; end
    class MfOneArg; def marshal_load(v) = @v = v; def respond_to?(n) = true; end
    class MfMissing; def method_missing(n, *a) = @v = [n, a]; def respond_to_missing?(n, all) = true; end
    def mf(s)
      r = Marshal.load("\x04\x08".b + s.b)
      r.inspect.gsub(/0x\h+/, "")
    rescue Exception => e
      "#{e.class}: #{e.message}"
    end
    def mf_name(tag, name) = tag.b + (name.bytesize + 5).chr + name.b
"##;

/// A Float's text is read as `strtod` reads it: the number it starts
/// with, whatever follows (#3006).
#[test]
fn marshal_load_float_text() {
    run_test_with_prelude(
        r##"
        ["abc", "1.5x", "0x3", "", "\xff", "1.5\xff", "0x", "0x1p3", "0x1.8p1", "-0x3", "-0x", "0X10",
         "0x1P-2", "0x1p+2", "0x1.", "0x.8", "0x1p", "0x1_0", "+1.5", "+", "-", ".", " 1.5", "\v3",
         "1e", "1e+", "1e5x", "1e400", "1_000", "_1", ".5", "5.", "-.5", "1.e", "inf", "-inf", "nan",
         "+inf", "Inf", "infinity", "NaN", "-nan", "-0", "0", "1.5 2", "1.2.3", "--1", "1-2", "\0"]
          .map { |t| mf(mf_name("f", t)) }
        "##,
        MALFORMED_PRELUDE,
    );
}

/// Lengths and counts below zero, and past what the data holds: the
/// first aborted the process.
#[test]
fn marshal_load_bad_lengths() {
    run_test_with_prelude(
        r##"
        ["l+\xfa", "\"\xfa", "[\xfa", ":\xfa", "{\xfa", "}\xfa", "f\xfa", "/\xfa\x00", "c\xfa",
         "u:\x0fMfPrivLoad\xfa", "o:\x0aMfObj\xfa", "S:\x0dMfStruct\xfa", "I\"\x06a\xfa",
         "\"\x04\xff\xff\xff\xff", "[\x04\x00\x00\x00\x01i\x06", "i\x04\xff\xff\xff\xff",
         "i\xfc\x00\x00\x00\x00", "l*\x06\x01\x00"].map { |s| mf(s) }
        "##,
        MALFORMED_PRELUDE,
    );
}

/// Where a symbol is expected, and links that lead nowhere (#3006).
#[test]
fn marshal_load_bad_symbols_and_links() {
    run_test_with_prelude(
        r##"
        ["o;\x06\x00", "o;\xfa\x00", ";\x00", "[\x07:\x06a;\x06", "@\x0a", "@\xfa", "S;\x06\x00",
         "oI\"\x06a\x00\x00", "oIi\x06\x00\x00", "oI@\x00\x00", "oI0\x00\x00", "oI",
         "oII\"", "oI;\x00\x00", "oII:\x0aMfObj\x06:\x06ET\x00", "o\"\x06a\x00",
         "o:\x0aMfObj\x06\"\x07@xi\x06", "o:\x0aMfObj\x06;\x0ei\x06"].map { |s| mf(s) }
        "##,
        MALFORMED_PRELUDE,
    );
}

/// The class a record names: one that does not resolve, and one the
/// record cannot be of (#3006). An `o` of a class with storage of its
/// own made a broken object, whose methods aborted the process.
#[test]
fn marshal_load_bad_classes() {
    run_test_with_prelude(
        r##"
        names = ["\xff", "a\xff", "MfObj\xff", "\u{e4}", "", "#<C", "MfObj::", "::MfObj", "MfObj::X", "Nope::X",
                 "MfObj:X", "MfObj:::X", "MfObj\0", "MfObj\t\x01\x7f", "Kernel::", "MfObj::\xff"]
        res = names.map { |n| [mf(mf_name("c", n)), mf(mf_name("m", n)), mf(mf_name("o:", n) + "\x00".b)] }
        res << ["\u{c4}", "X\u{1f600}", "X\u{2028}", "X\u{e4}\u{7}\u{1}\u{1f600}\n", "MfObj::\u{c4}"].map { |n|
          [mf(mf_name("oI:", n) + "\x06:\x06ET\x00".b), mf(mf_name("Ic", n) + "\x06:\x06ET".b)]
        }
        classes = %w[Array String Hash Regexp Time IO Class Module MfStruct Integer Float Symbol NilClass
                     TrueClass Proc Method UnboundMethod Struct MatchData]
        res << classes.map { |c| [mf(mf_name("o:", c) + "\x00".b), mf(mf_name("C:", c) + "/\x06a\x00".b)] }
        res << [mf("o:\x0aArray"), mf("C:\x09Nope"), mf("C:\x0cIntegeri\x06")]
        res
        "##,
        MALFORMED_PRELUDE,
    );
}

/// `_load` and `marshal_load` are asked for with `respond_to?` before
/// they are called.
#[test]
fn marshal_load_user_protocol_missing() {
    run_test_with_prelude(
        r##"
        res = %w[MfObj MfSub Array Integer MfPrivLoad MfNoLoad Time].map { |c| mf(mf_name("u:", c) + "\x06a".b) }
        res += %w[MfObj Array MfSub MfOneArg MfMissing Random].map { |c| mf(mf_name("U:", c) + "i\x06".b) }
        res << mf("U:\x0aMfObj")
        %w[Complex Rational].each do |c|
          ["i\x06", "0", "\"\x06a", "[\x00", "[\x06i\x06", "[\x08i\x06i\x07i\x08", "[\x07i\x06i\x07"].each do |v|
            res << mf(mf_name("U:", c) + v.b)
          end
        end
        res << mf("U:\x0dRational[\x07f\x081.5i\x06") << mf("U:\x0dRational[\x07i\x06i\x00")
        res << mf("U:\x0cComplex[\x07f\x081.5U:\x0dRational[\x07i\x06i\x07")
        res
        "##,
        MALFORMED_PRELUDE,
    );
}

/// The parts of a Complex are not converted. CRuby makes the number and
/// fails when it is used.
#[test]
fn marshal_load_complex_of_non_reals() {
    run_test_error(r##"Marshal.load("\x04\x08U:\x0cComplex[\x07\"\x061\"\x062".b)"##);
}

/// Data that ends in the middle of a value (at a tag byte, inside a
/// counted payload), and a tag that cannot start a Symbol where one is
/// due.
#[test]
fn marshal_load_cut_and_mistagged_data() {
    run_test_once(
        r##"
            ["[", "[\x07i\x06", "\"\x0aab", "o0\x00"].map do |s|
              Marshal.load("\x04\x08".b + s.b)
            rescue ArgumentError => e
              [e.class, e.message]
            end
            "##,
    );
}

/// An object whose class has no name, or that was extended with a Module
/// that has none, cannot be dumped, whatever its type.
#[test]
fn marshal_dump_anonymous_class_or_module() {
    run_test_once(
        r##"
            m = Module.new
            MdAnonStruct = Struct.new(:a)
            [
              "a".dup.extend(m),
              [].extend(m),
              Object.new.extend(m),
              Set[1].extend(m),
              MdAnonStruct.new(1).extend(m),
              Class.new { def marshal_dump = 1 }.new,
              Class.new { def _dump(_) = "" }.new,
            ].map do |x|
              Marshal.dump(x)
            rescue TypeError => e
              [e.class, e.message.sub(/0x\h+/, "0x")]
            end
            "##,
    );
}

/// `t` answers what the block does as ASCII text, errors included.
const CLASS_PATH_PRELUDE: &str = r##"
        def t
          (yield).inspect.b.inspect
        rescue => e
          "#{e.class}: ".b + e.message.b.gsub(/0x\h{8,}/, "0x")
        end
        def d(x) = Marshal.dump(x)
        def rm(n) = Object.send(:remove_const, n)
        def temp(sup = Object, &b) = Class.new(sup, &b).set_temporary_name("f<x>")
        $VERBOSE = nil
        Encoding.default_external = "UTF-8"
"##;

/// #3077: `class2path` — the path a class is dumped by must lead back to
/// it.
#[test]
fn marshal_dump_class_path_must_lead_back() {
    run_test_once(&format!(
        r##"
        {CLASS_PATH_PRELUDE}
        res = []
        # A temporary name names no constant.
        res << t {{ d temp }} << t {{ d temp.new }}
        res << t {{ d temp(String).new("a") }} << t {{ d temp(Array).new }} << t {{ d temp(Hash).new }}
        res << t {{ d Struct.new(:a).set_temporary_name("f<x>").new(1) }}
        res << t {{ d temp {{ def marshal_dump() = 1 }}.new }}
        res << t {{ d temp {{ def _dump(l) = "x" }}.new }}
        res << t {{ d temp(StandardError).new("a") }} << t {{ d temp(Set).new }}
        res << t {{ d temp(Range).new(1, 2) }} << t {{ d temp(Regexp).new("a") }}
        res << t {{ d Module.new.set_temporary_name("m<x>") }}
        res << t {{ d Module.new.set_temporary_name("#m") }}
        # An extended module is written without a look.
        res << t {{ d Object.new.extend(Module.new.set_temporary_name("m<x>")) }}
        res << t {{ d "a".dup.extend(Module.new.set_temporary_name("m<x>")) }}
        res << t {{ d Object.new.extend(Module.new.set_temporary_name("#m")) }}
        # A constant that is gone, or is something else by now.
        M3077Gone = Class.new; gone = M3077Gone; rm(:M3077Gone)
        res << t {{ d gone }} << t {{ d gone.new }} << t {{ d [gone.new] }}
        M3077Gone = Class.new
        res << t {{ d gone }} << t {{ d gone.new }} << t {{ d M3077Gone.new }}
        rm(:M3077Gone); M3077Gone = 3
        res << t {{ d gone }} << t {{ d gone.new }}
        M3077Mod = Module.new; mod = M3077Mod; rm(:M3077Mod)
        res << t {{ d mod }} << t {{ d Object.new.extend(mod) }}
        module M3077Out; class In; end; end
        inner = M3077Out::In
        res << t {{ d inner }} << t {{ d [inner.new, inner.new] }}
        M3077Out.send(:remove_const, :In)
        res << t {{ d inner }}
        M3077Out.const_set(:In, inner); rm(:M3077Out)
        res << t {{ d inner }}
        # The user's method runs first.
        log = []
        M3077Ud = Class.new {{ define_method(:marshal_dump) {{ log << 1; 1 }} }}; ud = M3077Ud
        rm(:M3077Ud)
        res << t {{ d ud.new }} << log
        res << t {{ d Object.new.singleton_class }}
        # Private and deprecated constants, and one of a superclass.
        class M3077Pc; class In; end; private_constant :In; def self.i() = In; end
        res << t {{ d M3077Pc.i.new }}
        class M3077Dp; end; Object.deprecate_constant :M3077Dp
        res << t {{ d M3077Dp.new }}
        class M3077Cm; def self.const_missing(n) = String; end
        M3077Cm.const_set(:Zed, z = Class.new); M3077Cm.send(:remove_const, :Zed)
        res << t {{ d z }}
        res
        "##
    ));
}

/// #3077: a class or module name in an encoding other than UTF-8 is
/// dumped with it, and found again by it.
#[test]
fn marshal_class_name_encodings() {
    run_test_once(&format!(
        r##"
        {CLASS_PATH_PRELUDE}
        euc = "Ａあ".encode("EUC-JP")
        Object.const_set(euc, Class.new); ek = Object.const_get(euc)
        iso = "É1".encode("ISO-8859-1")
        Object.const_set(iso, Class.new(String)); ik = Object.const_get(iso)
        em = Object.const_set("Ｍ".encode("EUC-JP"), Module.new)
        class M3077É; end
        res = []
        [ek, ek.new, ik.new("a"), [ik.new("a"), ik.new("b")], em, Object.new.extend(em),
         M3077É, M3077É.new].each {{ |x| res << t {{ d x }} }}
        [ek, em, M3077É].each {{ |x| res << Marshal.load(d(x)).equal?(x) }}
        res << Marshal.load(d(ek.new)).class.equal?(ek)
        res << Marshal.load(d(ik.new("a"))).class.equal?(ik)
        res << Marshal.load(d(Object.new.extend(em))).singleton_class.include?(em)
        res << t {{ d Class.new.set_temporary_name("あ<".encode("UTF-16LE")) }}
        res << t {{ d Module.new.set_temporary_name("あ<".encode("UTF-16LE")) }}
        res << t {{ d Class.new.set_temporary_name("あ<".encode("EUC-JP")) }}
        # The encoding is an object the proc sees first.
        seen = []
        Marshal.load(d(ek), proc {{ |x| seen << (x.equal?(ek) ? :class : x); x }})
        res << seen
        l = ->(s) {{ t {{ Marshal.load(s.b) }} }}
        res << l["\x04\bIc\vString\x06:\x07@ai\x06"] << l["\x04\bIc\vString\x06:\x06EF"]
        res << l["\x04\bIm\x0fComparable\x06:\x07@ai\x06"] << l["\x04\bIm\x0fComparable\x06:\x06ET"]
        res << l["\x04\bIM\x0fComparable\x06:\x06ET"] << l["\x04\bM\x0fComparable"]
        res << l["\x04\bc\x0aCaf\xC3\xA9"] << l["\x04\bIc\x0aCaf\xC3\xA9\x06:\x06EF"]
        res << l["\x04\bIc\x0aCaf\xC3\xA9\x00"] << l["\x04\bIc\x0aCaf\xC3\xA9\x06:\x06ET"]
        res << l["\x04\bIc\x09\xA3\xC1\xA4\xA3\x06:\rencoding\"\x0bEUC-JP"]
        res << l["\x04\bIc\x09\xA3\xC1\xA4\xA2\x06:\x06ET"]
        res
        "##
    ));
}

/// A Range subclass is dumped, and comes back, as itself.
#[test]
fn marshal_range_subclass() {
    run_test_once(
        r##"
        class M3077Rg < Range; attr_accessor :z; end
        r = M3077Rg.new(1, 2, true)
        s = Marshal.dump(r)
        x = Marshal.load(s)
        r.z = 3
        y = Marshal.load(Marshal.dump(r))
        [s.inspect, x.class.to_s, x == r, x.exclude_end?, x.frozen?,
         Marshal.dump([M3077Rg.new(1, 2), 1..2]).inspect, Marshal.dump(r).inspect, y.z,
         Marshal.dump(M3077Rg.allocate).inspect, Marshal.load(Marshal.dump(1..2)).frozen?]
        "##,
    );
}

/// `rb_str_escape` spells a NUL `\0`.
#[test]
fn escaped_nul_in_messages() {
    run_test_once(
        r##"
        class NulI; def initialize(s); @s = s; end; def inspect() = @s; end
        [
          -> { [NulI.new("a\0é".encode("UTF-16LE"))].inspect },
          -> { [NulI.new("a\0\xff".b)].inspect },
          -> { Marshal.dump(Class.new.set_temporary_name("a\0é".encode("UTF-16LE"))) },
          -> { Object.autoload("a\0", "x") },
          -> { Marshal.load("\x04\bc\x07A\0".b) },
        ].map { |x| x.call rescue $!.message }
        "##,
    );
}
