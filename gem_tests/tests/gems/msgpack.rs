extern crate monoruby;
use monoruby::tests::*;

use crate::prebuild_host_extension;

// The msgpack gem's own C extension (msgpack.so), rebuilt from the host
// gem's sources against the C API layer (`prebuild_host_extension`). Every
// case is compared against the host CRuby running the same extension — so
// these pin the layer to the extension's wire format, argument handling and
// error texts.
//
// `require "rubygems"` first: the harness spawns the reference CRuby with
// `--disable=gems`, and msgpack is an ordinary gem.

/// `MessagePack::Buffer`: reads that stop at the data's end versus
/// `read_all` / `skip_all` that insist, the IO-backed refills (and the
/// IO's own EOFError coming through), `flush`, the return values, the
/// argument checks.
#[test]
fn msgpack_buffer() {
    prebuild_host_extension("msgpack");
    run_test_once(
        r##"
        require "rubygems"
        require "msgpack"
        require "stringio"
        res = []
        b = MessagePack::Buffer.new
        b << "abc"
        res << [b.size, b.read(1), b.read_all(1), b.read, b.read, b.empty?, b.read(0), b.read_all(0)]
        b = MessagePack::Buffer.new
        b << "ab"
        res << (begin; b.read_all(3); rescue => e; [e.class, e.message]; end)
        b = MessagePack::Buffer.new
        b << "abcd"
        res << [b.skip(2), b.skip(5), b.skip(1)]
        b = MessagePack::Buffer.new
        b << "ab"
        res << [b.skip_all(1).class, (b.skip_all(5) rescue $!.message)]
        b = MessagePack::Buffer.new
        res << [b.write("abc"), (b << "d").class, b.to_s, b.to_str, b.to_a]
        io = StringIO.new("hello")
        b = MessagePack::Buffer.new(io)
        res << [b.read(2), b.read, b.read(1), b.io.equal?(io)]
        io = StringIO.new("hello")
        b = MessagePack::Buffer.new(io)
        res << [b.read_all(2), (b.read_all(10) rescue $!.message)]
        io = StringIO.new
        b = MessagePack::Buffer.new(io)
        b << "x"
        b.flush
        res << [io.string, b.size]
        res << [(MessagePack::Buffer.new(1, 2) rescue $!.message), (MessagePack::Buffer.new(1, 2, 3) rescue $!.message)]
        b = MessagePack::Buffer.new
        b << "x"
        res << [b.clear, b.size]
        res
        "##,
    );
}

/// `MessagePack::Factory`: registered types flow into its packers and
/// unpackers, the Time and Bigint extensions from the gem's Ruby half, a
/// recursive type whose payload is MessagePack itself, `freeze` and
/// `dup`, the argument checks, a subclass and an included module found
/// through the ancestor scan (a plain String never is), symbol
/// optimisation, and `pool`.
#[test]
fn msgpack_factory() {
    prebuild_host_extension("msgpack");
    run_test_once(
        r##"
        require "rubygems"
        require "msgpack"
        require "msgpack/bigint"
        t = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
        res = []
        f = MessagePack::Factory.new
        f.register_type(1, Symbol)
        pk = f.packer
        pk.write(:a)
        res << [pk.to_s.bytes, f.unpacker.feed(pk.to_s).read, f.registered_types.map { |h| [h[:type], h[:class]] }]
        f = MessagePack::Factory.new
        f.register_type(-1, Time, packer: MessagePack::Time::Packer, unpacker: MessagePack::Time::Unpacker)
        tm = Time.at(1700000000, 123456789, :nsec)
        res << [f.dump(tm).bytes, f.load(f.dump(tm)) == tm]
        f = MessagePack::Factory.new
        f.register_type(0x01, Integer, packer: MessagePack::Bigint.method(:to_msgpack_ext),
                        unpacker: MessagePack::Bigint.method(:from_msgpack_ext), oversized_integer_extension: true)
        res << [f.dump(2**70).bytes, f.load(f.dump(2**70)), f.dump(2**64 - 1).bytes, f.dump(-2**63).bytes, f.dump(-2**63 + 1).bytes[0]]
        res << t.() { MessagePack::Factory.new.register_type(1, String, oversized_integer_extension: true) }
        f = MessagePack::Factory.new
        pt = Struct.new(:x, :y)
        f.register_type(2, pt, packer: ->(o, pk) { pk.write(o.x); pk.write(o.y) }, unpacker: ->(u) { pt.new(u.read, u.read) }, recursive: true)
        d = f.dump([pt.new(1, "a")])
        res << [d.bytes, f.load(d).map(&:to_a)]
        res << t.() { f = MessagePack::Factory.new.freeze; f.register_type(1, Symbol) }
        f = MessagePack::Factory.new
        f.register_type(1, Symbol)
        g = f.dup
        g.register_type(2, Time, packer: ->(t) { "" }, unpacker: ->(d) { nil })
        res << [f.registered_types.size, g.registered_types.size, f.frozen?, f.freeze.frozen?]
        res << t.() { MessagePack::Factory.new.register_type(300, Symbol) }
        res << t.() { MessagePack::Factory.new(1) }
        f = MessagePack::Factory.new
        k = Class.new(String)
        f.register_type(9, k, packer: ->(s) { "sub:" + s }, unpacker: ->(d) { d })
        res << [f.dump(k.new("x")).bytes, f.dump("x").bytes]
        f = MessagePack::Factory.new
        m = Module.new
        c = Class.new { include m; def to_s; "obj"; end }
        f.register_type(3, m, packer: ->(o) { o.to_s }, unpacker: ->(d) { d })
        res << f.dump(c.new).bytes
        f = MessagePack::Factory.new
        f.register_type(0, Symbol, optimized_symbols_parsing: true)
        res << [f.dump(:abc).bytes, f.load(f.dump(:abc))]
        f = MessagePack::Factory.new
        pool = f.pool(2)
        res << [pool.dump([1]).bytes, pool.load(pool.dump({"a" => 1}))]
        res << [MessagePack::ExtensionValue.name, MessagePack::ExtensionValue.new(1, "a").to_a]
        res
        "##,
    );
}
