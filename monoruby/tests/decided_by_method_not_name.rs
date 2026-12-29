//! What a call or an exception *is* has to be asked of the method resolved,
//! the class or the recorded state, never of how a name or a message is
//! spelled: a program can alias a builtin, or have a method or a message of
//! the same spelling.

extern crate monoruby;
use monoruby::tests::*;

/// The spelling used by the Ruby implementation of Class#new is an
/// ordinary method in a user's program, even with argument forwarding.
#[test]
fn builtin_initialize_is_an_ordinary_name_in_user_code() {
    run_test_once(
        r#"
        class Box
          attr_reader :value
          def initialize(x) = @value = x
          def __builtin_initialize__(x) = [:mine, x]
        end
        def build_and_call(...)
          b = Box.new(...)
          [b.__builtin_initialize__(2), b.__builtin_initialize__(...), b.value]
        end
        200.times.map { build_and_call(1) }.uniq
        "#,
    );
}

/// One body behind several methods: `super`, `__method__` and `__callee__`
/// in it tell under which one it runs.
const SHARED: &str = r#"
    class DnP
      def a(*x) = "Pa"
      def b(*x) = "Pb"
      def c(*x) = "Pc"
    end
    DN_BODY = proc { |*x| [__method__, __callee__, super(*x)] }
    class DnC < DnP
      define_method(:a, &DN_BODY)
      define_method(:b, &DN_BODY)
      define_method(:c, &DN_BODY)
      alias snd send
      alias snd2 __send__
      alias psnd public_send
    end
    class Method
      alias dn_invoke call
      alias dn_at []
    end
    def dn_hot(f) = [f.call, 200.times.map { f.call }.uniq]
    "#;

/// `send` under another name (#3183).
#[test]
fn aliased_send_dispatches_by_the_name_sent() {
    run_test_with_prelude(
        r#"
        o = DnC.new
        name = :c
        list = [:b, 1]
        [
          -> { o.snd(:b) }, -> { o.snd2(:c, 1) }, -> { o.psnd(:b) }, -> { o.snd(name) },
          -> { o.snd("b") }, -> { o.snd(*list) }, -> { o.send(*list) }, -> { o.send(:b) },
          -> { o.public_send(:c) }, -> { o.send(:send, :b) }, -> { o.snd(:snd2, :c) },
          -> { o.send(:public_send, :c) }, -> { o.b(:a) },
        ].map { |f| dn_hot(f) }
        "#,
        SHARED,
    );
}

/// `Method#call` and its relatives, under another name and through `send`.
#[test]
fn aliased_method_call_dispatches_by_the_method_object() {
    run_test_with_prelude(
        r#"
        m = DnC.new.method(:b)
        um = DnC.instance_method(:c)
        [
          -> { m.call }, -> { m[] }, -> { m === 1 }, -> { m.dn_invoke }, -> { m.dn_at },
          -> { m.send(:call) }, -> { m.send(:dn_invoke, 1) }, -> { um.bind_call(DnC.new) },
          -> { m.method(:dn_invoke).call },
        ].map { |f| dn_hot(f) }
        "#,
        SHARED,
    );
}

/// The register a Method was in may still hold it at a later call on
/// another receiver.
#[test]
fn stale_method_register() {
    run_test_with_prelude(
        r#"
        def dn_swap(o)
          x = o.method(:b)
          r = x.call
          x = o
          [r, x.a, x.b, x.c]
        end
        o = DnC.new
        dn_hot(-> { dn_swap(o) })
        "#,
        SHARED,
    );
}

/// A class's own `send` / `__send__` / `public_send` is a method like any
/// other: its argument names nothing.
#[test]
fn own_send_is_not_the_builtin() {
    run_test_with_prelude(
        r#"
        l = DnLogged.new
        k = DnK.new
        [
          -> { l.send(:ping) }, -> { l.public_send(:ping) }, -> { l.ping(:send) },
          -> { k.send(:ping) }, -> { k.ping(:send) },
          -> { k.public_send(:pong) }, -> { k.pong(:public_send) },
        ].map { |f| dn_hot(f) }
        "#,
        r#"
        class DnChan
          def send(x) = "sent #{x}"
          def public_send(x) = "ps #{x}"
          def ping(x = nil) = "ping!"
        end
        class DnLogged < DnChan
          %i[send public_send ping].each do |n|
            define_method(n, &(DN_W ||= proc { |x| [__method__, __callee__, super(x)] }))
          end
        end
        class DnK
          def send(x) = [__method__, __callee__]
          alias ping send
          def public_send(x) = [__method__, __callee__]
          alias pong public_send
        end
        def dn_hot(f) = [f.call, 200.times.map { f.call }.uniq]
        "#,
    );
}

/// `Kernel#<=>` below `Comparable#==`, whatever is in between (#3185).
#[test]
fn kernel_cmp_recursion() {
    run_test_with_prelude(
        r#"
        t = ->(&b) { b.call rescue [$!.class, $!.message] }
        res = [DnSuperEq, DnPlain, DnSuperCmp, DnOwnEq, DnOddClass, DnRaise, DnPrivate].map do |k|
          a, b = k.new, k.new
          [t.() { a <=> b }, t.() { a <=> a }, t.() { a <=> 3 }, t.() { a == b }, t.() { a <=> b }]
        end
        res << [{ a: 1 } <=> { a: 2 }, { a: 1 } <=> { a: 1 }, { [1] => { b: 2 } } <=> { [1] => { b: 2 } }]
        res << (1..2).map { a = DnCount.new; [a == DnCount.new, a.calls] }
        res << [Object.instance_method(:<=>).owner, Object.instance_method(:<=>).arity, nil <=> nil, nil <=> 1]
        res
        "#,
        r#"
        class DnSuperEq; include Comparable; def ==(o) = super; end
        class DnPlain; include Comparable; end
        class DnSuperCmp; include Comparable; def <=>(o) = super; end
        class DnCount
          include Comparable
          def calls = @calls
          def <=>(o) = (@calls = (@calls || 0) + 1; super)
        end
        class DnOwnEq; include Comparable; def ==(o) = o.is_a?(DnOwnEq); end
        class DnOddClass; def class = :x; end
        class DnRaise; def ==(o) = raise("boom"); end
        class DnPrivate; private def ==(o) = true; end
        "#,
    );
}

/// `IO.copy_stream` ends at an EOFError, whatever it says, and at nothing
/// else (#3188).
#[test]
fn copy_stream_ends_at_an_eof_error() {
    run_test_with_prelude(
        r#"
        require "stringio"
        errors = [nil, EOFError, EOFError.new("done"), DnEof, IOError.new("end of file reached"),
                  RuntimeError.new("unexpected end of file")]
        res = [DnRp, DnRd].product([true, false], errors, [nil, 3, 4]).map do |k, fill, e, len|
          next if k == DnRp && !e
          o = StringIO.new
          r = begin
            IO.copy_stream(k.new(fill, ["ab", "cd", ""], e), o, *len)
          rescue => x
            [x.class, x.message]
          end
          [r, o.string]
        end
        res << [EOFError, IOError].map do |e|
          d = DnDst.new(e)
          r = IO.copy_stream(DnRd.new(true, ["ab", "cd", "ef"], nil), d) rescue $!.class
          [r, d.a]
        end
        res
        "#,
        r#"
        class DnEof < EOFError; end
        class DnSrc
          def initialize(fill, chunks, err) = (@fill = fill; @c = chunks.dup; @err = err)
          def go(buf)
            r = @c.shift
            if r.nil?
              raise @err if @err
              return nil
            end
            buf.replace(r) if @fill
            r
          end
        end
        class DnRp < DnSrc; def readpartial(l, b) = go(b); end
        class DnRd < DnSrc; def read(l, b) = go(b); end
        class DnDst
          attr_reader :a
          def initialize(e) = (@a = []; @e = e)
          def write(s)
            raise @e if @a.size == 1
            @a << s.dup
            s.size
          end
        end
        "#,
    );
}

/// `IO.copy_stream` from an offset of a file to an object: its `write`
/// may end the copy with an EOFError too, and a pipe has no offset.
#[test]
fn copy_stream_from_an_offset_to_an_object() {
    run_test_with_prelude(
        r#"
        require "tempfile"
        Tempfile.create("cs") do |f|
          f.write("0123456789" * 2000)
          f.flush
          f.rewind
          res = [f, f.path].product([nil, 0, 3, 5000, 20000, 99999], [0, 4, 19998]).map do |src, len, ofs|
            d = DnDst.new(nil)
            r = IO.copy_stream(src, d, len, ofs)
            s = d.a.join
            [r, s.size, s[0, 6], s[-1], f.pos]
          end
          res << [EOFError, IOError].map do |e|
            d = DnDst.new(e)
            r = IO.copy_stream(f, d, nil, 1) rescue $!.class
            [r, d.a.join.size]
          end
          r, w = IO.pipe
          w.close
          res << (IO.copy_stream(r, DnDst.new(nil), nil, 1) rescue $!.class)
          r.close
          res
        end
        "#,
        r#"
        class DnDst
          attr_reader :a
          def initialize(e) = (@a = []; @e = e)
          def write(s)
            raise @e if @e && @a.size == 1
            @a << s.dup
            s.size
          end
        end
        "#,
    );
}

/// The block form of `IO.open` drops the "closed stream" of its own close
/// and no other error (#3188).
#[test]
fn open_block_close_error() {
    run_test_with_prelude(
        r#"
        [IOError.new("closed stream"), IOError.new("my closed stream wrapper"), IOError,
         DnM.new("other"), DnM2.new("closed stream"), Class.new(IOError).new("closed stream"),
         RuntimeError.new("closed stream"), IOError.new(:"closed stream")].map do |e|
          k = Class.new(File) do
            define_method(:close) { super(); raise e }
            def closed? = false
          end
          k.open("/dev/null") { 1 } rescue [$!.class.ancestors.include?(IOError), $!.message]
        end
        "#,
        r#"
        class DnM < IOError; def message = "closed stream"; end
        class DnM2 < IOError; def message = "zz"; end
        "#,
    );
}

/// `Marshal.load` builds a Rational and a Complex itself (#3189).
#[test]
fn marshal_load_does_not_call_the_programs_constructors() {
    run_test_once(
        r##"
        values = [3r, 2/3r, -5r/(2**80), 1i, Complex(1.5, 2r), Complex(2**70, -0.0), [1r, 1r]]
        def Rational(*) = :mine
        def Complex(*) = :mine
        load = ->(k, a) do
          Marshal.load("\x04\bU:" + (k.size + 5).chr + k + Marshal.dump(a)[2..])
        rescue => e
          [e.class, e.message]
        end
        res = values.map { |v| w = Marshal.load(Marshal.dump(v)); [w.inspect, w == v, w.class.to_s, w.frozen?] }
        res << load["Rational", [1, 0]] << load["Rational", [1.0, 2]] << load["Rational", [nil, 2]]
        res << load["Rational", [1]] << load["Rational", 3] << load["Complex", [1, 2, 3]]
        res << load["Complex", [1.5, 2]].inspect
        class Object; remove_method :Rational, :Complex; end
        res
        "##,
    );
}

/// `__dir__` in an `eval`: nil only under the name an `eval` without a
/// file name gets (#3191).
#[test]
fn dir_in_eval() {
    run_test_once(
        r#"
        b = binding
        [nil, "x.rb", "/a/b.rb", "(irb)", "(eval)", "(evaluator).rb", "(eval at foo:3)", "(eval at foo:3",
         "/x/(eval"].map { |f| eval("__dir__", b, *f) } +
          [instance_eval("__dir__", "(irb)"), Object.class_eval("__dir__", "(eval at a:1)")]
        "#,
    );
}

/// `IO.copy_stream` takes an offset of a source with a descriptor only, and
/// a negative length or offset for none (#3197).
#[test]
fn copy_stream_offset_of_a_source_without_one() {
    run_test_with_prelude(
        r#"
        require "stringio"
        require "tempfile"
        m = ->(&b) { b.call rescue [$!.class, $!.message] }
        Tempfile.create("cs") do |f|
          f.write("abcdef")
          f.flush
          res = [CsDst.new, File::NULL].product([nil, 0, 1, -1], [nil, -1, 0, 1]).map do |d, len, ofs|
            r, w = IO.pipe
            w << "abc"
            w.close
            f.rewind
            [m.() { IO.copy_stream(StringIO.new("abc"), d, len, ofs) },
             m.() { IO.copy_stream(CsSrc.new("abc"), d, len, ofs) },
             m.() { IO.copy_stream(r, d, len, ofs) },
             m.() { IO.copy_stream(f.path, d, len, ofs) },
             m.() { IO.copy_stream(f, d, len, ofs) }, f.pos].tap { r.close }
          end
          # The destination is opened before the offset is refused.
          path = f.path + ".dst"
          File.write(path, "old")
          res << m.() { IO.copy_stream(StringIO.new("abc"), path, nil, 1) } << File.read(path)
          File.delete(path)
          res
        end
        "#,
        r#"
        class CsDst; def write(s) = s.size; end
        class CsSrc
          def initialize(s) = @s = s
          def read(n, buf) = @s && (buf.replace(@s); @s = nil; buf)
        end
        "#,
    );
}
