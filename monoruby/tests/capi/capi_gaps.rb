require "capi_gaps"
G = CapiGaps

# Non-local exits from a block run under rb_protect / rb_ensure.
def ret_from(m) = G.send(m, 1) { |x| return [:returned, x] }
p ret_from(:protect_yield), ret_from(:ensure_yield)
p G.protect_yield(2) { |x| break [:broke, x] }
p G.ensure_yield(3) { |x| break [:broke, x] }
p catch(:tag) { G.protect_yield(4) { |x| throw :tag, [:thrown, x] } }
p G.protect_yield(5) { |x| x * 2 }
p [1, 2, 3].map { |i| G.protect_yield(i) { |x| next x + 10 } }
p (begin; G.protect_yield(6) { raise ArgumentError, "boom" }; rescue => e; [e.class, e.message]; end)
def iter = (yield; :done)
p iter { G.protect_yield(7) { |x| break } }
p((1..3).each { |i| G.ensure_yield(i) { |x| break x * 100 if x == 2 } })

# rb_integer_pack
le, be, comp, native = G.flags
[0, 1, -1, 255, 256, -256, 2**63 - 1, -(2**63), 2**63, 2**64 - 1, 2**64, -(2**64), -(2**64) - 1, 2**100].each do |v|
  p [v, G.pack(v, 1, 8, native | comp), G.pack(v, 1, 8, native), G.pack(v, 2, 2, be | comp), G.pack(v, 4, 1, le)]
end

# rb_integer_pack past one word, with Bignums, both orders, at the limit
def t = (yield) rescue [$!.class, $!.message]
neg = G.negative_flag
[2**64 + 3, -(2**64) - 3, 2**255, -(2**255), 2**256 - 1, -(2**256), 2**256, -(2**256) - 1, 3**200, -(3**200)].each do |v|
  p [v, G.pack(v, 4, 8, le | comp), G.pack(v, 4, 8, le), G.pack(v, 8, 4, be | comp), G.pack(v, 32, 1, le | comp), G.pack(v, 3, 8, be)]
end
# rb_integer_unpack, every flag combination over a few byte strings
["", "\x00", "\x80", "\xff\xff", "\x00\x00\x00\x80", "\x12\x34\x56\x78\x9a\xbc\xde\xf0" * 5, "\xff" * 32, "\x00" * 16].each do |b|
  b = b.b
  [le, be, le | comp, be | comp, le | neg, be | neg, le | comp | neg, be | comp | neg].each do |f|
    p [b.bytesize, f, G.unpack(b, b.bytesize, 1, f), (b.bytesize % 4 == 0 ? G.unpack(b, b.bytesize / 4, 4, f) : nil)]
  end
end
# rb_absint_size
p [0, 1, -1, 255, 256, -256, 2**62, -(2**62), 2**63, 2**64 - 1, -(2**64), 2**200 + 1].map { G.absint(_1) }

# rb_range_new
p G.range_new(1, 3, false), G.range_new(1, 3, true), G.range_new(nil, 3, false), G.range_new("a", nil, true)
p G.range_new(1.5, 2**70, false), G.range_new("a", "c", false).frozen?, t { G.range_new(1, "a", false) }, t { G.range_new(Object.new, 1, true) }

# rb_hash_fetch
h = { a: 1, "b" => 2, 2**70 => 3 }
p G.hash_fetch(h, :a), G.hash_fetch(h, "b"), G.hash_fetch(h, 2**70)
e = (G.hash_fetch(h, :zz) rescue $!)
p e.class, e.message, e.key, e.receiver.equal?(h)
p t { G.hash_fetch(Hash.new(5), :x) }, t { G.hash_fetch(Hash.new { 9 }, :x) }

# rb_hash_aset (a String key is copied and frozen once, not under compare_by_identity) / rb_hash_size
h = {}
k = +"key"
p G.hash_aset(h, k, 1), G.hash_aset(h, k, 2), G.hash_aset(h, "lit".freeze, 3), G.hash_aset(h, :sym, 4), h
ih = {}.compare_by_identity
p G.hash_aset(ih, k, 1), t { G.hash_aset({}.freeze, +"x", 1) }

# rb_ary_store
p G.ary_store([1, 2, 3], 1, :x), G.ary_store([1, 2, 3], -1, :y), G.ary_store([1], 4, :z), G.ary_store([], 0, 1)
p t { G.ary_store([1, 2], -3, 0) }, t { G.ary_store([1].freeze, 0, 2) }

# rb_ary_new_from_values
p G.ary_from_values([1, "two", :three, nil, 2**70]), G.ary_from_values((1..40).to_a)

# rb_range_beg_len
[[1..3, 5], [1...3, 5], [-2.., 5], [..-2, 5], [6..7, 5], [5..7, 5], [-6..1, 5], [2..1, 5], [nil..nil, 0]].each do |r, len|
  p [r, G.beg_len(r, len, 0), (G.beg_len(r, len, 1) rescue [$!.class, $!.message])]
end
p G.beg_len(3, 5, 0), G.beg_len("x", 5, 0)

p G.strings
p G.buf_cat
[nil, {}, { external_encoding: "UTF-8" }, { encoding: "EUC-JP" }, { encoding: "UTF-8:EUC-JP" },
 { external_encoding: Encoding::Shift_JIS, internal_encoding: "UTF-8" },
 { external_encoding: "UTF-8", internal_encoding: "UTF-8" }].each { |o| p [o, G.extract(o)] }
o = Object.new
o.instance_variable_set(:@a, 1)
p G.hidden(o)
p G.misc
$_ = "line"
p G.lastline

# rb_thread_local_aref: none yet, the root fiber's, another fiber's, another thread's
p G.local(Thread.current, :capi_gaps_k)
Thread.current[:capi_gaps_k] = 1
p G.local(Thread.current, :capi_gaps_k)
p Fiber.new { Thread.current[:capi_gaps_k] = 2; G.local(Thread.current, :capi_gaps_k) }.resume
p G.local(Thread.current, :capi_gaps_k), G.local(Thread.current, :capi_gaps_other)
th = Thread.new { Thread.current[:capi_gaps_k] = 3; Thread.stop; 0 }
Thread.pass until th.status == "sleep"
p G.local(th, :capi_gaps_k)
th.run; th.join
# rb_obj_freeze with a singleton class
s = Object.new
def s.foo; end
p G.freeze(s)
# liquid-c / rbs (ruby-bench): snprintf for the length, rb_str_capacity of
# a fresh or empty string, rb_check_symbol_cstr, an alloc function's self
p G.append_num(+"", 42), G.append_num(String.new, -7), G.append_num(+"x" * 30, 123456789)
p G.append_num("".dup, 0)
p G.symbols("puts"), G.symbols("capi_gaps_never_interned_#{rand(1 << 30)}")[0]
r = G::SelfRef.new
p r.check
r.freeze
p r.check
p G::SelfRef.allocate.check
# bootsnap / io-console: ruby/config.h's DLEXT family, InitVM
p G.dlext

# An encoding's index is its position in Encoding.list, as in CRuby.
p Encoding.list.map(&:name)
%w[ASCII-8BIT UTF-8 US-ASCII UTF-16 UTF8-MAC EUC-JP Windows-31J IBM437 SJIS-SoftBank BINARY SJIS].each do |n|
  p [n, G.enc_index(n), Encoding.list.index(Encoding.find(n))]
end
p (0...Encoding.list.size).all? { |i| G.enc_name(i) == Encoding.list[i].name }, G.enc_name(Encoding.list.size)

# rb_define_dummy_encoding
i = G.define_dummy("CAPI-DUMMY")
p i == Encoding.list.size - 1, G.enc_name(i), G.enc_index("capi-dummy")
d = Encoding.find("capi-dummy")
p d, d.name, d.dummy?, d.ascii_compatible?, d.equal?(Encoding::CAPI_DUMMY), d.names
s = "ab".dup.force_encoding("CAPI-DUMMY")
p s.encoding, s.encoding.equal?(d), s.valid_encoding?, s.bytes, s.b == "ab"
p Encoding.name_list.include?("CAPI-DUMMY"), Encoding.list.last
p (G.define_dummy("capi-dummy") rescue [$!.class, $!.message])
p (G.define_dummy("utf-8") rescue [$!.class, $!.message])
p (G.define_dummy("x" * 64) rescue [$!.class, $!.message])

# rb_enc_alias
p G.enc_alias("CAPI-ALIAS", "UTF-8") == Encoding.list.index(Encoding::UTF_8)
p Encoding.find("capi-alias"), Encoding::CAPI_ALIAS, Encoding.aliases["CAPI-ALIAS"]
p Encoding::UTF_8.names.include?("CAPI-ALIAS"), Encoding.name_list.include?("CAPI-ALIAS")
p "x".dup.force_encoding("CAPI-ALIAS").encoding
p G.enc_alias("CAPI-ALIAS2", "NO-SUCH"), (Encoding.find("CAPI-ALIAS2") rescue $!.class)
p (G.enc_alias("capi-alias", "US-ASCII") rescue [$!.class, $!.message])
p G.enc_alias("CAPI-DUMMY-ALIAS", "CAPI-DUMMY") == i, Encoding.find("CAPI-DUMMY-ALIAS")

# rb_enc_associate on a Regexp (Ruby 4.0: it sets the encoding)
r = /re/.dup
G.associate(r, "ASCII-8BIT")
p r.encoding, r.source, r =~ "are"
G.associate(r, "UTF-8")
p r.encoding
p (G.associate(/re/, "UTF-8") rescue $!.class)

# The 256th encoding is the last.
n = 0
begin
  loop { G.define_dummy("CAPI-MANY-#{n += 1}") }
rescue EncodingError => e
  p e.class, e.message, Encoding.list.size, G.enc_index("CAPI-MANY-#{n - 1}")
end

# The exception an extension catches is the object that was raised: its
# instance variables, the data of the interpreter's own exceptions and
# the whole backtrace survive rb_protect / rb_ensure / rb_rescue2.
class CodedError < StandardError
  attr_reader :code
  def initialize(code) = (super("coded"); @code = code)
end
%i[protect_yield ensure_yield rescue_raise_yield].each do |m|
  x = CodedError.new(42)
  begin
    G.send(m, 0) { raise x }
  rescue CodedError => e
    p [m, e.equal?(x), e.code, e.message]
  end
end
x = CodedError.new(1)
st, e = G.protect_errinfo(0) { raise x }
p [st, e.equal?(x), e.code]
x = CodedError.new(2)
e = G.rescue_yield(0) { raise x }
p [e.equal?(x), e.code]
# `$!` once the C function has dealt with an exception that passed
# through a Ruby `rescue` on its way up (#2607): what it was before for
# rb_rescue2, nil after rb_set_errinfo(Qnil).
e = G.rescue_yield(0) { begin; raise "x"; rescue; raise; end }
p [e, $!]
st, e = G.protect_errinfo(0) { begin; raise "z"; rescue; raise; end }
p [st, e, $!]
G.rescue_yield(0) { require "no_such_capi_feature" }
p $!
begin
  raise "outer"
rescue
  e = G.rescue_yield(0) { begin; raise "y"; rescue; raise; end }
  p [e, $!]
  G.protect_errinfo(0) { begin; raise "w"; rescue; raise; end }
  p $!
end
p $!
caught = ->(m, &b) { begin; G.send(m, 0, &b); rescue Exception => e; e; end }
%i[protect_yield rescue_yield].each do |m|
  e = caught.(m) { undefined_capi_name }
  p [m, e.class, e.name, e.receiver.equal?(self)]
  e = caught.(m) { 1.undefined_capi_method(2) }
  p [m, e.class, e.name, e.receiver, e.args]
  e = caught.(m) { { a: 1 }.fetch(:b) }
  p [m, e.class, e.key, e.receiver]
  e = caught.(m) { "a".freeze << "b" }
  p [m, e.class, e.receiver]
  e = caught.(m) { require "no_such_capi_feature" }
  p [m, e.class, e.path]
  e = caught.(m) { [1].each.tap(&:next).next }
  p [m, e.class, e.result]
end
begin
  begin
    raise "outer"
  rescue
    G.protect_yield(0) { raise ArgumentError, "inner" }
  end
rescue => e
  p [e.class, e.cause.message]
end
def capi_raise_deep = G.protect_yield(0) { raise "deep" }
begin
  capi_raise_deep
rescue => e
  p e.backtrace.map { _1.sub(/\A.*\//, "") }.first(4)
end

# Data objects and allocators (CRuby's rb_data_object_check): a class
# whose allocator was undefined keeps it undefined, and one that still
# allocates plain objects loses its allocator, with a warning.
module Warning
  def self.warn(msg, **) = $capi_warnings << msg[/warning: .*/].chomp
end
$capi_warnings = []
alloc = ->(c) { c.allocate.class rescue [$!.class, $!.message] }
class UndefThenWrap; end
G.undef_alloc(UndefThenWrap)
p G.wrap(UndefThenWrap).class, alloc.(UndefThenWrap), (UndefThenWrap.new rescue $!.class)
class UndefThenWrapSub < UndefThenWrap; end
p G.wrap(UndefThenWrapSub).class, alloc.(UndefThenWrapSub)
class UndefThenDefine; end
G.undef_alloc(UndefThenDefine)
G.define_alloc(UndefThenDefine)
p G.has_alloc(UndefThenDefine), alloc.(UndefThenDefine)
class WrapOnly; end
p G.has_alloc(WrapOnly), G.wrap(WrapOnly).class, G.has_alloc(WrapOnly), alloc.(WrapOnly)
G.wrap(WrapOnly)
class WrapOnlySub < WrapOnly; end
p alloc.(WrapOnlySub)
class WrapThenDefine; end
G.wrap(WrapThenDefine)
G.define_alloc(WrapThenDefine)
p alloc.(WrapThenDefine)
class DefineThenWrap; end
G.define_alloc(DefineThenWrap)
G.wrap(DefineThenWrap)
p alloc.(DefineThenWrap)
p $capi_warnings

# An alloc function given to a class whose subclasses exist already
# reaches those with none of their own, made from C or by `Class.new`
# (ffi's StructLayout::Field and its Number / String / ...). One made by
# the `class` keyword took a copy of its superclass's allocator when it
# was defined and keeps it, as one given an allocator does, and so do
# the classes under those.
LateBase = Class.new
LateSub = G.late_sub("LateSub", LateBase)
LateSubSub = Class.new(LateSub)
class LateKw < LateBase; end
LateKwSub = Class.new(LateKw)
LateOwn = Class.new(LateBase)
G.define_alloc(LateOwn)
LateOwnSub = Class.new(LateOwn)
LateUndef = Class.new(LateBase)
G.undef_alloc(LateUndef)
LateUsed = Class.new(LateBase)
LateUsed.new
G.late_alloc(LateBase)
class LateAfter < LateSub; end
p [LateBase, LateSub, LateSubSub, LateUsed, LateAfter, Class.new(LateSubSub)].map { _1.new.late_get }
p [LateKw, LateKwSub, LateOwn, LateOwnSub, LateUndef].map { |c| t { c.new.late_get } }
p $capi_warnings

# NUM2ULL / NUM2ULONG / rb_to_int of what `to_int` makes, beyond `long`
conv = ->(v) { Object.new.tap { |o| o.define_singleton_method(:to_int) { v } } }
vals = [0, 5, -1, 2**62, -(2**62) - 1, 2**63 - 1, 2**63, -(2**63), -(2**63) - 1, 2**64 - 1, -(2**64) + 1, 2**64, -(2**64), 2**70]
vals.each do |v|
  p [v, t { G.num2ull(v) }, t { G.num2ulong(v) }, t { G.num2ull(conv.(v)) }, t { G.num2ulong(conv.(v)) }, t { G.to_int(conv.(v)) }]
end
[1.5, -1.5, 1e19, 1.8e19, 1e20, -1e19, -1e20, Float::NAN, Float::INFINITY].each do |f|
  p [f, t { G.num2ull(f) }, t { G.num2ulong(f) }]
end
[nil, true, "1", :a, conv.("x"), conv.(nil), conv.(1.5), Object.new].each do |v|
  p [t { G.num2ull(v) }, t { G.num2ulong(v) }, t { G.to_int(v) }]
end

# ruby_native_thread_p, and functions of the extension that Fiddle calls
# on a Ruby thread (an ffi callback handed to Fiddle): they can call Ruby.
require "fiddle"
p G.native_thread, Thread.new { G.native_thread }.value
long = Fiddle::TYPE_LONG
thread_fn, call_fn, protect_fn = G.fc_addrs.zip([[], [long], [long]]).map do |addr, args|
  Fiddle::Function.new(addr, args, long, need_gvl: true)
end
p thread_fn.call, Thread.new { thread_fn.call }.value
G.fc_set(proc { |x| x * 2 })
p call_fn.call(21), [call_fn.call(1), call_fn.call(2)], Thread.new { call_fn.call(5) }.value
G.fc_set(proc { |x| x.zero? ? raise("boom") : x + 1 })
p protect_fn.call(0), protect_fn.call(4)
G.fc_set(proc { |x| x > 2 ? x : protect_fn.call(x + 1) })
p protect_fn.call(0)
GC.start
G.fc_set(proc { |x| "a" * x; GC.start; x })
p call_fn.call(3)

# A Fiddle::Closure whose address a method of the extension calls (#2608).
def closure(args = [Fiddle::TYPE_INT], ret = Fiddle::TYPE_INT, &block)
  c = Fiddle::Closure::BlockCaller.new(ret, args, &block)
  ($closures ||= []) << c
  c.to_i
end
called = 0
G.fp_void(closure([], Fiddle::TYPE_VOID) { called += 1 })
p called
inc = closure { |x| x + 1 }
p G.fp_int(inc, 10, 3), Thread.new { G.fp_int(inc, 1, 1) }.value
# What the block raises, throws or breaks out with leaves the method.
p t { G.fp_int(closure { |x| raise ArgumentError, "boom #{x}" }, 5, 1) }
p catch(:out) { G.fp_int(closure { |x| throw :out, x }, 6, 1) }
log = []
p t { G.fp_int(closure { |x| log << x; raise "first" }, 1, 3) }, log
p G.fp_int(inc, 1, 1)
# Nested: a closure called by the extension calls the extension, and
# rescues what comes out of there.
bad = closure { |x| raise "inner #{x}" }
p G.fp_int(closure { |x| (G.fp_int(bad, x, 1) rescue -1) + G.fp_int(inc, x, 1) }, 7, 2)
# Through Fiddle and the extension in turns.
fn = Fiddle::Function.new(closure { |x| G.fp_int(inc, x, 2) }, [Fiddle::TYPE_INT], Fiddle::TYPE_INT, need_gvl: true)
p G.fp_int(closure { |x| fn.call(x) * 2 }, 3, 1)
p t { Fiddle::Function.new(bad, [Fiddle::TYPE_INT], Fiddle::TYPE_INT, need_gvl: true).call(8) }
# A closure that creates garbage while the extension's method runs.
p G.fp_int(closure { |x| s = "a" * x; GC.start; s.size }, 5, 3)
# In a fiber, across a switch away from inside the method, and after a
# fiber was left suspended inside another one.
p Fiber.new { G.fp_int(inc, 1, 1) }.resume
f = Fiber.new { G.fp_int(closure { |x| Fiber.yield(x) + 1 }, 7, 1) }
p f.resume, G.fp_int(inc, 100, 1), f.resume(41)
gen = G.to_enum(:yield_twice)
nxt = closure { |x| gen.next + x }
p G.fp_int(closure { |x| G.fp_int(nxt, x, 1) + G.fp_int(inc, x, 1) }, 10, 2)
f = Fiber.new { G.fp_int(closure { |x| Fiber.yield; raise "in fiber #{x}" }, 2, 1) }
f.resume
p G.fp_int(inc, 0, 1), t { f.resume }, G.fp_int(inc, 0, 1)
# From the hooks of a global variable.
seen = []
G.fp_gvar(closure { |x| seen << x; x * 3 })
$capi_gaps_fp = 9
p $capi_gaps_fp, seen
