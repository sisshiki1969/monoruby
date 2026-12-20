require "capi_builtin"

B = CapiBuiltin

class Foo
  K = 1
  def initialize = @x = 1
  def to_s = "foo"
  def ==(o) = :eq
  def inspect = "#<foo>"
end
class Bar < Foo; end
S = Struct.new(:a, :b)

def run
  [
    B.ary([3, 1, 2]),
    B.hash({a: 1, b: 2}),
    B.str("abc"),
    B.obj(Bar, Bar.new),
    B.num(2**70, "123"),
    B.misc(1...5, proc { |x| x * 2 }, S.new(7, 8)),
    B.dynamic(Foo.new),
  ]
end

before = run

# Patch every method of the same name: CRuby's C does not see them.
PATCHED = {
  Array => %i[join include? [] + sort dup pop shift unshift concat delete reverse! clear],
  Hash => %i[[] dup delete size clear],
  String => %i[dup << + length [] * to_sym split <=> to_i],
  Module => %i[name const_get],
  Class => %i[superclass],
  Kernel => %i[dup instance_variable_defined? instance_variables freeze frozen? Integer],
  Integer => %i[to_s +],
  Range => %i[begin end exclude_end?],
  Proc => %i[call],
  Struct => %i[[]],
}
saved = {}
PATCHED.each do |mod, names|
  names.each do |name|
    saved[[mod, name]] = mod.instance_method(name)
    mod.send(:define_method, name) { |*| :patched }
  end
end
time_at = Time.method(:at)
Time.define_singleton_method(:at) { |*| :patched }
class Foo
  def to_s = "patched foo"
  def ==(o) = :patched
  def inspect = "#<patched>"
end

after = (run rescue [$!.class, $!.message])

saved.each { |(mod, name), m| mod.send(:define_method, name, m) }
Time.define_singleton_method(:at, time_at)

before.zip(after).each { |b, a| p b, a }

# A subclass's override and a prepended module do not reach them either.
class MyArray < Array
  def clear = :overridden
  def pop = :overridden
end
a = MyArray[1, 2, 3]
p B.ary(a)
module Shadow
  def length = :prepended
  def <<(x) = :prepended
end
class String; prepend Shadow; end
p B.str("abc")

# (Struct#size apart: monoruby's Struct#[] is Ruby that calls it.)
st = S.new(1, 2)
size = Struct.instance_method(:size)
Struct.send(:define_method, :size) { :patched }
n = B.struct_size(st)
Struct.send(:define_method, :size, size)
p n

def try
  yield
rescue => e
  [e.class, e.message]
end

md = /(a)(b)?(c)/.match("xacy")
p((-5..5).map { |i| B.nth(md, i) }, B.nth(nil, 0))
p B.inum("  12_3x", 10, false), B.inum("0x1f", 16, false), B.inum("0b101", 0, false), B.inum("z", 36, false)
p B.inum("12_3", 10, true), B.inum("0x1f", 16, true), try { B.inum("12x", 10, true) }, try { B.inum("", 10, true) }
p try { B.inum("1", 1, false) }
h = {a: 1, "s" => 2}
p B.hdel(h, :a), B.hdel(h, :nope), B.hdel(h, "s"), h
h2 = Hash.new(5)
p B.hdel(h2, :x), try { B.hdel({a: 1}.freeze, :a) }
p B.alloc(Foo), B.alloc(Bar), try { B.alloc(Comparable) }, try { B.alloc(Foo.singleton_class) }
p B.time(1700000000, 123456, false), B.time(1700000000, 123456789, true), B.time(-1, 999_999, false), B.time(0, -1, true)
p B.enc("x".encode("UTF-16LE")), B.enc("y".b), B.enc("z")
