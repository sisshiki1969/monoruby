require "capi_define"
D = CapiDefine

def t(name)
  r = begin
    yield.inspect
  rescue Exception => e
    "#{e.class}: #{e.message}"
  end
  puts "#{name}: #{r.gsub(/0x\h+/, "0x")}"
end

# One C function under two names: each is a method of its own.
class Sup
  def a = :sup_a
  def b(*args, **kw) = [:sup_b, args, kw]
end
class Sub < Sup; end
D.method_(Sub, "a", 0)
D.method_(Sub, "b", 0)
t("super of the second name") { [Sub.new.a, Sub.new.b(1)] }
class SubKw < Sup; end
D.method_(SubKw, "b", 1)
t("super with the called keywords") { [SubKw.new.b(1, k: 2), SubKw.new.b(1, { k: 2 }), SubKw.new.b] }
class SubMissing < Sup
  def method_missing(*args) = [:missing, *args]
  def respond_to_missing?(*) = true
end
D.method_(SubMissing, "zz", 0)
t("super to method_missing") { SubMissing.new.zz(1) }
class SubNone; end
D.method_(SubNone, "zz", 0)
t("no super") { SubNone.new.zz }

class Names; end
D.method_(Names, "f1", 2)
D.method_(Names, "f2", 2)
class Names; alias f3 f1; end
t("this_func") { [Names.new.f1, Names.new.f2] }
class Names
  alias f4 f3
  alias_method :f5, :f2
  def in_ruby = f3
end
class SubNames < Names; def f3 = super; end
t("callee") do
  o = Names.new
  r = nil
  # Past the thresholds of the JIT compiler.
  100.times do
    r = [o.f3, o.f4, o.f5, o.in_ruby, o.send(:f3), o.public_send(:f4), o.method(:f3).call, [o].map(&:f3),
         o.method(:f4).unbind.bind_call(o), SubNames.new.f3]
  end
  r
end
D.method_(Names, "b1", 5)
D.method_(Names, "p1", 6)
D.method_(Names, "n1", 7)
class Names; alias b2 b1; alias p2 p1; alias n2 n1; end
t("in a block") do
  o = Names.new
  r = nil
  100.times { r = [o.b1, o.b2, o.p1.call(o), o.p2.call(o), o.n1, o.n2, o.send(:b2)] }
  r
end
t("in a block, after the method") { pr = Names.new.p2; [pr.call(1), [1].map(&pr), Thread.new { pr.call(1) }.value] }
t("name") { %i[f1 f2 f3].map { |n| m = Names.instance_method(n); [m.name, m.original_name] } }
D.method_(Names, "one", 3)
D.method_(Names, "uno", 3)
D.method_(Names, "two", 4)
t("==") do
  o = Names.new
  [%i[one uno], %i[one two], %i[f1 f3], %i[f1 one]].map do |x, y|
    [o.method(x) == o.method(y), Names.instance_method(x) == Names.instance_method(y),
     o.method(x).hash == o.method(y).hash]
  end
end

class Redefined; end
D.method_(Redefined, "x", 3)
class Redefined; def x = :ruby; end
D.method_(Redefined, "y", 3)
t("the first name redefined in Ruby") { [Redefined.new.x, Redefined.new.y] }
class Removed; end
D.method_(Removed, "x", 3)
Removed.send(:remove_method, :x)
D.method_(Removed, "y", 3)
t("the first name removed") { Removed.new.y }
class Undefined; end
D.method_(Undefined, "x", 3)
Undefined.send(:undef_method, :x)
D.method_(Undefined, "y", 3)
t("the first name undefined") { Undefined.new.y }

# The hooks.
$log = []
class Module
  def const_added(name) = ($log << [:const_added, self, name]; nil)
end
class Base
  def self.inherited(k) = ($log << [:inherited, k.name]; super)
end
module M; end
def log(name) = t(name) { $log.clear; yield; $log.dup }
log("define_class") { D.class_(Base) }
log("define_class again") { D.class_(Base) }
log("define_class_under") { D.class_under(M, Base) }
log("define_class_id_under") { D.class_id_under(M, Base) }
log("define_class_id") { $k = D.class_id(Base) }
t("define_class_id, the class") { [$k.name, $k.superclass, $k.new.class == $k] }
log("class_new") { $k = D.class_new(Base) }
t("class_new, the class") { [$k.name, $k.superclass, $k.new.class == $k] }
log("define_module_under") { D.module_under(M) }
log("constants") { D.const_set_(M, "Abc", 1); D.const_set_(M, "hid", 2); D.define_const(M, "low", 4) }
class Refuses
  def self.inherited(k) = raise("no #{k.name}")
end
module M2; end
t("inherited raises") { D.class_under(M2, Refuses) }
t("the class it was raised for") { M2.constants }
class Module; def const_added(name) = nil; end

# Names that are no constant names in Ruby.
D.const_set_(M, "@iv", 3)
module N; include M; end
class K1; end
class K2 < K1; end
D.const_set_(K1, "in_k1", 7)
D.const_set_(Object, "in_object", 8)
%w[hid @iv low none in_k1 in_object].each do |name|
  [M, N, K1, K2].each do |mod|
    t("const_get #{mod} #{name}") { D.const_get_(mod, name) }
    t("const_get_at #{mod} #{name}") { D.const_get_at(mod, name) }
    t("const_get_from #{mod} #{name}") { D.const_get_from(mod, name) }
    t("const_defined #{mod} #{name}") { D.const_defined_(mod, name) }
  end
end
t("constants") { [M.constants.sort, M.constants(false).sort, K2.constants, Object.constants.include?(:in_object)] }
t("Module#const_get") { M.const_get(:hid) }
t("const_remove") { [D.const_remove(M, "hid"), D.const_defined_(M, "hid")] }
t("const_remove, none") { D.const_remove(M, "none") }

class Cv
  @@a = 1
  @b = 2
end
class CvSub < Cv
  @c = 3
end
module CvMod
  @@d = 4
  @e = 5
end
class CvIncl; include CvMod; end
%w[@@a @b @c @@d @e @@none @none none None].each do |name|
  t("cvar_defined #{name}") { [Cv, CvSub, CvIncl].map { |c| D.cvar_defined(c, name) } }
end

t("fatal") { D.fatal("x") }
t("fatal rescued") do
  D.fatal("x")
rescue StandardError
  :standard
rescue Exception => e
  [e.class, e.class.superclass, e.message]
end
