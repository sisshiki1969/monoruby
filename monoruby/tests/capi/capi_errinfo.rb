require "capi_errinfo"
E = CapiErrinfo

# What the block answers or raises, then what C code saw on the way:
# [where, rb_errinfo, $!].
def t(name)
  r = begin
    yield.inspect
  rescue Exception => e
    "#{e.class}: #{e.message} cause=#{e.cause.inspect}"
  end
  puts "#{name}: #{r}"
  E.log.each { |l| puts "    #{l.inspect}" }
  puts "    after: #{$!.inspect}"
end

t("rescue, nothing raised") { E.rescue_ { 1 } }
t("rescue") { E.rescue_ { raise "a" } }
t("rescue in a rescue") { n = 0; E.nested { raise "n#{n += 1}" } }
t("ensure, nothing raised") { E.ensure_ { 1 } }
t("ensure") { E.ensure_ { raise "a" } }
t("ensure raises, nothing raised") { E.ensure_raise { 1 } }
t("ensure raises") { E.ensure_raise { raise "a" } }
t("ensure, break") { E.ensure_ { break 5 } }
t("ensure, throw") { catch(:x) { E.ensure_ { throw :x, 6 } } }
t("protect, rescue raises") { E.protect_rescue { raise "a" } }
t("protect, rescue raises, cause") { E.protect_rescue { raise "a" }.cause }
t("protect, cleared") { E.protect_clear { raise "a" } }
t("protect, jump_tag") { E.protect_jump { raise "a" } }

def in_rescue
  raise "outer"
rescue => e
  yield e
end
t("in a rescue clause") { in_rescue { E.note } }
t("in a rescue clause, rescue") { in_rescue { E.rescue_ { raise "inner" }; $! } }
t("in a rescue clause, ensure") do
  in_rescue do
    E.ensure_ { raise "inner" }
  rescue => e
    [e, e.cause, $!]
  end
end
t("in a rescue clause, raise") { in_rescue { E.raise_ } }
t("in a rescue clause, protect") { in_rescue { E.protect_rescue { raise "inner" } } }
t("in a rescue clause, protect, cause") { in_rescue { E.protect_rescue { raise "inner" }.cause.cause } }
t("in a rescue clause, reraise") { in_rescue { |e| E.exc_raise(e) } }
t("in a rescue clause, raise another") { in_rescue { E.exc_raise(IOError.new("z")) } }
t("rescue clause in a rescue clause") do
  in_rescue { E.yield_ { begin; raise "p"; rescue; E.note; end } }
end
t("rescue clause in the function rescued") do
  E.nested { begin; raise "q"; rescue; E.note; end; raise "z" }
end
t("set") { E.set(RuntimeError.new("s")) }
t("still set") { E.note }
t("set nil") { E.set(nil) }
t("protect leaves it") { E.protect { raise "left" } }
t("still there") { E.note }
E.set(nil)
