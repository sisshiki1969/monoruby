# Return plain values so the same script can serve the CRuby oracle and
# the integration harness. Always use the saved object AFTER each exits.
class YDKeep
  attr_reader :saved
  def each(&b)
    @saved = b
    nil
  end
  alias map each
end
class YDValue
  attr_reader :saved
  def each
    @saved = yield 1
    nil
  end
end
class YDMissing
  attr_reader :saved
  def method_missing(name, *args, &b)
    return super unless name == :each
    @saved = b
    nil
  end
end
class YDArray < Array
  attr_reader :saved
  def each(&b)
    @saved = b
    nil
  end
end
def yd_probe
  log = []
  result = yield(log)
  [result, log]
rescue StandardError => e
  [e.class.name, log]
end

def yd_switch(bad, how)
  good = [1, 2]
  src = good
  # Same ISeq, same call site. No definition changes on a receiver switch.
  g = Enumerator.new { |y| src.each { |x| y << x }; nil }
  100.times { g.each { |x| x } }
  src = bad
  first = yd_probe do |log|
    g.each { |x| log << x; :ok }
    obj = how == :block ? bad.saved.call(7) : bad.saved
    obj.yield(8)
  end
  second = yd_probe do |log|
    g.each { |x| log << -x; :again }
    obj = how == :block ? bad.saved.call(9) : bad.saved
    obj.yield(10)
  end
  src = good
  [first, second, g.to_a]
end

answers = []
answers << [:block, yd_switch(YDKeep.new, :block)]
answers << [:value, yd_switch(YDValue.new, :value)]
answers << [:subclass, yd_switch(YDArray.new, :block)]
answers << [:missing, yd_switch(YDMissing.new, :block)]
answers << [:builtin_forward, yd_probe do |log|
  a = [1]
  Enumerator.new { |y| a.map!.each { |x| y << x }; nil }.each { |x| log << x; :ok }
  a[0].yield(2)
end]
answers << [:map_block, yd_probe do |log|
  obj = YDKeep.new
  Enumerator.new { |y| obj.map { |x| y << x; x }; nil }.each { |x| log << x }
  obj.saved.call(3)
end]
answers << [:amp, yd_probe do |log|
  obj = YDKeep.new
  Enumerator.new { |y| obj.each(&y); nil }.each { |x| log << x; :ok }
  obj.saved.call(4)
end]
answers << [:send, yd_probe do |log|
  obj = YDKeep.new
  Enumerator.new { |y| obj.__send__(:each) { |x| y << x }; nil }.each { |x| log << x }
  obj.saved.call(5).yield(6)
end]
answers << [:same_site_twice, yd_probe do |log|
  bad = YDValue.new
  seq = [[1], [2]]
  g = Enumerator.new { |y| seq.each { |src| src.each { |x| y << x } }; nil }
  60.times { g.each {} }
  seq.insert(1, bad)
  g.each { |x| log << x; :ok }
  bad.saved.yield(3)
end]
answers << [:singleton, yd_probe do |log|
  src = [1]
  g = Enumerator.new { |y| src.each { |x| y << x }; nil }
  100.times { g.each {} }
  def src.each(&b)
    @saved = b
  end
  g.each { |x| log << x; :ok }
  src.instance_variable_get(:@saved).call(7).yield(8)
end]
answers << [:prepend, yd_probe do |log|
  k = Class.new(Array)
  src = k.new
  g = Enumerator.new { |y| src.each { |x| y << x }; nil }
  100.times { g.each {} }
  k.prepend(Module.new { def each; @saved = yield 2; end })
  g.each { |x| log << x; :ok }
  src.instance_variable_get(:@saved).yield(3)
end]
answers << [:during, yd_probe do |log|
  src = [1]
  g = Enumerator.new { |y| y << 0; src.each { |x| y << x }; nil }
  100.times { g.each {} }
  g.each do |x|
    log << x
    src.define_singleton_method(:each) { |&b| @saved = b } if x == 0
    :ok
  end
  src.instance_variable_get(:@saved).call(5).yield(6)
end]
answers << [:unwind, yd_probe do |log|
  obj = YDKeep.new
  src = [1]
  g = Enumerator.new { |y| src.each { |x| y << x }; raise "stop" }
  60.times { begin; g.each {}; rescue RuntimeError; end }
  src = obj
  begin
    g.each { |x| log << x; :ok }
  rescue RuntimeError => e
    log << e.message
  end
  obj.saved.call(3).yield(4)
end]
answers << [:prewarmed, yd_probe do |log|
  obj = YDValue.new
  body = proc { |y| obj.each { |x| y << x }; nil }
  100.times { body.call([]) }
  Enumerator.new(&body).each { |x| log << x; :ok }
  obj.saved.yield(5)
end]
answers << [:control, yd_probe do |log|
  g = Enumerator.new { |y| [1,2].each { |x| 2.times { |i| y << x+i } }; nil }
  100.times { g.each {} }
  g.each { |x| log << x }
  g.to_a
end]
answers << [:redefined, yd_probe do |log|
  k = Class.new(Array)
  src = k.new
  g = Enumerator.new { |y| src.each { |x| y << x }; nil }
  100.times { g.each {} }
  k.class_eval { def each(&block); @saved = block; end }
  g.each { |x| log << x; :ok }
  b = src.instance_variable_get(:@saved)
  k.class_eval { remove_method :each }
  g.each { |x| log << -x }
  b.call(1).yield(2)
end]
answers << [:alias_map, yd_probe do |log|
  k = Class.new(Array) { alias each map }
  src = k.new(1, 4)
  out = nil
  g = Enumerator.new { |y| out = src.each { |x| y << x }; nil }
  60.times { g.each {} }
  g.each { |x| log << x; :ok }
  out[0].yield(8)
end]
answers << [:nested, yd_probe do |log|
  src = [1]
  inner = Enumerator.new { |y| src.each { |x| y << x }; nil }
  outer = Enumerator.new { |y| inner.each { |x| y << x }; nil }
  60.times { outer.each {} }
  src = YDKeep.new
  outer.each { |x| log << x; :ok }
  GC.start
  src.saved.call(3).yield(4)
  :done
end]
module YDRefinement
  refine Array do
    def each(&b); @saved = b; self; end
  end
end
module YDRefinedCaller
  using YDRefinement
  def self.make(src)
    Enumerator.new { |y| src.each { |x| y << x }; nil }
  end
end
answers << [:refined, yd_probe do |log|
  src = [1]
  g = YDRefinedCaller.make(src)
  60.times { g.each {} }
  g.each { |x| log << x; :ok }
  src.instance_variable_get(:@saved).call(6).yield(7)
end]
class YDFiber
  def each(&b)
    Fiber.new { b.call(3) }.resume
  end
end
answers << [:fiber, yd_probe do |log|
  src = [1]
  other = YDFiber.new
  g = Enumerator.new { |y| src.each { |x| y << x }; nil }
  80.times { g.each {} }
  src = other
  2.times { g.each { |x| log << x } }
  :done
end]
# A second execution of this site must not publish an unsafe IC entry
# that a suspended first execution could use on resumption.
answers << [:overlap, yd_probe do |log|
  src = [1]
  other = YDFiber.new
  pause = false
  g = Enumerator.new { |y| Fiber.yield if pause; src.each { |x| y << x }; nil }
  60.times { g.each {} }
  pause = true
  f = Fiber.new { g.each { |x| log << x } }
  f.resume
  pause = false
  src = other
  g.each { |x| log << -x }
  f.resume
  :done
end]
answers
