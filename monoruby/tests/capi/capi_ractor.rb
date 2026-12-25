require "capi_ractor"
Warning[:experimental] = false
R = CapiRactor

# The main Ractor, before there is another.
p R.value_get, R.value_lookup, R.ptr_get, R.plain
R.value_set(nil)
p R.value_lookup
R.value_set("main".dup)
p R.ptr_set("main ptr".dup), R.value_get, R.ptr_get, R.plain, R.unset_get

# Another starts with nothing, and what it sets is its own; its threads
# share it.
p(Ractor.new do
  r = [R.value_lookup, R.ptr_get, R.plain, R.plain, R.unset_get]
  R.value_set(nil)
  r << R.value_lookup
  R.value_set("other".dup)
  r << R.ptr_set("other ptr".dup) << R.ptr_set("other ptr 2".dup)
  GC.start
  r << R.value_get << R.ptr_get << Thread.new { [R.value_get, R.ptr_get, R.plain] }.value << R.in_thread
end.value)
GC.start
100.times { "x" * 20 }
p R.value_lookup, R.ptr_get, R.plain, R.in_thread, Thread.new { R.value_get }.value
p Ractor.current.instance_variables, R.freed.zero? || R.freed == 1

# The pointer is freed with its Ractor, and only once.
def make = 30.times { |i| Ractor.new(i) { |n| R.ptr_set([n]) }.value }
make
GC.start
4.times { [0] * 100; GC.start }
p R.freed > 0, R.freed <= 31, R.ptr_get

# Shareable objects.
S = Struct.new(:a)
[1, nil, :a, "a", "a".dup, [1], [1].freeze, ["a".dup].freeze, [[1].freeze].freeze, String, S.new(1), S.new("b".dup).freeze].each { |o| p [o, R.shareable?(o)] }
a = ["x".dup, { "k" => [1] }]
c = R.make_shareable_copy(a)
p c, c.frozen?, c[1]["k"].frozen?, a.frozen?, a[0].frozen?, R.shareable?(a)
p R.make_shareable(a).equal?(a), a.frozen?, a[0].frozen?, R.shareable?(a)
p R.ractor_class.equal?(Ractor)
p R.stdio == [$stdin, $stdout, $stderr]
err = $stderr
R.stderr_set($stdout)
p $stderr.equal?($stdout)
R.stderr_set(err)
p $stderr.equal?(err)
