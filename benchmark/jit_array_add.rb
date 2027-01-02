# Run one profile per process, e.g. monoruby benchmark/jit_array_add.rb inline
def concatenate(left, right, n)
  i = 0
  while i < n
    result = left + right
    i += 1
  end
  result
end

class ArrayLike
  def to_ary = [3, 4]
end

name = ARGV.fetch(0, "inline")
n = Integer(ARGV.fetch(1, "300000"))
raise "expected a positive iteration count" unless n > 0
source = (0...128).to_a.freeze
left, right = {
  "empty" => [[], []],
  "inline" => [[1, 2], [3, 4, 5]],
  "spill" => [[1, 2, 3], [4, 5, 6]],
  "heap" => [(0...64).to_a, (64...128).to_a],
  "view" => [source[10, 32], source[20, 32]],
  "self" => [source, source],
  "prefix" => [[], source],
  "suffix" => [source, []],
  "coerce" => [[1, 2], ArrayLike.new]
}.fetch(name)
expected = [].concat(left).concat(right.to_ary)
concatenate(left, right, 2000)
clock = Process::CLOCK_PROCESS_CPUTIME_ID
start = Process.clock_gettime(clock)
result = concatenate(left, right, n)
elapsed = Process.clock_gettime(clock) - start
raise "wrong result" unless result == expected && !result.frozen? && !result.equal?(left) && !result.equal?(right)
puts "#{name} #{elapsed}"
