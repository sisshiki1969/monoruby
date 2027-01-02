# Run one profile per process, e.g. monoruby benchmark/jit_binary_pic.rb containers
class BoxA
  def +(x) = x + 1
end

class BoxB
  def +(x) = x + 2
end

def exercise(left, right, n)
  i = 0
  while i < n
    j = i & 3
    result = left[j] + right[j]
    i += 1
  end
  result
end

name = ARGV.fetch(0, "containers")
n = Integer(ARGV.fetch(1, "300000"))
raise "expected a positive iteration count" unless n > 0
a = BoxA.new
b = BoxB.new
left, right = {
  "integer" => [[1, 2], [3, 4]],
  "numeric" => [[1, 2.5], [3, 4.5]],
  "containers" => [["a", [1]], ["b", [2]]],
  "four" => [[1, 2.5, "a", [1]], [3, 4.5, "b", [2]]],
  "ruby" => [[a, b], [1, 2]],
  "varying" => [[a, b, a, b], [1, 2, 3.5, 4.5]],
  "late" => [["a", [1]], ["b", [2]]]
}.fetch(name)
left *= 2 if left.size == 2
right *= 2 if right.size == 2
if name == "late"
  exercise(["a"] * 4, ["b"] * 4, 2000)
else
  exercise(left, right, 2000)
end
clock = Process::CLOCK_PROCESS_CPUTIME_ID
start = Process.clock_gettime(clock)
result = exercise(left, right, n)
elapsed = Process.clock_gettime(clock) - start
j = (n - 1) & 3
raise "wrong result" unless result.eql?(left[j] + right[j])
puts "#{name} #{elapsed}"
