# Run one profile per process, e.g. monoruby benchmark/jit_string_add.rb short
def concatenate(left, right, n)
  i = 0
  while i < n
    result = left + right
    i += 1
  end
  result
end

class StringLike
  def to_str = "def"
end

name = ARGV.fetch(0, "short")
n = Integer(ARGV.fetch(1, "300000"))
raise "expected a positive iteration count" unless n > 0
long = "a" * 128
left, right = {
  "short" => ["abc", "def"],
  "spill" => ["a" * 16, "b" * 17],
  "heap" => ["a" * 128, "b" * 128],
  "view" => [long.freeze.dup, "def"],
  "empty" => [long, ""],
  "utf8" => ["あいう", "えお"],
  "coerce" => ["abc", StringLike.new]
}.fetch(name)
expected = [left, right.to_str].join
concatenate(left, right, 2000)
clock = Process::CLOCK_PROCESS_CPUTIME_ID
start = Process.clock_gettime(clock)
result = concatenate(left, right, n)
elapsed = Process.clock_gettime(clock) - start
raise "wrong result" unless result == expected && !result.frozen? && !result.equal?(left)
puts "#{name} #{elapsed}"
