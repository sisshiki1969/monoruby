# No frozen_string_literal pragma: the literal case needs a chilled string.
# Run each profile in a new process, e.g. monoruby benchmark/jit_string_uplus.rb mutable
def positive(values, n)
  i = 0
  result = nil
  while i < n
    result = +values[i & 1]
    i += 1
  end
  result
end

name = ARGV.fetch(0, "mutable")
n = Integer(ARGV.fetch(1, "1000000"))
raise "expected a positive iteration count" unless n > 0
mutable = String.new("abc")
frozen = "abc".freeze
values = {
  "mutable" => [mutable, mutable],
  "frozen" => [frozen, frozen],
  "literal" => ["abc", "def"],
  "symbol" => [:abc.to_s, :def.to_s],
  "alternating" => [mutable, frozen],
  "mixed" => [1, mutable]
}.fetch(name)
positive(values, 2000)
clock = Process::CLOCK_PROCESS_CPUTIME_ID
start = Process.clock_gettime(clock)
result = positive(values, n)
elapsed = Process.clock_gettime(clock) - start
src = values[(n - 1) & 1]
same = src.equal?(mutable) || src.is_a?(Integer)
raise "wrong result" unless result == src && result.equal?(src) == same
raise "frozen copy" if result.is_a?(String) && result.frozen?
puts "#{name} #{elapsed}"
