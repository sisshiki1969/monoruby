# Run each profile in a new process, e.g. monoruby benchmark/jit_string_uminus.rb fstring
def negative(values, n)
  i = 0
  result = nil
  while i < n
    result = -values[i & 1]
    i += 1
  end
  result
end

def deduplicate(values, n)
  i = 0
  result = nil
  while i < n
    result = values[i & 1].dedup
    i += 1
  end
  result
end

name = ARGV.fetch(0, "fstring")
n = Integer(ARGV.fetch(1, "1000000"))
raise "expected a positive iteration count" unless n > 0
# Keep the canonical instance alive so the frozen copy cannot become it.
canonical = -String.new("jit-string-uminus")
frozen = String.new(canonical).freeze
mutable = String.new(canonical)
raise "expected a distinct frozen string" if frozen.equal?(canonical)
values = {
  "fstring" => [canonical, canonical],
  "dedup" => [canonical, canonical],
  "frozen" => [frozen, frozen],
  "mutable" => [mutable, mutable],
  "alternating" => [canonical, frozen],
  "mixed" => [1, canonical]
}.fetch(name)
dedup = name == "dedup"
dedup ? deduplicate(values, 2000) : negative(values, 2000)
clock = Process::CLOCK_PROCESS_CPUTIME_ID
start = Process.clock_gettime(clock)
result = dedup ? deduplicate(values, n) : negative(values, n)
elapsed = Process.clock_gettime(clock) - start
expected = values[(n - 1) & 1].is_a?(Integer) ? -1 : canonical
raise "wrong identity" unless result.equal?(expected)
puts "#{name} #{elapsed}"
