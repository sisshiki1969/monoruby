# Use a fresh process for each case so the unary site starts with an empty cache.
# Example: monoruby benchmark/jit_unary.rb late_float 1000000
def negate(values, n)
  i = 0
  result = nil
  while i < n
    result = -values[i & 1]
    i += 1
  end
  result
end

def explicit_negate(values, n)
  i = 0
  result = nil
  while i < n
    result = values[i & 1].-@
    i += 1
  end
  result
end

# The parser can lower x.-@ to UnOp too. An alias forces a regular send.
def aliased_negate(values, n)
  i = 0
  result = nil
  while i < n
    result = values[i & 1].unary_bench_negate
    i += 1
  end
  result
end

name = ARGV.fetch(0, "mixed")
n = Integer(ARGV.fetch(1, "1000000"))
raise "expected a positive iteration count" unless n > 0
values = {
  "integer" => [1, 2],
  "float" => [1.5, 2.5],
  "mixed" => [1, 2.5],
  "late_float" => [1, 2.5],
  "late_integer" => [1.5, 2],
  "bignum" => [1, 1 << 70],
  "string" => [1, "abc"],
  "explicit" => [1, 2.5],
  "alias" => [1, 2.5]
}.fetch(name)
kernel = case name
         when "alias"
           Integer.alias_method(:unary_bench_negate, :-@)
           Float.alias_method(:unary_bench_negate, :-@)
           :aliased_negate
         when "explicit" then :explicit_negate
         else :negate
         end
warm = name.start_with?("late_") ? [values.first, values.first] : values
send(kernel, warm, 2000)
# Include the transition in the measurement for the two late cases.
clock = Process::CLOCK_PROCESS_CPUTIME_ID
start = Process.clock_gettime(clock)
result = send(kernel, values, n)
elapsed = Process.clock_gettime(clock) - start
raise "wrong result" unless result.eql?(-values[(n - 1) & 1])
puts "#{name} #{elapsed}"
