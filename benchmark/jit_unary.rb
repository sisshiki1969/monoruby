# Use a fresh process for each case so the unary site starts with an empty cache.
# Example: monoruby benchmark/jit_unary.rb late_float 1000000
# Prefix the case with plus_ to exercise Numeric#+@ (e.g. plus_mixed).
def positive(values, n)
  i = 0
  result = nil
  while i < n
    result = +values[i & 1]
    i += 1
  end
  result
end

def negate(values, n)
  i = 0
  result = nil
  while i < n
    result = -values[i & 1]
    i += 1
  end
  result
end

def explicit_positive(values, n)
  i = 0
  result = nil
  while i < n
    result = values[i & 1].+@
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
def aliased_unary(values, n)
  i = 0
  result = nil
  while i < n
    result = values[i & 1].unary_bench_op
    i += 1
  end
  result
end

label = ARGV.fetch(0, "mixed")
name = label.delete_prefix("plus_")
plus = label != name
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
           op = plus ? :+@ : :-@
           Integer.alias_method(:unary_bench_op, op)
           Float.alias_method(:unary_bench_op, op)
           :aliased_unary
         when "explicit" then plus ? :explicit_positive : :explicit_negate
         else plus ? :positive : :negate
         end
warm = name.start_with?("late_") ? [values.first, values.first] : values
send(kernel, warm, 2000)
# Include the transition in the measurement for the two late cases.
clock = Process::CLOCK_PROCESS_CPUTIME_ID
start = Process.clock_gettime(clock)
result = send(kernel, values, n)
elapsed = Process.clock_gettime(clock) - start
last = values[(n - 1) & 1]
raise "wrong result" unless result.eql?(plus ? +last : -last)
puts "#{label} #{elapsed}"
