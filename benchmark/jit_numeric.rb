# Run with the release binary. Pass a smaller iteration count to inspect
# the same sites in an emit-asm build. Each loop has its own type profile.
def integer_sum(n)
  i = 0
  x = 0
  while i < n
    x += 3
    i += 1
  end
  x
end

def float_sum(n)
  i = 0
  x = 0.0
  while i < n
    x += 0.5
    i += 1
  end
  x
end

def mixed_sum(n)
  i = 0
  x = 0.0
  while i < n
    x += (i & 1) == 0 ? 1 : 0.5
    i += 1
  end
  x
end

# Each operand changes class, but the product is always a Float.
def mixed_product(n)
  i = 0
  x = 0.0
  a = 2
  b = 1.5
  while i < n
    x += a * b
    a, b = b, a
    i += 1
  end
  x
end

# The division must preserve Integer floor division on alternate iterations.
def mixed_division(n)
  i = 0
  x = 0.0
  while i < n
    a = (i & 1) == 0 ? 7 : 7.0
    x += a / 2
    i += 1
  end
  x
end

def integer_float(n)
  i = 0
  x = 0.0
  while i < n
    x += i * 0.5
    i += 1
  end
  x
end

def explicit_sub(n)
  i = 0
  x = 0.0
  while i < n
    x = x.-(1.5)
    i += 1
  end
  x
end

clock = ENV["CPU_TIME"] == "1" ? Process::CLOCK_PROCESS_CPUTIME_ID : Process::CLOCK_MONOTONIC
n = (ARGV[0] || 5_000_000).to_i
{
  integer_sum: n * 3,
  float_sum: n * 0.5,
  mixed_sum: n - (n / 2) * 0.5,
  mixed_product: n * 3.0,
  mixed_division: n * 3 + (n / 2) * 0.5,
  integer_float: n * (n - 1) * 0.25,
  explicit_sub: n * -1.5
}.each do |name, expected|
  10.times { send(name, 2000) }
  start = Process.clock_gettime(clock)
  result = send(name, n)
  elapsed = Process.clock_gettime(clock) - start
  raise "#{name}: #{result} != #{expected}" unless result.eql?(expected)
  puts "#{name} #{elapsed}"
end
