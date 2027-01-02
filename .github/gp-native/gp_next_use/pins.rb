# Run one of pin3, pin4, pin_pressure or two_pins with an iteration count.
# A pin candidate needs two integer operand reads in the loop's bytecode.

# Three candidates: i, a and b. Each arm reads both accumulators.
# For n = 2*m, a = m*m and b = m*m + 3*m.
def pin3(n)
  i = a = b = 0
  while i < n
    if (i & 1) == 0
      a += i
      b += 3
    else
      a += 1
      b += i
    end
    i += 1
  end
  a + 2 * b
end

# Four candidates: i, a, b and c. Consume each derived value immediately.
# For n divisible by 128, each XOR permutes the same range as i.
# The weighted sum is n * (7*n + 74).
def pin4(n)
  i = a = b = c = 0
  while i < n
    x = i + 7
    a += x
    y = i + 11
    b += y
    z = i + 13
    c += z
    u = i ^ 51
    a += u
    v = i ^ 91
    b += v
    w = i ^ 73
    c += w
    i += 1
  end
  a + 2 * b + 4 * c
end

# Same arithmetic as pin4. All six derived values are live together,
# and each is read only once so it cannot become a pin candidate.
def pin_pressure(n)
  i = a = b = c = 0
  while i < n
    x = i + 7
    y = i + 11
    z = i + 13
    u = i ^ 51
    v = i ^ 91
    w = i ^ 73
    a += x
    b += y
    c += z
    a += u
    b += v
    c += w
    i += 1
  end
  a + 2 * b + 4 * c
end

# With i and s pinned, x * y needs two operand registers and a third
# for the product. A four-register pool has only two unpinned registers.
def two_pins(n)
  i = s = 0
  while i < n
    x = i + 7
    y = i ^ 11
    z = x * y
    s += z
    s += 1
    i += 1
  end
  s
end

name = ARGV.fetch(0)
raise "unknown benchmark" unless %w[pin3 pin4 pin_pressure two_pins].include?(name)
n = Integer(ARGV.fetch(1))
clock = Process::CLOCK_MONOTONIC
start = Process.clock_gettime(clock, :nanosecond)
warm = send(name, n)
ready = Process.clock_gettime(clock, :nanosecond)
result = nil
8.times { result = send(name, n) }
finish = Process.clock_gettime(clock, :nanosecond)
raise "warmup and timed results differ" unless warm == result
puts "#{ready - start} #{(finish - ready) / 8} #{result}"
