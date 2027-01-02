# One case per process. Use run.py to alternate policies and check results.

# Five live derived values compete for four GP registers. Reuse a
# immediately after e is defined, while the more recent d can wait.
# Keep this helper branch-free so no loop pins apply inside it.
def pressure_step(i)
  a = i + 7
  b = i ^ 91
  c = i - 3
  d = i ^ 51
  e = i + 11
  ((a + b) ^ c) + (d ^ e)
end

def pressure(n)
  sum = i = 0
  while i < n
    sum += pressure_step(i)
    i += 1
  end
  sum
end

# Both successors reuse both compared integers. The branch is outside
# the caller's loop, so loop pins cannot mask the cost of their reloads.
def distance_step(i)
  a = i ^ 91
  b = i + 37
  if a < b
    b - a
  else
    a - b
  end
end

def branch_pair(n)
  sum = i = 0
  while i < n
    sum += distance_step(i)
    i += 1
  end
  sum
end

# Both operands are computed here. Each arm has one predecessor and
# returns immediately, so a write-back at the split can be redundant.
def dirty_split_step(i)
  a = i ^ 45
  b = i + 2
  if a < b
    return a + b
  else
    return a - b
  end
end

def dirty_split(n)
  sum = i = 0
  while i < n
    sum += dirty_split_step(i)
    i += 1
  end
  sum
end

# Only the first arm reuses a. Neither arm reads b after the comparison.
def partial_split_step(i)
  a = i + 1
  b = i ^ 45
  if a < b
    return a + 1
  else
    return i + 3
  end
end

def partial_split(n)
  sum = i = 0
  while i < n
    sum += partial_split_step(i)
    i += 1
  end
  sum
end

# i, a and the two comparison operands compete for four registers.
# Neither arm reads b or c. Both need a after computing t from i.
def branch_pressure_step(i)
  a = i ^ 91
  b = i + 37
  c = i ^ 73
  if b < c
    t = i + 13
    a ^ t
  else
    t = i - 9
    a + t
  end
end

def branch_pressure(n)
  sum = i = 0
  while i < n
    sum += branch_pressure_step(i)
    i += 1
  end
  sum
end

# A piecewise score in a loop. Both arms consume the array element
# tested by the comparison and update the loop-carried sum.
def branch_loop(n)
  table = Array.new(256) { |i| (i * 17 + 13) & 255 }
  sum = i = 0
  while i < n
    x = table[i & 255]
    if x < 128
      sum += x
    else
      sum += 3 * x - 256
    end
    i += 1
  end
  sum
end

def index_loop(n)
  table = Array.new(256) { |i| (i * 17 + 13) & 255 }
  sum = i = 0
  while i < n
    sum += table[i & 255] ^ i
    i += 1
  end
  sum
end

# Dyadic fractions keep the checksum exact across backends.
def mixed(n)
  sum = 0.0
  i = 0
  while i < n
    sum += ((i ^ 83) & 255) * 0.25 + (i & 7) * 0.125
    i += 1
  end
  (sum * 8.0).to_i
end

# From benchmark/app_fib.rb.
def fib(n)
  n < 3 ? 1 : fib(n - 1) + fib(n - 2)
end

# Adapted from benchmark/so_mandelbrot.rb (Karl von Laudermann and
# Jeremy Echols). Count pixels inside the set instead of writing a bitmap.
def mandelbrot(size)
  count = y = 0
  while y < size
    ci = 2.0 * y / size - 1.0
    x = 0
    while x < size
      cr = 2.0 * x / size - 1.5
      zr = zi = 0.0
      i = 0
      while i < 50
        tr = zr * zr - zi * zi + cr
        zi = 2.0 * zr * zi + ci
        zr = tr
        break if zr * zr + zi * zi > 4.0
        i += 1
      end
      count += 1 if i == 50
      x += 1
    end
    y += 1
  end
  count
end

# Compile lots of small, distinct methods during the first pass. Define
# them before the clock starts to exclude parsing and bytecode generation.
def jit_burst(n)
  total = 0
  n.times do |j|
    name = :"step_#{j}"
    90.times { |i| total += send(name, i) }
  end
  total
end

# Keep seven derived values live across the last definition. Like pressure,
# the helper has no branches and no loop pins.
def pressure7_step(i)
  a = i + 7
  b = i ^ 91
  c = i - 3
  d = i ^ 51
  e = i + 11
  f = i ^ 73
  g = i + 13
  ((a + b) ^ c) + (d ^ e) + (f + g)
end

def pressure7(n)
  sum = i = 0
  while i < n
    sum += pressure7_step(i)
    i += 1
  end
  sum
end

name = ARGV.fetch(0)
raise "unknown benchmark" unless %w[pressure pressure7 branch_pair dirty_split partial_split branch_pressure branch_loop index_loop mixed fib mandelbrot jit_burst].include?(name)
n = Integer(ARGV.fetch(1))
if name == "jit_burst"
  n.times do |j|
    eval("def step_#{j}(x); a = x + #{j}; b = x ^ 91; c = a + x; (a ^ b) + c; end")
  end
end
clock = Process::CLOCK_MONOTONIC
start = Process.clock_gettime(clock, :nanosecond)
warm = send(name, n)
ready = Process.clock_gettime(clock, :nanosecond)
# Batch timed invocations to keep the shortest samples above timer noise.
result = nil
8.times { result = send(name, n) }
finish = Process.clock_gettime(clock, :nanosecond)
raise "warmup and timed results differ" unless warm == result
puts "#{ready - start} #{(finish - ready) / 8} #{result}"
