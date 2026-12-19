# Run each case in a fresh process:
#   monoruby benchmark/self_heap_attr_reader.rb [varied]
# "varied" widens the slot from a single constant to Fixnum before warmup.
class HeapReader
  attr_reader :value, :inline

  def initialize(v)
    @a = @b = @c = @d = @e = 0
    @inline = v
    @value = v
  end

  def direct(n)
    sum = 0
    while n > 0
      sum += @value
      n -= 1
    end
    sum
  end

  def implicit(n)
    sum = 0
    while n > 0
      sum += value
      n -= 1
    end
    sum
  end

  def explicit(n)
    sum = 0
    while n > 0
      sum += self.value
      n -= 1
    end
    sum
  end

  def control(n)
    sum = 0
    while n > 0
      sum += inline
      n -= 1
    end
    sum
  end
end

obj = HeapReader.new(7)
HeapReader.new(8) if ARGV.first == "varied"
cases = [:direct, :implicit, :explicit, :control]
cases.each { |name| 100.times { obj.send(name, 1000) } }
n = 10_000_000
9.times do |i|
  cases.rotate(i).each do |name|
    start = Process.clock_gettime(Process::CLOCK_MONOTONIC)
    result = obj.send(name, n)
    elapsed = Process.clock_gettime(Process::CLOCK_MONOTONIC) - start
    raise "incorrect sum for #{name}" unless result == 7 * n
    puts "#{name} #{elapsed * 1000}"
  end
end
