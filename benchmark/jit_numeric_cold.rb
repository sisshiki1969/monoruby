# Compile distinct loops once, after creating the Ruby methods.
120.times do |k|
  eval <<~CODE
    def cold_#{k}(n)
      i = 0
      a = 0.0
      b = 0
      while i < n
        x = (i & 1) == 0 ? 7 : 7.0
        a += x / 2
        b += i
        a -= i * 0.5
        i += 1
      end
      a + b
    end
  CODE
end
names = (0...120).map { |i| :"cold_#{i}" }
clock = ENV["CPU_TIME"] == "1" ? Process::CLOCK_PROCESS_CPUTIME_ID : Process::CLOCK_MONOTONIC
start = Process.clock_gettime(clock)
sum = 0.0
names.each { |name| sum += send(name, 400) }
elapsed = Process.clock_gettime(clock) - start
raise sum.inspect unless sum == 4944000.0
puts "cold #{elapsed}"
