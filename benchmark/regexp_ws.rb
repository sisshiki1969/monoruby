# A search that stops at many false candidates: /\s+\d/ over words, the
# only digit at the end. naraku's prefilter for it is a weak Teddy (51
# literals, one byte of fingerprint), which the regexp JIT goes around.
# USAGE: monoruby benchmark/regexp_ws.rb [BYTES]
# Prints the time of one match? in ns, three times. The Regexp is passed
# as an argument, so the call is not inlined into the caller's JIT code.
len = ARGV.fetch(0, "100").to_i
words = "hello world foo bar baz qux " * (len / 28 + 1)
subject = words[0, len - 3] + "  1"
re = /\s+\d/
def run(re, subject, count)
  hits = 0
  count.times { hits += 1 if re.match?(subject) }
  raise "wrong" unless hits == count
end
clock = Process::CLOCK_PROCESS_CPUTIME_ID
run(re, subject, 5000)
t = Process.clock_gettime(clock)
run(re, subject, 1000)
elapsed = Process.clock_gettime(clock) - t
count = [[(0.04 * 1000 / elapsed).to_i, 50].max, 2_000_000].min
3.times do
  t = Process.clock_gettime(clock)
  run(re, subject, count)
  puts "NS #{(Process.clock_gettime(clock) - t) * 1_000_000_000 / count}"
end
