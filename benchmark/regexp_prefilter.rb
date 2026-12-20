# Compare with and without the prefilter-assisted regexp JIT.
# USAGE: monoruby benchmark/regexp_prefilter.rb CASE BYTES
# CASE: early, late, miss, dense, capture, mixed_utf8
# Prefix early/late/miss/dense with plain- to omit the capturing group.
# Run each case in a separate process so regexp JIT bail profiles do not
# affect other inputs. The input construction and checks are not timed.
kind = ARGV.fetch(0, "miss")
len = ARGV.fetch(1, "10000").to_i
raise "length must be >= 8" if len < 8

plain = kind.start_with?("plain-")
kind = kind[6..] if plain
re = plain ? /(?:abc|def)[0-9]+/ : /(?:abc|def)([0-9]+)/
capture = false
case kind
when "early"
  subject = "abc1" + "x" * (len - 4)
  expected = true
when "late"
  subject = "x" * (len - 4) + "abc1"
  expected = true
when "miss"
  subject = "x" * len
  expected = false
when "dense"
  subject = "abcX" * (len / 4) + "x" * (len % 4)
  expected = false
when "capture"
  subject = "x" * (len - 4) + "abc1"
  capture = true
  expected = true
when "mixed_utf8"
  re = /["\\\x0-\x1f]/
  subject = ("a" * 5000) + "€" + ("a" * 5000)
  expected = false
else
  raise "unknown case: #{kind}"
end

raise "wrong match" unless re.match?(subject) == expected
raise "wrong capture" if capture && re.match(subject)[1] != "1"

# Use a method rather than timing a newly compiled block on each sample.
def run(re, subject, count, capture, expected)
  hits = 0
  if capture
    count.times { hits += 1 if re.match(subject) }
  else
    count.times { hits += 1 if re.match?(subject) }
  end
  raise "wrong result" unless hits == (expected ? count : 0)
end

clock = Process::CLOCK_PROCESS_CPUTIME_ID
run(re, subject, 5000, capture, expected)
t = Process.clock_gettime(clock)
run(re, subject, 1000, capture, expected)
elapsed = Process.clock_gettime(clock) - t
count = [[(0.04 * 1000 / elapsed).to_i, 50].max, 2_000_000].min
3.times do
  t = Process.clock_gettime(clock)
  run(re, subject, count, capture, expected)
  puts "NS #{(Process.clock_gettime(clock) - t) * 1_000_000_000 / count}"
end
