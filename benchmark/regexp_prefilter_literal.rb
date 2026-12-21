# Run one case per process. Usage: ruby regexp_prefilter_literal.rb CASE BYTES
# Keep the literal at the call site so the Ruby JIT can specialize match?.
# capture measures MatchData and mixed_utf8 exercises a non-ASCII subject.
kind = ARGV.fetch(0)
len = Integer(ARGV.fetch(1))
raise "length must be >= 8" if len < 8

case kind
when "early"
  subject = "abc1" + "x" * (len - 4)
  expected = true
when "late", "capture"
  subject = "x" * (len - 4) + "abc1"
  expected = true
  if kind == "capture"
    raise "wrong capture" unless /(?:abc|def)([0-9]+)/.match(subject)[1] == "1"
  end
when "miss"
  subject = "x" * len
  expected = false
when "dense"
  subject = "abcX" * (len / 4) + "x" * (len % 4)
  expected = false
when "mixed_utf8"
  subject = ("a" * 5000) + "€" + ("a" * 5000)
  expected = false
when "ws"
  words = "hello world foo bar baz qux " * (len / 28 + 1)
  subject = words[0, len - 3] + "  1"
  expected = true
else
  raise "unknown case: #{kind}"
end
raise "wrong subject length" unless subject.bytesize == len

def run(kind, subject, count, expected)
  hits = 0
  case kind
  when "capture"
    count.times { hits += 1 if /(?:abc|def)([0-9]+)/.match(subject) }
  when "mixed_utf8"
    count.times { hits += 1 if /["\\\x0-\x1f]/.match?(subject) }
  when "ws"
    count.times { hits += 1 if /\s+\d/.match?(subject) }
  else
    count.times { hits += 1 if /(?:abc|def)([0-9]+)/.match?(subject) }
  end
  raise "wrong result" unless hits == (expected ? count : 0)
end

clock = Process::CLOCK_PROCESS_CPUTIME_ID
run(kind, subject, 5000, expected)
warm = ENV.fetch("BENCH_WARM_SECONDS", "0").to_f
if warm > 0
  start = Process.clock_gettime(clock)
  while Process.clock_gettime(clock) - start < warm
    run(kind, subject, 512, expected)
  end
end
t = Process.clock_gettime(clock)
run(kind, subject, 1000, expected)
elapsed = Process.clock_gettime(clock) - t
count = [[(0.04 * 1000 / elapsed).to_i, 50].max, 2_000_000].min
3.times do
  t = Process.clock_gettime(clock)
  run(kind, subject, count, expected)
  puts "NS #{(Process.clock_gettime(clock) - t) * 1_000_000_000 / count}"
end
