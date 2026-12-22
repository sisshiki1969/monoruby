# Compare with and without the prefilter-assisted regexp JIT.
# USAGE: monoruby benchmark/regexp_prefilter.rb CASE BYTES
# CASE: early, late, miss, dense, capture, mixed_utf8
# Prefix early/late/miss/dense with plain- to omit the capturing group.
# The Regexp of each case is a literal at its match? call, so that the
# caller's JIT code can inline the call (a Regexp passed in a variable
# would not be; benchmark/regexp_predicate.rb has a case for that). The
# capture case calls match, which is not inlined.
# Run each case in a separate process so regexp JIT bail profiles do not
# affect other inputs. The input construction and checks are not timed.
kind = ARGV.fetch(0, "miss")
len = ARGV.fetch(1, "10000").to_i
raise "length must be >= 8" if len < 8

plain = kind.start_with?("plain-")
kind = kind[6..] if plain
method = plain ? :run_plain : :run_group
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
  method = :run_capture
  expected = true
when "mixed_utf8"
  method = :run_escapes
  subject = ("a" * 5000) + "€" + ("a" * 5000)
  expected = false
else
  raise "unknown case: #{kind}"
end

# Methods rather than a block compiled anew for each sample, and one for
# each Regexp so that its literal is the receiver.
def run_group(subject, count)
  hits = 0
  count.times { hits += 1 if /(?:abc|def)([0-9]+)/.match?(subject) }
  hits
end

def run_plain(subject, count)
  hits = 0
  count.times { hits += 1 if /(?:abc|def)[0-9]+/.match?(subject) }
  hits
end

def run_escapes(subject, count)
  hits = 0
  count.times { hits += 1 if /["\\\x0-\x1f]/.match?(subject) }
  hits
end

def run_capture(subject, count)
  hits = 0
  count.times { hits += 1 if /(?:abc|def)([0-9]+)/.match(subject) }
  hits
end

def run(method, subject, count, expected)
  raise "wrong result" unless send(method, subject, count) == (expected ? count : 0)
end

raise "wrong capture" if method == :run_capture && /(?:abc|def)([0-9]+)/.match(subject)[1] != "1"

clock = Process::CLOCK_PROCESS_CPUTIME_ID
run(method, subject, 5000, expected)
t = Process.clock_gettime(clock)
run(method, subject, 1000, expected)
elapsed = Process.clock_gettime(clock) - t
count = [[(0.04 * 1000 / elapsed).to_i, 50].max, 2_000_000].min
3.times do
  t = Process.clock_gettime(clock)
  run(method, subject, count, expected)
  puts "NS #{(Process.clock_gettime(clock) - t) * 1_000_000_000 / count}"
end
