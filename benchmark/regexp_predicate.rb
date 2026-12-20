# Run one case per process so the regexp JIT's bail profile starts fresh.
#   monoruby benchmark/regexp_predicate.rb CASE
# Cases: anchored, late, miss, capture, request, long_anchored, long_search,
#        bailout, byte_run, mixed_utf8, eregon, dynamic, match_data
# Use literal receivers except in the dynamic control. The strings come from the
# caller, and neither constructing them nor checking the hit count is timed.

def anchored(inputs, n)
  hits = 0
  n.times { |i| hits += 1 if /\A[a-z]+-[0-9]+\z/.match?(inputs[i & 1]) }
  hits
end

def search(inputs, n)
  hits = 0
  n.times { |i| hits += 1 if /(?:abc|def)[0-9]+/.match?(inputs[i & 1]) }
  hits
end

def capture(inputs, n)
  hits = 0
  n.times { |i| hits += 1 if /([a-z]+)=([0-9]+)/.match?(inputs[i & 1]) }
  hits
end

def request(inputs, n)
  hits = 0
  n.times { |i| hits += 1 if /\A(?:GET|POST) \/api\/v[0-9]+\/[a-z_]+\/[0-9]+ HTTP\/1\.[01]\z/.match?(inputs[i & 1]) }
  hits
end

def bailout(inputs, n)
  hits = 0
  # An ambiguous prefix without a terminal c stresses the JIT step budget.
  # Keep the adverse input below the 1/8 bail-rate cutoff.
  n.times { |i| hits += 1 if /\A(?:a|aa)+c\z/.match?(inputs[i & 15]) }
  hits
end

def byte_run(inputs, n)
  hits = 0
  n.times { |i| hits += 1 if /[XYZ]/.match?(inputs[i & 1]) }
  hits
end

def eregon(inputs, n)
  hits = 0
  n.times { |i| hits += 1 if /["\\\x0-\x1f]/.match?(inputs[i & 1]) }
  hits
end

def dynamic(inputs, n)
  hits = 0
  re = inputs[2]
  n.times { |i| hits += 1 if re.match?(inputs[i & 1]) }
  hits
end

def match_data(inputs, n)
  hits = 0
  n.times { |i| hits += 1 if /([a-z]+)=([0-9]+)/.match(inputs[i & 1]) }
  hits
end

kind = ARGV.fetch(0, "anchored")
method, inputs, expected = case kind
when "anchored"
  [:anchored, ["item-123", "item-x"], 1]
when "late"
  [:search, ["x" * 28 + "abc1", "x" * 24 + "def123"], 2]
when "miss"
  [:search, ["x" * 32, "y" * 24 + "abcX"], 0]
when "capture"
  [:capture, ["name=12345", "name=none"], 1]
when "request"
  [:request, ["GET /api/v2/user_profiles/12345 HTTP/1.1", "POST /api/v1/users/7 HTTP/1.2"], 1]
when "long_anchored"
  [:anchored, ["a" * 1020 + "-123", "b" * 1020 + "-12x"], 1]
when "long_search"
  [:search, ["x" * 9996 + "abc1", "y" * 10000], 1]
when "bailout"
  [:bailout, ["aac"] * 15 + ["a" * 26], 15]
when "byte_run"
  [:byte_run, ["x" * 20 + "Z", "y" * 21], 1]
when "mixed_utf8"
  [:search, ["a€abc1", "a€abcX"], 1]
when "eregon"
  mixed = "a" * 5000 + "€" + "a" * 5000
  [:eregon, [mixed, mixed], 0]
when "dynamic"
  [:dynamic, ["item-123", "item-x", /\A[a-z]+-[0-9]+\z/], 1]
when "match_data"
  [:match_data, ["name=12345", "name=none"], 1]
else
  raise "unknown case: #{kind}"
end

cycle = kind == "bailout" ? 16 : 2
clock = Process::CLOCK_PROCESS_CPUTIME_ID
# Warm both the Ruby and regexp JITs, including the delayed fast-tier compile.
100.times do
  raise "warmup failed" unless send(method, inputs, 128) == expected * (128 / cycle)
end
# Graal may still be compiling after the initial warmup. Optional
# extra warmup is outside the timed samples and before calibration.
warm = ENV.fetch("BENCH_WARM_SECONDS", "0").to_f
if warm > 0
  t = Process.clock_gettime(clock)
  while Process.clock_gettime(clock) - t < warm
    raise "warmup failed" unless send(method, inputs, 8192) == expected * (8192 / cycle)
  end
end
t = Process.clock_gettime(clock)
send(method, inputs, 4096)
elapsed = Process.clock_gettime(clock) - t
# Use whole input cycles so expected hits are exact for the bailout case too.
n = [[(0.05 * 4096 / elapsed).to_i, 128].max, 2_000_000].min
n -= n % cycle
5.times do
  t = Process.clock_gettime(clock)
  hits = send(method, inputs, n)
  elapsed = Process.clock_gettime(clock) - t
  raise "wrong result for #{kind}" unless hits == expected * (n / cycle)
  puts "NS #{1e9 * elapsed / n}"
end
