# frozen_string_literal: true

# Usage: ruby patch_warmup_harness.rb <ruby-bench checkout>
#
# Take the benchmark gem out of ruby-bench's harness/warmup.rb.
#
# The harness is required (`-r`) before the benchmark sets up its bundle, so
# its `require 'benchmark'` activates the newest benchmark gem installed.
# A benchmark whose Gemfile.lock pins another version (erubi-rails and
# rubocop: 0.4.1) then fails in `Bundler.setup` with "You have already
# activated benchmark 0.5.0, but your Gemfile requires benchmark 0.4.1", on
# every engine. The harness only needs the gem for one
# `Benchmark.realtime`, which is a monotonic clock read before and after.
#
# Nothing here is essential to the other benchmarks, so a harness that no
# longer looks as expected is left alone with a warning, not an error.

path = File.join(ARGV.fetch(0), "harness/warmup.rb")
src = File.read(path, encoding: "UTF-8")

unless src.match?(/^require ['"]benchmark['"]$/)
  puts "#{path} does not require benchmark: nothing to patch"
  exit
end

patched = src.sub(/^require ['"]benchmark['"]\n/, "")
patched = patched.sub(/^( *)time = Benchmark\.realtime \{ yield \}$/) do
  "#{$1}iter_start = monotonic_time\n#{$1}yield\n#{$1}time = monotonic_time - iter_start"
end

if patched.include?("Benchmark.") || !patched.match?(/^def monotonic_time$/)
  puts "::warning::#{path} has changed upstream; left unpatched (erubi-rails and rubocop will fail)"
  exit
end

File.write(path, patched)
puts "patched: #{path} no longer loads the benchmark gem"
