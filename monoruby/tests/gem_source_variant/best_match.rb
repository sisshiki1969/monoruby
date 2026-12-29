# The two questions Bundler asks rubygems about the variants of a gem
# (`Gem::Platform`, amended in `rubygems/defaults/operating_system.rb`):
# in which order a locked gem's variants are tried, and which of them the
# resolver takes into the lockfile.
require "rubygems"

local = Gem::Platform.local
# A platform that matches the local one without being spelled like it, as
# `x86_64-linux-gnu` does `x86_64-linux`: rubygems answers a variant for
# exactly the local platform before it sorts anything.
near = Gem::Platform.new([local.cpu, local.os, "mrb"])

variant = lambda do |name, platform, ruby|
  Gem::Specification.new do |s|
    s.name = name
    s.version = "1.0"
    s.platform = platform
    s.required_ruby_version = ruby
  end
end
kinds = lambda do |specs|
  specs.map { |spec| spec.platform == Gem::Platform::RUBY ? :source : :precompiled }
end

[
  ["mrbvar", [">= 3.0", "< 99.dev"]],
  # Not bound to an ABI: a gem that wraps a binary.
  ["mrbbin", ">= 3.0"],
].each do |name, ruby|
  specs = [variant.(name, near, ruby), variant.(name, "ruby", ">= 3.0")]
  p [
    name,
    kinds.(Gem::Platform.sort_best_platform_match(specs, local)),
    kinds.(Gem::Platform.sort_and_filter_best_platform_match(specs, local)),
    # The second question leaves nothing behind for the first.
    kinds.(Gem::Platform.sort_best_platform_match(specs, local)),
  ]
end
