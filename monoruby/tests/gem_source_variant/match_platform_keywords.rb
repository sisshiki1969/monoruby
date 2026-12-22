# Bundler 4.1 gave `MatchPlatform.select_best_local_platform_match` a
# keyword (`locked_platforms:`) that 4.0 does not have, and which Bundler
# runs is up to the bundle: the lockfile's version when it is installed,
# the newest one otherwise. monoruby's override of that method has to work
# under both (#2687). No Bundler of either version is needed here: a
# stand-in with the signature of the version named on the command line,
# under the real hook.
require "rubygems"

BUNDLER_4_1 = ARGV[0] == "4.1"

module Bundler
  module MatchPlatform
    SEEN = []

    if BUNDLER_4_1
      def self.select_best_local_platform_match(specs, force_ruby: false, locked_platforms: nil)
        SEEN << [force_ruby, locked_platforms]
        specs
      end
    else
      def self.select_best_local_platform_match(specs, force_ruby: false)
        SEEN << [force_ruby]
        specs
      end
    end
  end
end

require "monoruby_hooks/bundler_match_platform"

variant = lambda do |platform, ruby|
  Gem::Specification.new do |s|
    s.name = "mrbvar"
    s.version = "1.0"
    s.platform = platform
    s.required_ruby_version = ruby
  end
end
# As Bundler's own method answers them: the local platform's variant first.
specs = [
  variant.(Gem::Platform.local.to_s, [">= 3.0", "< 99.dev"]),
  variant.("ruby", ">= 3.0"),
]

keywords = BUNDLER_4_1 ? { locked_platforms: [:locked] } : {}
kinds = lambda do |**kw|
  Bundler::MatchPlatform.select_best_local_platform_match(specs, **kw, **keywords).map do |spec|
    spec.platform == Gem::Platform::RUBY ? :source : :precompiled
  end
end

p kinds.()
p kinds.(force_ruby: true)
p Bundler::MatchPlatform::SEEN
