# frozen_string_literal: true

# Loaded by monoruby right after Bundler's `bundler/match_platform.rb`
# (`Executor::run_load_hooks`).
#
# Bundler takes a gem's source variant over the variants precompiled for
# CRuby (`Gem::Platform.monoruby_source_first`,
# `rubygems/defaults/operating_system.rb`, has the reasons). A lockfile
# resolved for the `ruby` platform and the local one holds every variant
# of such a gem, and the resolver is left alone, so monoruby writes the
# lockfile CRuby writes. The choice among the locked variants is
# `select_best_local_platform_match`, which answers them best first: the
# first that is not missing is the one installed (`bundle install`) or
# activated (`Bundler.setup`). Putting the source variant first makes it
# that one, and where it is not installed — a bundle the host CRuby
# installed — the platform-specific variant still is.
module Bundler
  module MatchPlatform
    module MonorubySourceFirst
      # `**`: the keywords differ by Bundler version (4.1 added
      # `locked_platforms:`), and which Bundler runs is the bundle's
      # choice, so whatever else is passed goes on to Bundler's own
      # method untouched.
      def select_best_local_platform_match(specs, force_ruby: false, **)
        matching = super
        return matching if force_ruby
        Gem::Platform.monoruby_source_first(matching)
      end
    end
    # Bundler before 2.7 makes this choice elsewhere (`GemHelpers`), and
    # is left to make it as it does.
    singleton_class.prepend MonorubySourceFirst if respond_to?(:select_best_local_platform_match)
  end
end
