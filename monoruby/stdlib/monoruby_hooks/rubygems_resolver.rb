# frozen_string_literal: true

# Loaded by monoruby right after rubygems' `rubygems/resolver.rb`
# (`Executor::run_load_hooks`).
#
# `gem install` takes a gem's source variant over the variants precompiled
# for CRuby (`Gem::Platform.monoruby_prefer_source`,
# `rubygems/defaults/operating_system.rb`, has the reasons). rubygems
# ranks a platform-specific variant above the source of the same version
# in two places: `InstallerSet#add_always_install`, for the gems named on
# the command line, and `Resolver#search_for`, for their dependencies.
# Both rank what the methods below hand them.
class Gem::Resolver
  module MonorubyPreferSource
    def select_local_platforms(specs)
      Gem::Platform.monoruby_prefer_source(super)
    end
  end
  prepend MonorubyPreferSource

  class InstallerSet
    module MonorubyPreferSource
      def find_all(req)
        Gem::Platform.monoruby_prefer_source(super)
      end
    end
    prepend MonorubyPreferSource
  end
end
