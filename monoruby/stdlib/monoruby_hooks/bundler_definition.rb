# frozen_string_literal: true

# Loaded by monoruby right after Bundler's `bundler/definition.rb`
# (`Executor::run_load_hooks`).
#
# `bundle install` first asks whether the bundle is already installed,
# and a locked gem counts as installed when any of its locked variants
# is. In a bundle the host CRuby installed that is the variant precompiled
# for CRuby, so monoruby's `bundle install` would find nothing to do and
# leave a gem it cannot load. Here the bundle is also incomplete while
# such a variant stands in for a locked source variant that is not
# installed: Bundler then turns to the remote source, and the source
# variant, which comes first on monoruby
# (`monoruby_hooks/bundler_match_platform.rb`), is installed into
# monoruby's gem home and built there.
#
# Only the question `bundle install` asks changes. `Bundler.setup` keeps
# taking whatever variant is installed, so a bundle that the host
# installed and monoruby never did still loads as far as it did before.
module Bundler
  class Definition
    module MonorubySourceVariants
      def missing_specs?
        super || monoruby_source_variant_missing?
      end

      private

      def monoruby_source_variant_missing?
        # Bundler before 2.7 chooses among the variants where monoruby
        # does not put the source variant first
        # (`monoruby_hooks/bundler_match_platform.rb`), so it would not be
        # the one installed.
        return false unless MatchPlatform.respond_to?(:select_best_local_platform_match)
        locked = resolve
        return false unless locked.respond_to?(:partially_missing_specs)
        locked.partially_missing_specs.any? do |missing|
          platform = missing.platform
          next false unless platform.nil? || platform == Gem::Platform::RUBY
          locked[missing.name].any? do |spec|
            !spec.equal?(missing) && Gem::Platform.monoruby_yields_to_source?(spec)
          end
        end
      end
    end
    prepend MonorubySourceVariants
  end
end
