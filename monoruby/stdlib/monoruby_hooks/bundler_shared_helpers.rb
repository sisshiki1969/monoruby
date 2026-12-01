# frozen_string_literal: true

# Loaded by monoruby right after Bundler's `bundler/shared_helpers.rb`
# (`Executor::run_load_hooks`).
#
# `Bundler::SharedHelpers#set_rubylib` (run by `Bundler.setup`, for the
# processes the program spawns) puts the directory Bundler was loaded from
# in front of `RUBYLIB` unless it is `RbConfig::CONFIG["rubylibdir"]`. On
# monoruby `require "bundler"` deliberately loads the *host* CRuby's
# bundler (`Store::search_candidate`'s `bundler_priority`), which lives in
# the host's standard library directory, while `rubylibdir` is monoruby's
# own library (`builtins/startup.rb`). Unshifting the host directory would
# put the host's whole standard library — its rubygems.rb and rbconfig.rb
# among it — ahead of monoruby's in every child monoruby. A child finds
# the host bundler on its own, so that directory is left out; a bundler
# loaded from anywhere else (an installed bundler gem) is still added, as
# on CRuby.
module Bundler
  module SharedHelpers
    module MonorubyRubylib
      private

      def set_rubylib
        prefix = ENV["MONORUBY_HOST_RUBYLIBPREFIX"]
        api = ENV["MONORUBY_HOST_RUBY_API_VERSION"]
        if prefix && api && !prefix.empty? && !api.empty? &&
           File.expand_path(bundler_ruby_lib) == File.expand_path("#{prefix}/#{api}")
          rubylib = (ENV["RUBYLIB"] || "").split(File::PATH_SEPARATOR)
          Bundler::SharedHelpers.set_env "RUBYLIB", rubylib.uniq.join(File::PATH_SEPARATOR)
          return
        end
        super
      end
    end
    # `SharedHelpers` is `extend self`, and Bundler calls it as
    # `SharedHelpers.set_bundle_environment`: the method to amend is the
    # singleton's.
    singleton_class.prepend MonorubyRubylib
  end
end
