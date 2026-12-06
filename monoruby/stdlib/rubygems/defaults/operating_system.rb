# frozen_string_literal: true

# monoruby's rubygems defaults. rubygems requires this file (by name,
# from `$LOAD_PATH`) right after its own `rubygems/defaults.rb`; the
# install's stub tree pins this copy ahead of any the host CRuby's
# packager shipped.
#
# The gems monoruby installs go to a gem home of its own, never the host
# CRuby's. A C extension built by `gem install` on monoruby is linked
# against monoruby's C API layer (doc/c_api.md) and can only be loaded by
# monoruby, while rubygems keys a built extension on
# `extensions/<platform>/<api version>/<gem>` alone — the same path for
# both interpreters. Sharing the gem home would have each install
# overwrite the other's build. The host's gem directories stay on
# `Gem.path` for reading, as before: through `GEM_PATH`, and through
# `default_path` below when a program clears `GEM_PATH`.
module Gem
  ##
  # Where `gem install` puts gems: `~/.monoruby/gems/<api version>`, next
  # to monoruby's other per-user state. `GEM_HOME` overrides it.
  def self.default_dir
    @default_dir ||= File.join(
      Gem.user_home, ".monoruby", "gems", RbConfig::CONFIG["ruby_version"]
    )
  end

  ##
  # The default gems (bundler, json, ...) keep coming from the host CRuby
  # the runtime probe found, when there is one: its
  # `specifications/default` is what `Gem::Specification` enumerates
  # them from. (`MONORUBY_HOST_RUBYLIBPREFIX` is set by `Globals::new`
  # from `GEM_PATH`; see builtins/startup.rb.) Without one — `GEM_PATH`
  # naming a project-local gem directory or a CI cache, or no host CRuby
  # at all — they come from the copy the install root ships
  # (`<root>/default_gems`, the vendored CRuby's, installed by build.rs),
  # so they are known whatever `GEM_PATH` says, as on CRuby (#2330).
  def self.default_specifications_dir
    @default_specifications_dir ||= begin
      host = ENV["MONORUBY_HOST_RUBYLIBPREFIX"]
      dir = host && !host.empty? &&
        File.join(host, "gems", RbConfig::CONFIG["ruby_version"], "specifications", "default")
      if dir && File.directory?(dir)
        dir
      else
        # This file is `<root>/{stub,lib}/rubygems/defaults/operating_system.rb`.
        File.expand_path("../../../default_gems/specifications/default", __dir__)
      end
    end
  end

  ##
  # The default gems' stubs carry the directory their gems live in, and
  # rubygems takes it to be `Gem.default_dir`: on CRuby that is where
  # `specifications/default` is. Here `default_dir` is monoruby's own gem
  # home and the specifications are the host CRuby's or the install
  # root's, so the stubs would point into the gem home, where no default
  # gem is. A full `Gem::Specification` takes its `base_dir` from the
  # file it was loaded from (two levels above `specifications/default`)
  # and is right; Bundler's `StubSpecification` keeps the stub's, so under
  # Bundler `Gem.bin_path("erb", "erb")` named a missing file and a
  # binstub of a default gem's executable raised LoadError (#2382). Give
  # the stubs the directory their specifications are in.
  class Specification
    def self.default_stubs(pattern = "*.gemspec")
      base_dir = File.dirname(File.dirname(Gem.default_specifications_dir))
      gems_dir = File.join base_dir, "gems"
      gemspec_stubs_in(Gem.default_specifications_dir, pattern) do |path|
        Gem::StubSpecification.default_gemspec_stub(path, base_dir, gems_dir)
      end
    end
  end

  class << self
    alias_method :__monoruby_rubygems_default_path, :default_path
  end

  ##
  # rubygems' own default path, then the host CRuby's gem directories:
  # the `GEM_PATH` monoruby started with (`MONORUBY_HOST_GEM_PATH`, set by
  # `Globals::new` from the runtime probe or the caller's `GEM_PATH`).
  # `Gem.path` falls back to this when `GEM_PATH` is unset, and a program
  # may unset it itself — ruby-bench's harness does, then has the host's
  # `bundle install` put the gems in the host's gem home. Before
  # `default_dir` moved to monoruby's own home that was the host's
  # directory, so the fallback found them; now this has to.
  def self.default_path
    host = ENV["MONORUBY_HOST_GEM_PATH"].to_s.split(File::PATH_SEPARATOR)
    (__monoruby_rubygems_default_path + host.reject(&:empty?)).uniq
  end

  class << self
    alias_method :__monoruby_rubygems_load_path_insert_index, :load_path_insert_index
  end

  ##
  # Where activated gems' paths go in `$LOAD_PATH`, and the end of the
  # prefix whose files beat a default gem in `Kernel#require` ("-I beats a
  # default gem"). rubygems takes the first entry tagged
  # `@gem_prelude_index` (sitelibdir). On CRuby everything before it came
  # from `-I` / `RUBYLIB`, and the stdlib (rubylibdir) sits after it.
  # monoruby's own `lib/`, `lib/<arch>` and `ext/` stand where rubylibdir
  # stands, but come first (ahead of the host's site_ruby, which can hold
  # a `gem update --system`'s rubygems) and untagged (ruby/spec wants
  # nothing before sitelibdir tagged). Counting them as `-I` dirs made
  # `require "json"` load the vendored `json.rb` without activating the
  # json gem a dependency (activesupport's `json >= 0`) asked for. The
  # next `require "json/ext/parser"` then activated json 3.x and took its
  # `parser.so` / `generator.so`, mixing two versions. So the index is
  # the first of monoruby's own directories, as rubylibdir's is on CRuby.
  def self.load_path_insert_index
    index = __monoruby_rubygems_load_path_insert_index
    # This file is `<root>/{stub,lib}/rubygems/defaults/operating_system.rb`.
    root = File.expand_path("../../..", __dir__)
    own = [
      File.join(root, "lib"),
      File.join(root, "lib", RbConfig::CONFIG["arch"]),
      File.join(root, "ext"),
    ]
    own_index = $LOAD_PATH.index { |path| own.include?(File.expand_path(path)) }
    own_index && own_index < index ? own_index : index
  end

  ##
  # `--user-install` is kept apart from CRuby's user gems for the same
  # reason: `monoruby` in place of the engine name (`ruby`).
  def self.user_dir
    gem_dir = File.join(Gem.user_home, ".gem")
    gem_dir = File.join(Gem.data_home, "gem") unless File.exist?(gem_dir)
    File.join(gem_dir, "monoruby", RbConfig::CONFIG["ruby_version"])
  end
end
