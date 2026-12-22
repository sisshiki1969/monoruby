# frozen_string_literal: false

# Loaded by monoruby right after `rbconfig.rb` (`Executor::run_load_hooks`),
# whether that was a `require "rbconfig"` or the first reference to
# `RbConfig` (an autoload, `builtins/startup.rb`). The constants the file
# assigned are still the loading thread's alone at this point, so no other
# thread reads `RbConfig::CONFIG` before it is rebased.
#
# This file lives at `<install root>/stub/monoruby_hooks/rbconfig_rebase.rb`
# (and, as every stub does, at `<install root>/lib/monoruby_hooks/...`).
__install_root = (File.dirname(File.dirname(File.dirname(File.realpath(__FILE__)))) rescue nil)

# The vendored `rbconfig.rb` (snapshotted from the build host's CRuby
# install) hard-codes the build host's `prefix` (e.g.
# `/opt/rbenv/versions/ruby-4.0.2-custom`), because its `TOPDIR`
# detection (`File.dirname(__FILE__).chomp!("/lib/ruby/4.0.0/x86_64-linux")`)
# does not match monoruby's actual install layout (`~/.monoruby/lib`).
# Anything that resolves a Ruby binary via RbConfig — most notably
# mspec's `resolve_ruby_exe`, which requires the path to exist
# (`File.executable?`) — would then fail on every machine that is
# not the build host, breaking ruby/spec runs.
#
# Override the host-specific keys at process startup so they point at
# the actually-running monoruby executable (resolved via
# `/proc/self/exe` on Linux, the executable path the runtime knows on
# macOS). `Gem.ruby`, which rubygems runs `extconf.rb` with, is built from
# these too. User-set `RUBY_EXE` continues to win because consumers read
# it before falling back to RbConfig.
__exe =
  if File.exist?('/proc/self/exe')
    (File.realpath('/proc/self/exe') rescue '/proc/self/exe')
  else
    Process.__executable
  end
if __exe
  exe = __exe
  bindir = File.dirname(exe)
  install_name = File.basename(exe)
  RbConfig::CONFIG['bindir'] = bindir
  RbConfig::CONFIG['ruby_install_name'] = install_name
  RbConfig::CONFIG['RUBY_INSTALL_NAME'] = install_name
  # `prefix` / `exec_prefix` are the parent of bindir in a standard
  # `/bin` layout (works for both `/usr/local/bin/monoruby` and
  # `~/.cargo/bin/monoruby`).
  prefix = File.dirname(bindir)
  RbConfig::CONFIG['prefix'] = prefix
  RbConfig::CONFIG['exec_prefix'] = prefix
  # `TOPDIR` is the installed prefix; the vendored file's detection
  # (above) leaves it nil, which is how CRuby says "not installed, run
  # from the build directory" (#2395). rubygems' installer falls back to
  # the same `dirname(bindir)` when it is nil.
  RbConfig.send(:remove_const, :TOPDIR)
  RbConfig.const_set(:TOPDIR, prefix)
end


# Re-derive host-Ruby-dependent RbConfig keys from env vars populated
# by `Globals::new` (Rust side) when GEM_PATH points at a host CRuby
# install.
#
# The vendored rbconfig.rb captures the *build* host's prefix
# (e.g. `/opt/rbenv/versions/4.0.2`) but expands every `$(rubylibprefix)`
# / `$(libdir)` reference eagerly at load time. After that the only way
# to fix downstream consumers (chiefly `Gem.default_dir`, which sources
# default gems like `bundler` from
# `$(rubylibprefix)/gems/$(ruby_version)`) is to overwrite the expanded
# values directly. The Rust side derives them from GEM_PATH (avoiding
# Ruby-level String operations that would otherwise set `$~` at this
# top-level scope and leak `defined?($&)` truthiness into user code)
# and stashes the result in two env vars; we just read and apply.
host_rubylibprefix = ENV['MONORUBY_HOST_RUBYLIBPREFIX']
ruby_api_version   = ENV['MONORUBY_HOST_RUBY_API_VERSION']
host_configured = host_rubylibprefix && !host_rubylibprefix.empty? &&
                  ruby_api_version && !ruby_api_version.empty?

# Without a configured host CRuby (no GEM_PATH at startup, or a consumer
# such as `Bundler.setup` cleared it), the vendored rbconfig.rb's
# `rubylibprefix` still points at the *build* host's prefix (e.g.
# `/opt/rbenv/versions/ruby-4.0.2-custom/lib/ruby`), which exists on no
# other machine. `Gem.default_dir` (== `<rubylibprefix>/gems/<ruby_version>`)
# would then be that bogus path and `Gem::Specification` enumeration would
# silently come up empty. Fall back to a prefix derived from monoruby's own
# install root (above), so the
# value is at least a real, local path rather than a snapshot-build-machine
# one. (No gems live there in the no-host case, which is fine: enumeration
# is legitimately empty instead of pointed at a nonexistent directory.)
unless host_configured
  install_root = __install_root
  if install_root && !install_root.empty?
    host_rubylibprefix = "#{install_root}/lib/ruby"
    ruby_api_version   = RbConfig::CONFIG['ruby_version']
  end
end

# The host CRuby's own library directory (`<rubylibprefix>/<api>`). It is
# *not* RbConfig's `rubylibdir` (that is monoruby's own library, below),
# but it is what the gem-prelude tail of `$LOAD_PATH` carries.
host_rubylibdir = nil
if host_rubylibprefix && !host_rubylibprefix.empty? && ruby_api_version && !ruby_api_version.empty?
  host_rubylibdir = "#{host_rubylibprefix}/#{ruby_api_version}"
  RbConfig::CONFIG['rubylibprefix']  = host_rubylibprefix
  RbConfig::CONFIG['sitedir']        = "#{host_rubylibprefix}/site_ruby"
  RbConfig::CONFIG['vendordir']      = "#{host_rubylibprefix}/vendor_ruby"
  # libdir is one level above rubylibprefix (rubylibprefix == libdir/ruby).
  RbConfig::CONFIG['libdir']         = File.dirname(host_rubylibprefix)
  # The vendored rbconfig.rb hard-codes ENABLE_SHARED="no" (monoruby is a
  # static binary), which makes Gem.extension_api_version append "-static".
  # That mismatches the host's gem extension layout
  # (".../extensions/<plat>/<api>/" without "-static"), so rubygems/bundler
  # judge every host C-extension gem as having unbuilt extensions and skip
  # it — a Gemfile.lock pinning json/cgi/… then fails with GemNotFound.
  # When we are resolving against a host CRuby's gems, report "yes" so the
  # api version matches and those gems resolve. monoruby still can't run
  # their native .so, but require.rs pins its own pure-Ruby stubs ahead of
  # $LOAD_PATH for the libraries it replaces, so they load the stub. Only
  # meaningful for the host case; leave the vendored value otherwise.
  RbConfig::CONFIG['ENABLE_SHARED']  = 'yes' if host_configured
end

# RbConfig's UNICODE_VERSION / UNICODE_EMOJI_VERSION are the versions the
# *regexp engine's* property tables were generated from (CRuby: Onigmo's
# enc/unicode/<version>/). monoruby's engine is naraku, whose tables are
# newer than the pinned CRuby's (Unicode 18.0 against 17.0), so its own
# versions replace the vendored snapshot's (`Encoding::UNICODE_VERSION` is
# `naraku_regex::UNICODE_VERSION`; Unicode numbers its emoji data after
# itself since 11.0).
RbConfig::CONFIG['UNICODE_VERSION'] = Encoding::UNICODE_VERSION.dup
RbConfig::CONFIG['UNICODE_EMOJI_VERSION'] =
  Encoding::UNICODE_VERSION[0, Encoding::UNICODE_VERSION.rindex('.')]

# Everything else the vendored rbconfig.rb expanded from the snapshot's
# prefix at load time -- `sitelibdir` / `sitearchdir` (which go into
# `$LOAD_PATH` below), `vendorlibdir`, `archlibdir`, `includedir`,
# `datadir`, `mandir`, ... -- still names the snapshotting machine's
# directories (#2354), and so does MAKEFILE_CONFIG, which mkmf writes into
# a Makefile. Put the base keys set above into MAKEFILE_CONFIG and expand
# every key that refers to them, directly or not, again: what
# `RbConfig.fire_update!` does for one key, done once for all of them
# (`__rbconfig_dependents` walks the references natively; in Ruby the walk
# cost three times the rest of the rebase). `arch` goes in too, so the
# `*archdir`s carry the running platform. The keys set *after* this
# (`rubylibdir` / `rubyarchdir`, `arch`, `DLEXT`, ...) are set on the
# expanded result.
begin
  mk = RbConfig::MAKEFILE_CONFIG
  conf = RbConfig::CONFIG
  base = {}
  %w[prefix exec_prefix bindir libdir rubylibprefix sitedir vendordir].each do |k|
    base[k] = conf[k]
  end
  base['RUBY_EXEC_PREFIX'] = conf['exec_prefix']
  base['arch'] = RUBY_PLATFORM
  base.each do |k, v|
    mk[k] = v.dup
    conf[k] = v.dup
  end
  deps = __rbconfig_dependents(mk, base.keys)
  # Reset every dependent to its unexpanded form first, then expand: a
  # key expanded early must not read a dependency's stale value.
  deps.each { |k| conf[k] = mk[k].dup }
  deps.each { |k| RbConfig.expand(conf[k]) }
end

# The vendored rbconfig.rb hard-codes `target_os` / `target_cpu` to
# `linux` / `x86_64` (it is a snapshot of an x86_64-linux CRuby build).
# Platform-aware gems — most notably the `ffi` gem's
# `FFI::Platform::OS` / `LIBSUFFIX` / `mac?` and its `map_library_name`
# — read these keys to pick library naming (`libfoo.so` vs
# `libfoo.dylib`) and search paths (`/opt/homebrew/lib` etc.). Without
# this override, `dlopen` on macOS tries `libfoo.so` and fails for
# every shared library. Derive the values from `RUBY_PLATFORM`, which
# `Globals::new` sets to the actually-running host. When a host CRuby
# was present at build time this is its exact RUBY_PLATFORM, so on
# macOS it carries the Darwin major version (e.g. `arm64-darwin23`);
# otherwise it is a cfg-derived default (`arm64-darwin`, `x86_64-darwin`,
# `aarch64-linux`, or `x86_64-linux`).
#
# `arch` / `sitearch` must reproduce the host's value verbatim
# (including the Darwin version): rubygems keys each gem's built
# C-extension directory on `Gem::Platform.local` — which parses this
# `arch` — so a stripped `arm64-darwin` would look in a nonexistent
# `extensions/arm64-darwin/...` and warn that every C-extension gem is
# unbuilt. host_os/target_os stay version-stripped (`darwin` / `linux`)
# for ffi's substring matching. Avoid regex here — a `$~` write at this
# top-level scope would leak `defined?($&)` truthiness into user code.
__host_cpu, __host_os_full = RUBY_PLATFORM.split('-', 2)
__host_cpu = 'x86_64' if __host_cpu.nil? || __host_cpu.empty?
__host_os_full = 'linux' if __host_os_full.nil? || __host_os_full.empty?
__host_os =
  if __host_os_full.start_with?('darwin') then 'darwin'
  elsif __host_os_full.start_with?('linux') then 'linux'
  else __host_os_full
  end
RbConfig::CONFIG['host_os']    = __host_os
RbConfig::CONFIG['host_cpu']   = __host_cpu
RbConfig::CONFIG['target_os']  = __host_os
RbConfig::CONFIG['target_cpu'] = __host_cpu
# RUBY_PLATFORM is frozen, and no RbConfig value is (#2384).
RbConfig::CONFIG['arch']       = RUBY_PLATFORM.dup
RbConfig::CONFIG['sitearch']   = RUBY_PLATFORM.dup
RbConfig::CONFIG['target']     = "#{__host_cpu}-pc-#{__host_os}"
RbConfig::CONFIG['host']       = "#{__host_cpu}-pc-#{__host_os}"

# `DLEXT` / `SOEXT` come from the same x86_64-linux snapshot, so they
# report `so` on every host. On macOS CRuby reports `bundle` / `dylib`,
# and anything that builds a native library's filename out of them —
# a gem `Fiddle.dlopen`ing its own extension, an mkmf-style probe —
# looks for a name that never exists there.
if __host_os == 'darwin'
  RbConfig::CONFIG['DLEXT'] = 'bundle'
  RbConfig::CONFIG['SOEXT'] = 'dylib'
  if defined?(RbConfig::MAKEFILE_CONFIG)
    RbConfig::MAKEFILE_CONFIG['DLEXT'] = 'bundle'
    RbConfig::MAKEFILE_CONFIG['SOEXT'] = 'dylib'
  end
end

# `rubylibdir` / `rubyarchdir` (and `archdir`, its alias) are the library
# monoruby actually loads: `<install root>/lib`, and `<install root>/ext`,
# where the standard library's C extensions (`etc.so`, `zlib.so`,
# `date_core.so`, ...) are, as they are in CRuby's archdir (#2401) — all
# three on `$LOAD_PATH` (`Globals::new`) — not the host CRuby's
# `<rubylibprefix>/<api>` that the vendored snapshot expands them to.
# Code that narrows `$LOAD_PATH` to "the core library plus some gems"
# builds it from these — bootsnap's `ExplicitRequire.with_gems`, which
# loads msgpack that way — and with the host's directory there a `require
# "rubygems"` inside the narrowed path found the host's rubygems.rb in
# place of the one already loaded, whose `rbconfig.rb` then replaced
# `RbConfig::CONFIG` wholesale. `Gem::BUNDLED_GEMS` reads them as "the
# standard library" and rubygems' extension builder as "already on the
# default load path"; both mean monoruby's own tree. `<install root>/lib/
# <arch>` stays on `$LOAD_PATH` for the `rbconfig.rb` / `rbconfig/sizeof.rb`
# it holds, but no extension is there, so it is not the archdir (ruby/spec
# looks for `etc.so` in it, and `Gem::BUNDLED_GEMS` takes a feature
# resolved under it for the standard library's).
begin
  root = __install_root || File.dirname(File.dirname(__dir__))
  RbConfig::CONFIG['rubylibdir']  = File.join(root, 'lib')
  RbConfig::CONFIG['rubyarchdir'] = File.join(root, 'ext')
  RbConfig::CONFIG['archdir']     = RbConfig::CONFIG['rubyarchdir']
end

# The keys mkmf builds a C extension with: header directory and the
# library to link, pointed at monoruby's own C API layer (reads host_os).
require File.join(__install_root || File.dirname(File.dirname(__dir__)), 'builtins', 'capi_config.rb')
