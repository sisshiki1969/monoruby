# ---------------------------------------------------------------------------
# Pure-Ruby builtins, one file per class/module. Load order is significant:
#  * everything up to `comparable` must not reference Comparable/Enumerable
#    at load time (e.g. ObjectSpace::WeakMap deliberately skips its
#    `include ::Enumerable` because the module is not defined yet);
#  * `io_buffer` (IO::Buffer includes Comparable) loads after `comparable`;
#  * the class files after `enumerable` may `include Enumerable`;
#  * the spec-compat alias fixups inside each class file run when that file
#    loads, after the natives and Ruby methods they re-point.
# ---------------------------------------------------------------------------

require_relative 'basic_object'
require_relative 'kernel'
require_relative 'object'
require_relative 'class'
require_relative 'regexp'
require_relative 'exception'
require_relative 'module'
require_relative 'warning'
require_relative 'process'
require_relative 'file'
require_relative 'thread'
# Loaded when first referenced, as TracePoint is (below): a program that
# starts no Ractor never reads the file (#2620). `__core_autoload` is an
# `autoload` a program does not see: to it the constant is defined, so its
# own `autoload :Pathname, "pathname"` does nothing (#3257).
Object.__core_autoload :Ractor, "#{__dir__}/ractor.rb"
Ruby.__core_autoload :Box, "#{__dir__}/box.rb"
# Every RUBY_* constant under its name in the Ruby module (Ruby 4.0):
# the same objects, not copies.
module Ruby
  VERSION = RUBY_VERSION
  PATCHLEVEL = RUBY_PATCHLEVEL
  DESCRIPTION = RUBY_DESCRIPTION
  ENGINE = RUBY_ENGINE
  ENGINE_VERSION = RUBY_ENGINE_VERSION
  PLATFORM = RUBY_PLATFORM
  COPYRIGHT = RUBY_COPYRIGHT
  RELEASE_DATE = RUBY_RELEASE_DATE
  REVISION = RUBY_REVISION
end
require_relative 'boolean'
require_relative 'marshal'
require_relative 'gc'
require_relative 'object_space'
require_relative 'io'
require_relative 'encoding'

# TOPLEVEL_BINDING is defined by the runtime (Executor::init): a Binding
# over an empty, outer-less frame that the *main script* is then executed
# in (Executor::exec_main_script), so it exposes exactly the main script's
# locals — not this file's.

require_relative 'comparable'
require_relative 'io_buffer'
require_relative 'data'

require_relative 'enumerable'
IO.include(Enumerable)
IO.include(File::Constants)
# `object_space.rb` is loaded well before this, so its `WeakMap` takes
# the module here — CRuby's includes it too.
ObjectSpace::WeakMap.include(Enumerable)
require_relative 'random'
require_relative 'arithmetic_sequence'
require_relative 'numeric'
require_relative 'integer'
require_relative 'range'
require_relative 'array'
require_relative 'rational'
require_relative 'complex'
require_relative 'float'
require_relative 'string'
require_relative 'symbol'
require_relative 'error'
require_relative 'set'
require_relative 'struct'
# Likewise. `require "monitor"` (stub/monitor.rb) loads them too.
Object.__core_autoload :Monitor, "#{__dir__}/monitor.rb"
Object.__core_autoload :MonitorMixin, "#{__dir__}/monitor.rb"
require_relative 'enumerator'
# Likewise: `Enumerable#lazy` / `Enumerator#lazy` name the class.
Enumerator.__core_autoload(:Lazy, "#{__dir__}/lazy.rb")
require_relative 'hash'
require_relative 'file_stat'
require_relative 'proc'
require_relative 'method'
require_relative 'dir'
require_relative 'time'
require_relative 'match_data'
require_relative 'filetest'
require_relative 'env'
# Likewise. `Kernel#Pathname` is in kernel.rb, so that calling it loads
# the class.
Object.__core_autoload :Pathname, "#{__dir__}/pathname_builtins.rb"

# RbConfig is loaded when it is first referenced, as TracePoint is below:
# reading the vendored rbconfig.rb, expanding its ~350 values and rebasing
# them onto this installation was a sixth of every start (#2637), and CRuby
# itself loads rbconfig.rb only for rubygems. `require "rbconfig"` and a
# reference to the constant end in the same place: the vendored file, then
# `stub/monoruby_hooks/rbconfig_rebase.rb` (`Executor::run_load_hooks`),
# which holds what this file used to do to `RbConfig::CONFIG` at start-up.
# `CROSS_COMPILING` is the other constant rbconfig.rb defines.
Object.__core_autoload :RbConfig, 'rbconfig'
Object.__core_autoload :CROSS_COMPILING, 'rbconfig'

# CRuby's default $LOAD_PATH ends with the "gem prelude" tail — the
# site_ruby / vendor_ruby / rubylib directories of RbConfig, each entry
# carrying @gem_prelude_index (rubygems uses it to splice gem paths ahead
# of the defaults). monoruby's load path is built from the runtime host
# probe instead, so append that tail here (skipping entries already
# present) and tag it. Non-existent directories are harmless — CRuby also
# keeps them in $LOAD_PATH.
#
# The directories are the ones rbconfig_rebase.rb gives `sitedir` /
# `vendordir` (`<rubylibprefix>/site_ruby`, `.../vendor_ruby`), under the
# `ruby_version` of the vendored rbconfig.rb and the `arch` the rebase
# sets (RUBY_PLATFORM), derived here without loading RbConfig. The host
# CRuby's `rubylibprefix` / API version come from `Globals::new` (Rust
# side) through two env vars when GEM_PATH points at a host CRuby install;
# without one, the prefix is derived from monoruby's own install root —
# this file lives at `<root>/builtins/startup.rb`.
begin
  host_rubylibprefix = ENV['MONORUBY_HOST_RUBYLIBPREFIX']
  ruby_api_version   = ENV['MONORUBY_HOST_RUBY_API_VERSION']
  host_configured = host_rubylibprefix && !host_rubylibprefix.empty? &&
                    ruby_api_version && !ruby_api_version.empty?
  unless host_configured
    install_root = (File.dirname(File.dirname(File.realpath(__FILE__))) rescue nil)
    host_rubylibprefix =
      if install_root && !install_root.empty?
        "#{install_root}/lib/ruby"
      end
  end
  arch = RUBY_PLATFORM
  # `RbConfig::CONFIG['ruby_version']`: "<major>.<minor>.0". No regexp
  # here — a `$~` write at this top-level scope would leak
  # `defined?($&)` truthiness into user code.
  major, minor = RUBY_VERSION.split('.')
  ver = "#{major}.#{minor}.0"
  if host_rubylibprefix && !host_rubylibprefix.empty?
    site = "#{host_rubylibprefix}/site_ruby"
    vendor = "#{host_rubylibprefix}/vendor_ruby"
  else
    # The install root could not be resolved: whatever RbConfig says.
    site = RbConfig::CONFIG['sitedir']
    vendor = RbConfig::CONFIG['vendordir']
  end
  prelude = []
  if site
    prelude << File.join(site, ver) << File.join(site, ver, arch) << site
  end
  if vendor
    prelude << File.join(vendor, ver) << File.join(vendor, ver, arch) << vendor
  end
  # Without a host CRuby it would be `<install root>/lib/ruby/<api>`,
  # which does not exist (monoruby's own library is `<root>/lib`, already
  # at the head of `$LOAD_PATH`).
  if host_configured
    host_rubylibdir = "#{host_rubylibprefix}/#{ruby_api_version}"
    prelude << host_rubylibdir << File.join(host_rubylibdir, arch)
  end
  prelude.uniq!
  # The prelude must form a CONTIGUOUS tail (everything from sitelibdir
  # to the end carries the ivar, nothing before it does — the spec
  # checks both sides), so a prelude dir already present earlier in
  # $LOAD_PATH is MOVED to the tail. That also matches CRuby's layout:
  # gem dirs come before the default directories.
  # Enumerable is not loaded yet at this point in startup; plain loops.
  i = 0
  while i < prelude.size
    dir = prelude[i]
    entry = nil
    j = 0
    while j < $LOAD_PATH.size
      if $LOAD_PATH[j] == dir
        entry = $LOAD_PATH.delete_at(j)
        break
      end
      j += 1
    end
    entry = dir.dup unless entry
    $LOAD_PATH << entry
    entry.instance_variable_set(:@gem_prelude_index, i)
    i += 1
  end
end


# TracePoint is loaded when it is first referenced (builtins/tracepoint.rb):
# `defined?` and `Object.constants` report it, and a program that traces
# nothing never reads the file.
Object.__core_autoload :TracePoint, "#{__dir__}/tracepoint.rb"

# ARGF is implemented in Rust (builtins/argf.rs); only the
# Enumerable mix-in has to wait until the module exists.
ARGF.class.include(Enumerable)
