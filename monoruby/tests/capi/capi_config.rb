require "capi_config"
C = CapiConfig

# Every name CRuby's ruby/config.h defines (less the ones that describe
# libruby rather than the host), with its expansion.
C.macros.sort.each { |k, v| puts "#{k} #{v}" }
p C.platform == RUBY_PLATFORM
p C.conversions
p C.attributes(false)
p (begin; C.attributes(true); rescue => e; [e.class, e.message]; end)
p C.declared
