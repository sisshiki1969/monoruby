# Lays out, under ARGV[0], two gem directories and two bundles:
#
#   host/  what a host CRuby installed: the platform-specific variants
#          mrbvar-1.0-<platform>  restricted to a range of Ruby versions,
#                                 as a gem with precompiled extensions is
#          mrbbin-1.0-<platform>  unrestricted, as a gem wrapping a binary is
#   home/  what monoruby installed: the source variants of both
#   app/      a bundle of both gems, locked in both variants
#   app_bin/  a bundle of mrbbin alone
#
# Each `lib/<name>.rb` sets a constant that tells which variant was loaded.
require "rubygems"
require "fileutils"

root = ARGV.fetch(0)
platform = Gem::Platform.local.to_s

def install(dir, name, platform, value, required_ruby_version = nil)
  spec = Gem::Specification.new do |s|
    s.name = name
    s.version = "1.0"
    s.platform = platform if platform
    s.summary = "fixture"
    s.authors = ["monoruby"]
    s.files = ["lib/#{name}.rb"]
    s.require_paths = ["lib"]
    s.required_ruby_version = required_ruby_version if required_ruby_version
  end
  lib = File.join(dir, "gems", spec.full_name, "lib")
  FileUtils.mkdir_p(lib)
  FileUtils.mkdir_p(File.join(dir, "specifications"))
  File.write(File.join(lib, "#{name}.rb"), "#{name.upcase} = #{value.inspect}\n")
  File.write(File.join(dir, "specifications", "#{spec.full_name}.gemspec"), spec.to_ruby)
end

host = File.join(root, "host")
home = File.join(root, "home")
install(host, "mrbvar", platform, :precompiled, [">= 3.0", "< 99.dev"])
install(host, "mrbbin", platform, :binary)
install(home, "mrbvar", nil, :source)
install(home, "mrbbin", nil, :shell)
FileUtils.mkdir_p(File.join(root, "empty"))

{ "app" => %w[mrbbin mrbvar], "app_bin" => %w[mrbbin] }.each do |app, gems|
  dir = File.join(root, app)
  FileUtils.mkdir_p(dir)
  File.write(
    File.join(dir, "Gemfile"),
    "source \"https://rubygems.org\"\n" + gems.map { |g| "gem \"#{g}\"\n" }.join
  )
  File.write(File.join(dir, "Gemfile.lock"), <<~LOCK)
    GEM
      remote: https://rubygems.org/
      specs:
    #{gems.flat_map { |g| ["    #{g} (1.0)", "    #{g} (1.0-#{platform})"] }.join("\n")}

    PLATFORMS
      #{platform}
      ruby

    DEPENDENCIES
    #{gems.map { |g| "  #{g}" }.join("\n")}
  LOCK
end
