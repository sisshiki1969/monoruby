# What `gem install` chooses among the variants a remote source offers,
# without a remote source: the candidates are `APISpecification`s, as the
# compact index produces them, handed out by a stand-in set.
require "rubygems"
require "rubygems/resolver"

platform = Gem::Platform.local.to_s

class FakeRemoteSet < Gem::Resolver::Set
  attr_reader :source

  def initialize(platform)
    super()
    @source = Gem::Source.new("https://example.invalid/")
    @data = [
      # A gem with precompiled extensions: the platform variant is
      # restricted to the Ruby versions it was compiled for.
      ["mrbvar", "1.0", "ruby", ">= 3.0"],
      ["mrbvar", "1.0", platform, ">= 3.0, < 99.dev"],
      # An older version that has no source variant.
      ["mrbvar", "0.9", platform, ">= 3.0, < 99.dev"],
      # A gem wrapping a binary: no upper bound.
      ["mrbbin", "1.0", "ruby", ">= 3.0"],
      ["mrbbin", "1.0", platform, ">= 3.0"],
      # A gem monoruby has a stand-in for.
      ["nokogiri", "1.0", "ruby", ">= 3.0"],
      ["nokogiri", "1.0", platform, ">= 3.0, < 99.dev"],
      # A gem named in MONORUBY_BINARY_GEMS.
      ["mrbkeep", "1.0", "ruby", ">= 3.0"],
      ["mrbkeep", "1.0", platform, ">= 3.0, < 99.dev"],
    ]
  end

  def find_all(req)
    @data.select { |name, version,| req.dependency.match?(name, version) }.map do |name, version, plat, ruby|
      spec = Gem::Resolver::APISpecification.new(
        self,
        name: name, number: version, platform: plat, dependencies: [],
        requirements: { ruby: ruby.split(", ") }
      )
      # `add_always_install` wants the full specification, which the real
      # one downloads.
      full = Gem::Specification.new do |s|
        s.name = name
        s.version = version
        s.platform = plat
      end
      spec.define_singleton_method(:spec) { full }
      spec
    end
  end

  def prefetch(reqs); end
end

# The local platform is spelled PLATFORM before the sort, so that the order
# does not depend on how its name compares with "ruby".
def names(specs, platform)
  specs.map { |s| "#{s.name}-#{s.version}-#{s.platform.to_s == platform ? "PLATFORM" : s.platform}" }.sort
end

remote = FakeRemoteSet.new(platform)
result = {}

%w[mrbvar mrbbin nokogiri mrbkeep].each do |name|
  # The gem named on the command line.
  set = Gem::Resolver::InstallerSet.new(:remote)
  set.instance_variable_set(:@remote_set, remote)
  set.ignore_installed = true
  set.add_always_install(Gem::Dependency.new(name))
  top = set.always_install.map(&:full_name)

  # The same gem as a dependency of another.
  request = Gem::Resolver::DependencyRequest.new(Gem::Dependency.new(name), nil)
  resolver = Gem::Resolver.new([], remote)
  possible, = resolver.find_possible(request)
  result[name] = [top, names(possible, platform)]
end

result.each do |name, (top, possible)|
  puts "#{name}: #{top.join(" ")} | #{possible.join(" ")}".gsub("-#{platform}", "-PLATFORM")
end
