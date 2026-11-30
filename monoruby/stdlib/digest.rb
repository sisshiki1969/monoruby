# frozen_string_literal: true
# monoruby-hidden-ivars: true
#
# Digest implementation for monoruby.
#
# The hashing itself is performed natively by `String.__digest`, which
# the `ext/digest` extension (libdigest_native.so, required just below)
# defines. Each algorithm class buffers the input it receives and
# finalizes by calling that one-shot helper — hashing the concatenation of
# all updates is equivalent to streaming, so no native per-instance state
# is needed.

require "digest_native.so"

module Digest
  VERSION = '3.2.0'

  # Autoload algorithm classes on first reference, mirroring CRuby:
  #   Digest::SHA256 / SHA384 / SHA512  -> digest/sha2
  #   Digest::MD5 / SHA1 / ...          -> digest/<name>
  #
  # As CRuby's digest.rb, a library that does not load is reported as the
  # class it was asked for.
  def self.const_missing(name)
    case name
    when :SHA256, :SHA384, :SHA512
      lib = 'digest/sha2'
    else
      lib = File.join('digest', name.to_s.downcase)
    end
    begin
      require lib
    rescue LoadError
      raise LoadError, "library not found for class Digest::#{name} -- #{lib}", caller(1)
    end
    unless const_defined?(name, false)
      raise NameError, "uninitialized constant Digest::#{name}", caller(1)
    end
    const_get(name, false)
  end

  # A mutex for Digest().
  REQUIRE_MUTEX = Thread::Mutex.new

  # Class-level (one-shot) API shared by every algorithm. As in CRuby,
  # `Digest::Class` includes `Digest::Instance` (so `OpenSSL::Digest`,
  # which subclasses it, has the instance API and the same ancestry).
  class Class
    # As CRuby's digest.c: the instance is created with the remaining
    # arguments, and `hexdigest` goes through `digest`, which a subclass
    # may redefine with its arguments in another order
    # (`OpenSSL::Digest.digest(name, data)`).
    def self.digest(*args)
      raise ArgumentError, "no data given" if args.empty?
      str = args.shift
      new(*args).digest(String.try_convert(str) || raise(TypeError, "no implicit conversion of #{str.class} into String"))
    end

    def self.hexdigest(*args)
      digest(*args).unpack1('H*')
    end

    def self.base64digest(str, *args)
      [digest(str, *args)].pack('m0')
    end

    def self.file(name, *args)
      new(*args).file(name)
    end
  end

  # Instance-level API. Subclasses set ALGORITHM / DIGEST_LENGTH /
  # BLOCK_LENGTH (or override the corresponding methods).
  module Instance
    def update(str)
      @__buffer << str.b
      self
    end
    alias << update

    def reset
      @__buffer = ''.b
      self
    end

    # A new, initialized digest of the same kind (`clone.reset`); what
    # rubygems calls on the `OpenSSL::Digest` it writes checksums with.
    def new
      clone.reset
    end

    # The raw digest of the accumulated data, computed natively.
    def finish
      String.__digest(self.class::ALGORITHM, @__buffer)
    end
    private :finish

    # Without an argument, the digest of a copy (`finish` may consume the
    # state it reads: `OpenSSL::Digest`'s does).
    def digest(str = nil)
      return clone.__send__(:finish) if str.nil?
      reset
      update(str)
      value = finish
      reset
      value
    end

    def digest!
      value = finish
      reset
      value
    end

    def hexdigest(str = nil)
      digest(str).unpack1('H*')
    end
    alias to_s hexdigest

    def hexdigest!
      digest!.unpack1('H*')
    end

    def base64digest(str = nil)
      [digest(str)].pack('m0')
    end

    def base64digest!
      [digest!].pack('m0')
    end

    def file(name)
      update(File.binread(name))
    end

    def digest_length
      self.class::DIGEST_LENGTH
    end

    # `rb_digest_instance_length`: whatever `digest_length` answers, so a
    # class that defines only that (`Digest::SHA2`) has these too.
    def length
      digest_length
    end

    def size
      digest_length
    end

    def block_length
      self.class::BLOCK_LENGTH
    end

    def ==(other)
      case other
      when Digest::Instance
        digest == other.digest
      when String
        to_s == other
      else
        false
      end
    end

    def inspect
      "#<#{self.class.name}: #{hexdigest}>"
    end
  end

  class Class
    include Instance
  end

  # Base class for the buffered algorithm implementations.
  class Base < Digest::Class
    # A C struct in CRuby, with no `_dump_data`: `Marshal.dump` refuses it.
    @__no_dump_data = true

    def initialize
      @__buffer = ''.b
    end

    def initialize_copy(other)
      @__buffer = @__buffer.dup
    end
  end
end

# call-seq:
#   Digest(name) -> digest_subclass
#
# Returns a Digest subclass by +name+ in a thread-safe manner even when
# on-demand loading is involved (CRuby's digest.rb; Bundler calls it).
#
#   Digest(:MD5)
#   # => Digest::MD5
#
#   Digest(:Foo)
#   # => LoadError: library not found for class Digest::Foo -- digest/foo
def Digest(name)
  const = name.to_sym
  Digest::REQUIRE_MUTEX.synchronize {
    # Ignore autoload's because it is void when we have #const_missing
    Digest.const_missing(const)
  }
rescue LoadError
  # Constants do not necessarily rely on digest/*.
  if Digest.const_defined?(const)
    Digest.const_get(const)
  else
    raise
  end
end
