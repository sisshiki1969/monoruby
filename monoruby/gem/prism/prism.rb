# frozen_string_literal: true
#
# Prism's native backend for monoruby, standing in for the gem's C
# extension (`prism/prism.so`, which `prism.rb` requires as `prism/prism`
# when RUBY_ENGINE is "ruby").
#
# monoruby links libprism for its own parser, and `src/builtins/prism.rs`
# exposes its serializers as `Prism.__serialize` / `__parse_success?` /
# `__string_query` / `__version`: `Kernel.__prism_setup` below puts them
# (and `AST_VERSION`) on the module, which is no constant until this
# library is required, as in CRuby. Everything else the gem's C extension
# provides is built here the way the gem's FFI backend (`prism/ffi.rb`)
# builds it: the source is parsed into the serialized form and
# `Prism::Serialize` (pure Ruby, part of the gem) turns that into the node
# tree. `dump_options` follows the FFI backend's `serialize_options` to
# pack the options struct `pm_options_read` decodes.
#
# The serialization format is that of the linked libprism, so the gem and
# the library must be the same version; `Prism::VERSION` reports the
# library's.

module Prism
  Kernel.__prism_setup(self)

  VERSION = __version.freeze

  # `prism.rb` registered `prism/serialize`; go through the file that also
  # gives the loader a pure-Ruby byte reader (see there for why).
  autoload :Serialize, "prism/serialize_reader"

  SERIALIZE_PARSE = 0
  SERIALIZE_LEX = 1
  SERIALIZE_PARSE_LEX = 2
  SERIALIZE_PARSE_COMMENTS = 3
  private_constant :SERIALIZE_PARSE, :SERIALIZE_LEX, :SERIALIZE_PARSE_LEX, :SERIALIZE_PARSE_COMMENTS

  class << self
    # Mirror the Prism.dump API by using the serialization API.
    def dump(source, **options)
      dump_common(source, options)
    end

    # Mirror the Prism.dump_file API by using the serialization API.
    def dump_file(filepath, **options)
      options[:filepath] = filepath
      dump_common(read_file(filepath), options)
    end

    # Mirror the Prism.lex API by using the serialization API.
    def lex(code, **options)
      lex_common(code, options)
    end

    # Mirror the Prism.lex_file API by using the serialization API.
    def lex_file(filepath, **options)
      options[:filepath] = filepath
      lex_common(read_file(filepath), options)
    end

    # Mirror the Prism.parse API by using the serialization API.
    def parse(code, **options)
      parse_common(code, options)
    end

    # Mirror the Prism.parse_file API by using the serialization API.
    def parse_file(filepath, **options)
      options[:filepath] = filepath
      parse_common(read_file(filepath), options)
    end

    # Mirror the Prism.parse_stream API: the whole stream is read, then
    # parsed (the C extension parses it line by line as it reads).
    def parse_stream(stream, **options)
      parse_common(stream.read, options)
    end

    # Mirror the Prism.parse_comments API by using the serialization API.
    def parse_comments(code, **options)
      parse_comments_common(code, options)
    end

    # Mirror the Prism.parse_file_comments API by using the serialization API.
    def parse_file_comments(filepath, **options)
      options[:filepath] = filepath
      parse_comments_common(read_file(filepath), options)
    end

    # Mirror the Prism.parse_lex API by using the serialization API.
    def parse_lex(code, **options)
      parse_lex_common(code, options)
    end

    # Mirror the Prism.parse_lex_file API by using the serialization API.
    def parse_lex_file(filepath, **options)
      options[:filepath] = filepath
      parse_lex_common(read_file(filepath), options)
    end

    # Mirror the Prism.parse_success? API by using the serialization API.
    def parse_success?(code, **options)
      __parse_success?(code, dump_options(options))
    end

    # Mirror the Prism.parse_failure? API by using the serialization API.
    def parse_failure?(code, **options)
      !parse_success?(code, **options)
    end

    # Mirror the Prism.parse_file_success? API by using the serialization API.
    def parse_file_success?(filepath, **options)
      options[:filepath] = filepath
      __parse_success?(read_file(filepath), dump_options(options))
    end

    # Mirror the Prism.parse_file_failure? API by using the serialization API.
    def parse_file_failure?(filepath, **options)
      !parse_file_success?(filepath, **options)
    end

    # Mirror the Prism.profile API by using the serialization API.
    def profile(source, **options)
      __serialize(SERIALIZE_PARSE, source, dump_options(options))
      nil
    end

    # Mirror the Prism.profile_file API by using the serialization API.
    def profile_file(filepath, **options)
      options[:filepath] = filepath
      __serialize(SERIALIZE_PARSE, read_file(filepath), dump_options(options))
      nil
    end

    private

    # The C extension maps the file and hands prism the raw bytes; the
    # loader then tags the source with the encoding prism detected.
    def read_file(filepath)
      raise TypeError, "wrong argument type #{filepath.class} (expected String)" unless filepath.is_a?(String)
      raise Errno::EISDIR, filepath if File.directory?(filepath)
      File.binread(filepath)
    end

    def dump_common(code, options) # :nodoc:
      dumped = __serialize(SERIALIZE_PARSE, code, dump_options(options))
      dumped.freeze if options.fetch(:freeze, false)
      dumped
    end

    def lex_common(code, options) # :nodoc:
      serialized = __serialize(SERIALIZE_LEX, code, dump_options(options))
      Serialize.load_lex(code, serialized, options.fetch(:freeze, false))
    end

    def parse_common(code, options) # :nodoc:
      serialized = dump_common(code, options)
      Serialize.load_parse(code, serialized, options.fetch(:freeze, false))
    end

    def parse_comments_common(code, options) # :nodoc:
      serialized = __serialize(SERIALIZE_PARSE_COMMENTS, code, dump_options(options))
      Serialize.load_parse_comments(code, serialized, options.fetch(:freeze, false))
    end

    def parse_lex_common(code, options) # :nodoc:
      serialized = __serialize(SERIALIZE_PARSE_LEX, code, dump_options(options))
      Serialize.load_parse_lex(code, serialized, options.fetch(:freeze, false))
    end

    # Return the value that should be dumped for the command_line option.
    def dump_options_command_line(command_line)
      command_line.each_char.inject(0) do |value, char|
        case char
        when "a" then value | 0b000001
        when "e" then value | 0b000010
        when "l" then value | 0b000100
        when "n" then value | 0b001000
        when "p" then value | 0b010000
        when "x" then value | 0b100000
        else raise ArgumentError, "invalid command_line option: #{char}"
        end
      end
    end

    # Return the value that should be dumped for the version option.
    def dump_options_version(version)
      case version
      when "current"
        version_string_to_number(RUBY_VERSION) || raise(CurrentVersionError, RUBY_VERSION)
      when "latest"
        0 # Handled in pm_parser_init
      when "nearest", nil
        dump = version_string_to_number(RUBY_VERSION)
        return dump if dump
        if RUBY_VERSION < "3.3"
          version_string_to_number("3.3")
        else
          0 # Handled in pm_parser_init
        end
      else
        version_string_to_number(version) || raise(ArgumentError, "invalid version: #{version}")
      end
    end

    # Converts a version string like "4.0.0" or "4.0" into a number.
    # Returns nil if the version is unknown.
    def version_string_to_number(version)
      case version
      when /\A3\.3(\.\d+)?\z/
        1
      when /\A3\.4(\.\d+)?\z/
        2
      when /\A3\.5(\.\d+)?\z/, /\A4\.0(\.\d+)?\z/
        3
      when /\A4\.1(\.\d+)?\z/
        4
      end
    end

    def check_option_type(value, type)
      unless type === value
        actual = Kernel.instance_method(:class).bind_call(value)
        raise TypeError, "wrong argument type #{actual} (expected #{type})"
      end
      value
    end

    def option_string_bytes(value)
      String.instance_method(:b).bind_call(check_option_type(value, String))
    end

    def options_line(value)
      line =
        if Integer === value
          value
        elsif Integer.respond_to?(:try_convert)
          Integer.try_convert(value)
        elsif Kernel.instance_method(:respond_to?).bind_call(value, :to_int, true) # Ruby < 3.1
          value.__send__(:to_int)
        end

      if nil.equal?(line)
        actual = Kernel.instance_method(:class).bind_call(value)
        raise TypeError, "no implicit conversion of #{actual} into Integer"
      end

      check_option_type(line, Integer)
      raise RangeError, "line number out of range: #{line}" unless (-2**31...2**31).cover?(line)

      line
    end

    def dump_options_scopes(scopes)
      scopes = Array.new(check_option_type(scopes, Array))
      bytes = [scopes.length].pack("L")

      scopes.each do |scope|
        forwarding = 0

        case scope
        when Array
          locals = scope
        when Scope
          locals = check_option_type(Scope.instance_method(:locals).bind_call(scope), Array)
          names = check_option_type(Scope.instance_method(:forwarding).bind_call(scope), Array)

          Array.new(names).each do |forward|
            check_option_type(forward, Symbol)

            case forward
            when :*     then forwarding |= 0x1
            when :**    then forwarding |= 0x2
            when :&     then forwarding |= 0x4
            when :"..." then forwarding |= 0x8
            else raise ArgumentError, "invalid forwarding value: #{forward}"
            end
          end
        else
          raise TypeError, "wrong argument type #{scope.class} (expected Array or Prism::Scope)"
        end

        locals = Array.new(locals)
        bytes << [locals.length, forwarding].pack("LC")

        locals.each do |local|
          name = check_option_type(local, Symbol).to_s
          bytes << [name.bytesize, name].pack("La*")
        end
      end

      bytes
    end

    # Convert each option when it is visited, just as build_options_i does in
    # the native extension. The wire format has its own fixed field order.
    def dump_options(options)
      filepath = nil
      line = 1
      encoding = ""
      encoding_locked = 0
      frozen_string_literal = 0
      command_line = 0
      version = nil
      main_script = 0
      partial_script = 0
      freeze_result = false
      attach_comments = 0
      scopes = nil

      options.each do |key, value|
        case key
        when :filepath
          unless nil.equal?(value)
            check_option_type(value, String)
            filepath = value
          end
        when :line
          line = options_line(value) unless nil.equal?(value)
        when :encoding
          if false.equal?(value)
            encoding_locked = 1
          elsif !nil.equal?(value)
            encoding = Encoding.find(value)
            raise ArgumentError, "unknown encoding name - #{value}" unless encoding
            raise ArgumentError, "invalid source encoding" unless encoding.ascii_compatible?
            encoding = encoding.name
          end
        when :frozen_string_literal
          frozen_string_literal = value ? 1 : -1 unless nil.equal?(value)
        when :command_line
          command_line = dump_options_command_line(option_string_bytes(value)) unless nil.equal?(value)
        when :version
          version = dump_options_version(option_string_bytes(value)) unless nil.equal?(value)
        when :scopes
          scopes = dump_options_scopes(value) unless nil.equal?(value)
        when :raise_error
          # This backend only sends the parser options to libprism.
        when :main_script
          main_script = value ? 1 : 0
        when :partial_script
          partial_script = value ? 1 : 0
        when :freeze
          freeze_result = value ? true : false
        when :attach_comments
          attach_comments = value ? 1 : 0
        else
          check_option_type(key, Symbol)
          raise ArgumentError, "unknown keyword: #{key}"
        end
      end

      # Option conversions may have changed the filepath. Snapshot it now with
      # String.new so packing uses the built-in bytesize even if the caller's
      # String subclass overrides it.
      filepath = filepath ? String.new(filepath) : ""
      bytes = [
        filepath.bytesize,
        filepath,
        line,
        encoding.bytesize,
        encoding,
        frozen_string_literal,
        command_line,
        version || dump_options_version(nil),
        encoding_locked,
        main_script,
        partial_script,
        freeze_result ? 1 : 0,
        attach_comments
      ].pack("L a* l L a* c C7")

      bytes << (scopes || [0].pack("L"))
      bytes
    end
  end

  # The class-level queries the C extension adds to StringQuery.
  class StringQuery
    class << self
      def local?(string, version: nil)
        query(0, string, version)
      end

      def constant?(string, version: nil)
        query(1, string, version)
      end

      def method_name?(string, version: nil)
        query(2, string, version)
      end

      def keyword?(string, version: nil)
        query(3, string, version)
      end

      private

      def query(kind, string, version)
        version = Prism.__send__(:dump_options_version, version)
        case Prism.__string_query(kind, string, string.encoding.name, version)
        when -1 then raise ArgumentError, "Invalid or non ascii-compatible encoding"
        when 0 then false
        else true
        end
      end
    end
  end
end
