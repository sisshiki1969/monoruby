begin
  # Only use a CRuby for this target (the host can differ under QEMU).
  # It runs without the Bundler
  # environment a `Bundler.setup` in this process exported (`RUBYOPT=
  # -rbundler/setup`, `BUNDLER_SETUP`, and `GEM_HOME` pointing at
  # monoruby's own gem home): the query needs no gems, and under that
  # environment the child would set up the bundle against the wrong gem
  # home and print Bundler's errors.
  _env = %w[RUBYOPT BUNDLER_SETUP BUNDLE_GEMFILE BUNDLE_BIN_PATH BUNDLER_VERSION GEM_HOME GEM_PATH]
    .to_h { |k| [k, nil] }
  _result = IO.popen(
    _env,
    ["ruby", "-e", 'exit unless RUBY_PLATFORM == ARGV.first
                     require "rbconfig/sizeof"
                     p [RbConfig::SIZEOF, RbConfig::LIMITS]', RUBY_PLATFORM],
    err: File::NULL, &:read
  )
  _sizeof, _limits = eval(_result)
  raise "failed" unless _sizeof
  RbConfig::SIZEOF = _sizeof
  RbConfig::LIMITS = _limits
rescue
  # LP64 fallback when no matching Ruby is available.
  arm_linux = RUBY_PLATFORM.start_with?("aarch64-linux")
  RbConfig::SIZEOF = {
    "int" => 4, "short" => 2, "long" => 8, "long long" => 8,
    "__int128" => 16, "off_t" => 8, "void*" => 8, "float" => 4,
    "double" => 8, "time_t" => 8, "clock_t" => 8, "size_t" => 8,
    "ptrdiff_t" => 8, "dev_t" => 8,
    "int8_t" => 1, "uint8_t" => 1, "int16_t" => 2, "uint16_t" => 2,
    "int32_t" => 4, "uint32_t" => 4, "int64_t" => 8, "uint64_t" => 8,
    "int128_t" => 16, "uint128_t" => 16,
    "intptr_t" => 8, "uintptr_t" => 8, "ssize_t" => 8,
    "int_least8_t" => 1, "int_least16_t" => 2,
    "int_least32_t" => 4, "int_least64_t" => 8,
    "int_fast8_t" => 1, "int_fast16_t" => 8,
    "int_fast32_t" => 8, "int_fast64_t" => 8,
    "intmax_t" => 8, "sig_atomic_t" => 4,
    "wchar_t" => 4, "wint_t" => 4,
    "wctrans_t" => 8, "wctype_t" => 8,
    "_Bool" => 1, "long double" => 16,
    "float _Complex" => 8, "double _Complex" => 16,
    "long double _Complex" => 32,
    "__float128" => 16,
    "_Decimal32" => 4, "_Decimal64" => 8, "_Decimal128" => 16,
    "__float80" => 16,
  }
  if arm_linux
    RbConfig::SIZEOF.delete("__float128")
    RbConfig::SIZEOF.delete("__float80")
  end
  RbConfig::LIMITS = {
    "CHAR_MIN" => arm_linux ? 0 : -128, "CHAR_MAX" => arm_linux ? 255 : 127,
    "UCHAR_MAX" => 255,
    "SHRT_MIN" => -32768, "SHRT_MAX" => 32767,
    "USHRT_MAX" => 65535,
    "INT_MIN" => -2147483648, "INT_MAX" => 2147483647,
    "UINT_MAX" => 4294967295,
    "LONG_MIN" => -9223372036854775808, "LONG_MAX" => 9223372036854775807,
    "ULONG_MAX" => 18446744073709551615,
    "LLONG_MIN" => -9223372036854775808, "LLONG_MAX" => 9223372036854775807,
    "ULLONG_MAX" => 18446744073709551615,
    "FIXNUM_MIN" => -4611686018427387904, "FIXNUM_MAX" => 4611686018427387903,
    "SIZE_MAX" => 18446744073709551615,
    "SSIZE_MAX" => 9223372036854775807,
    "INTPTR_MAX" => 9223372036854775807,
    "UINTPTR_MAX" => 18446744073709551615,
  }
end
