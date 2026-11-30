extern crate monoruby;
use monoruby::tests::*;

// The ffi gem's Ruby half over monoruby's stand-in for its C extension
// (`gem/ffi_c.rb`, on Fiddle), compared with the gem's real ffi_c.so on
// CRuby. `require "rubygems"` first: the harness spawns the reference
// CRuby with `--disable=gems`, and ffi is an ordinary gem.

// #2327: `FFI::Library::LIBC` is glibc's `libc.so.6`, as the extension's
// `GNU_LIBC` makes it.
#[test]
#[cfg(target_os = "linux")]
fn ffi_libc_name() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubLibcName
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          attach_function :strlen, [:string], :size_t
        end
        [FFI::Platform::LIBC, FFI::Platform::GNU_LIBC, FFI::Platform::IS_GNU, FfiStubLibcName.strlen("abc")]
        "#,
    );
}

// #2326: what ruby-vips needs from the FFI stand-in at load — a function
// taking a callback type can be attached — and at boot (Active Storage's
// image_processing builds a matrix with `write_array_of_double`): the
// array forms of every fixed-size accessor and their C-name aliases.
#[test]
#[cfg(target_os = "linux")]
fn ffi_callback_param_and_accessor_aliases() {
    run_test_once(
        r#"
        require "rubygems"
        require "ffi"
        module FfiStubLibc
          extend FFI::Library
          ffi_lib FFI::Library::LIBC
          callback :ffi_stub_cmp, [:pointer, :pointer], :int
          attach_function :qsort, [:pointer, :size_t, :size_t, :ffi_stub_cmp], :void
        end
        m = FFI::MemoryPointer.new(:double, 3)
        m.write_array_of_double([1.5, 2, 3])
        r = [FfiStubLibc.respond_to?(:qsort), m.read_array_of_double(3), m.get_array_of_float64(8, 2)]
        m.write_int(-7)
        r << m.read_int << m.read_uint
        i = FFI::MemoryPointer.new(:int8, 4)
        i.write_array_of_char([-1, 2, 3, 4])
        r << i.read_array_of_uchar(2) << i.get_array_of_int16(0, 2) << i.read_array_of_ushort(1)
        i.put_array_of_short(0, [-2, 5])
        r << i.read_array_of_int8(4)
        r
        "#,
    );
}
