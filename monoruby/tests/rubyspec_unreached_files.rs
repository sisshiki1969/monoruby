//! Fixes that let whole ruby/spec files (or guarded examples) run on
//! monoruby: `undef_method` of a visibility-only entry (#2391),
//! `Fiddle::Pointer#[]` with one offset (#2392), `RbConfig::TOPDIR`
//! (#2395) and the Linux `File::TMPFILE` / `Process::CLOCK_TAI`
//! constants (#2396). The C API side (#2393, #2394) is in
//! `tests/capi/capi_re.{c,rb}`.

use monoruby::tests::*;

#[test]
fn undef_method_of_a_visibility_only_entry() {
    // `private :m` in a module for a method only an outer class defines
    // records a visibility entry; `undef_method` takes it, as CRuby's
    // search_method finds the ZSUPER entry.
    run_test_once(
        r#"
        class Object; def __vis_only_2391; end; end
        module Kernel; private :__vis_only_2391; end
        k = Kernel.dup
        r = [k.private_instance_methods.include?(:__vis_only_2391)]
        k.class_eval { undef_method :__vis_only_2391 }
        r << k.private_instance_methods.include?(:__vis_only_2391)
        Kernel.send(:undef_method, :__vis_only_2391)
        r << Kernel.private_instance_methods(false).include?(:__vis_only_2391)
        # delegate.rb dups Kernel and undefines its private methods.
        require "delegate"
        r << SimpleDelegator.new([1, 2]).size
        # Shadowed through an included module, and not at all.
        m = Module.new { private :to_s }
        n = Module.new { include m }
        r << (begin; m.send(:undef_method, :to_s); :ok; rescue NameError => e; e.class; end)
        r << (begin; Module.new.send(:undef_method, :__no_such_2391); rescue NameError => e; e.class; end)
        r
        "#,
    );
    run_test_once(
        r#"
        class Object; def __vis_only_2391b; end; end
        a = Module.new { private :__vis_only_2391b }
        b = Module.new { include a }
        b.send(:undef_method, :__vis_only_2391b)
        [b.private_instance_methods.include?(:__vis_only_2391b), a.private_instance_methods(false)]
        "#,
    );
}

#[test]
fn fiddle_pointer_aref_with_one_offset() {
    // fiddle is a bundled gem on CRuby 4.0, which the oracle (run with
    // `--disable=gems`) cannot load: check against CRuby's answer here.
    // A byte is a C `char` (signed on x86-64, unsigned on aarch64 Linux).
    let v = run_test_no_result_check(
        r##"
        require "fiddle"
        s = "Az\x7f\x01\xff".b
        pt = Fiddle::Pointer[s]
        r = []
        20.times { r = [pt[0], pt[1], pt[2], pt[3], pt[4], pt[1, 2].bytes] }
        last = RUBY_PLATFORM.match?(/\A(aarch64|arm64)-linux/) ? 255 : -1
        expected = [65, 122, 127, 1, last, [122, 127]]
        raise "got #{r.inspect}" unless r == expected
        r.size
        "##,
    );
    assert_eq!(v.try_fixnum(), Some(6));
}

#[test]
fn rbconfig_topdir_is_the_prefix() {
    // RbConfig is not loaded under the oracle's `--disable=gems`.
    run_test_once(
        r#"require "rbconfig"; [RbConfig::TOPDIR.is_a?(String), RbConfig::TOPDIR == RbConfig::CONFIG["prefix"]]"#,
    );
}

#[test]
fn linux_open_flags_and_clocks() {
    // Linux-only constants: absent on macOS, on CRuby too.
    run_test_once_live(
        r#"
        r = [defined?(File::TMPFILE), defined?(File::NOATIME), defined?(Process::CLOCK_TAI)]
        if defined?(File::TMPFILE)
          require "tmpdir"
          r << [File::TMPFILE, File::NOATIME, Process::CLOCK_TAI]
          File.open(Dir.tmpdir, File::RDWR | File::TMPFILE) do |f|
            f.write("tmp")
            f.rewind
            r << f.read
          end
          r << Process.clock_gettime(Process::CLOCK_TAI).class
        end
        r
        "#,
    );
}
