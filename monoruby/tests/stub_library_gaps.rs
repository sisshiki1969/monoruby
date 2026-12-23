extern crate monoruby;
use monoruby::tests::*;

// Small differences between monoruby's stand-ins for CRuby's C-extension
// libraries and the libraries themselves (#2588).

/// `require "continuation"` loads: `Continuation` and `Kernel#callcc`
/// exist and `callcc` yields a Continuation. (Calling one is out of
/// reach, and is not tried here.)
#[test]
fn continuation_loads() {
    run_test_once(
        r#"
        $VERBOSE = nil
        res = [require("continuation")]
        res << callcc { |c| c.class } << Kernel.callcc { |c| c.class.name }
        res << Continuation.instance_methods(false).sort
        res << Kernel.private_instance_methods(false).include?(:callcc)
        res << (Continuation.new rescue $!.class)
        res
        "#,
    );
}

/// CRuby's Fcntl has the pipe-size commands on Linux and no
/// `F_DUPFD_CLOEXEC`.
#[test]
fn fcntl_constants() {
    run_test_once_live(
        r#"
        require "fcntl"
        [Fcntl.const_defined?(:F_DUPFD_CLOEXEC), Fcntl::VERSION]
        "#,
    );
    #[cfg(target_os = "linux")]
    run_test_once_live(
        r#"
        require "fcntl"
        r, w = IO.pipe
        res = [Fcntl.constants.sort, w.fcntl(Fcntl::F_SETPIPE_SZ, 8192), w.fcntl(Fcntl::F_GETPIPE_SZ)]
        r.close
        w.close
        res
        "#,
    );
}

/// `PTY.spawn` / `PTY.getpty` are module functions: private instance
/// methods of a class that includes PTY.
#[test]
fn pty_spawn_is_a_module_function() {
    run_test_once_live(
        r#"
        require "pty"
        class PtyUser
          include PTY
          def run
            out = +""
            getpty("sh", "-c", "printf 'hi\\n'; sleep 0.2") do |r, w, pid|
              begin; loop { out << r.readpartial(100) }; rescue Errno::EIO, EOFError; end
            end
            out
          end
        end
        [PTY.private_instance_methods(false).sort, PTY.singleton_methods.sort,
         PtyUser.new.run, (PtyUser.new.spawn("true") rescue $!.class), PTY.constants.sort]
        "#,
    );
}
