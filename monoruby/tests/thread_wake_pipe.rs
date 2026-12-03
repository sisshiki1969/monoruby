//! Descriptors of finished threads, and `rb_fdset_t` past `FD_SETSIZE`
//! (#2376). Each spawns the real binary: the in-process harness shares
//! its descriptor table with every other test running at the time.
//! CRuby 4.0.9 prints exactly the expected strings.

use std::process::Command;

fn run(script: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["--disable=gems", "-e", script])
        .output()
        .expect("spawn monoruby");
    assert!(
        out.status.success(),
        "status {:?}\n{}",
        out.status,
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

/// A finished thread closes its wake pipe when it dies, not when the
/// collector frees the Thread object: joined, killed (also before it
/// ran) and raised-out threads alike.
#[test]
fn finished_threads_release_their_descriptors() {
    let script = r#"
        def nfds = Dir.children("/dev/fd").size
        GC.disable
        # The main thread's own wake pipe, made at its first wait, stays.
        Thread.new { 1 }.join
        base = nfds
        ts = 50.times.map { Thread.new { 1 } }
        ts.each(&:join)
        r = [nfds - base]
        ts = 20.times.map { Thread.new { sleep } }
        Thread.pass until ts.all? { _1.status == "sleep" }
        ts.each(&:kill).each(&:join)
        r << nfds - base
        ts = 20.times.map { t = Thread.new { 1 }; t.kill; t }
        ts.each(&:join)
        r << nfds - base
        Thread.report_on_exception = false
        ts = 20.times.map { Thread.new { raise "x" } }
        ts.each { _1.join rescue nil }
        r << nfds - base
        p r
    "#;
    assert_eq!(run(script), "[0, 0, 0, 0]\n");
}

/// `TCPSocket.new` (socket.so's Happy Eyeballs, `rb_fd_zero` /
/// `rb_fd_set` / `rb_thread_fd_select`) with the connecting socket at
/// descriptor 1087, where `maxfd` is 1088, a multiple of 64: the layer
/// used to write 8 bytes past the set's buffer there, which glibc caught
/// as heap corruption at a later `free` (#2376). Skipped, with the same
/// output, where the descriptor limit cannot be raised that far.
#[test]
fn tcp_connect_with_descriptors_past_fd_setsize() {
    let script = r#"
        require "socket"
        soft, hard = Process.getrlimit(:NOFILE)
        if soft < 1300
          want = hard == Process::RLIM_INFINITY ? 1300 : [hard, 1300].min
          Process.setrlimit(:NOFILE, want, hard) rescue nil
        end
        if Process.getrlimit(:NOFILE)[0] < 1300
          p :ok
          exit
        end
        server = TCPServer.new("127.0.0.1", 0)
        port = server.addr[1]
        ios = []
        ios << File.open(File::NULL) until ios.last && ios.last.fileno >= 1086
        20.times do
          s = TCPSocket.new("localhost", port)
          c = server.accept
          s.close
          c.close
        end
        ios.each(&:close)
        GC.start
        p :ok
    "#;
    assert_eq!(run(script), ":ok\n");
}
