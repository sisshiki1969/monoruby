use crate::tests::*;

/// Errno messages keep a non-UTF-8 path's exact bytes as an
/// ASCII-8BIT string (CRuby keeps the path's own bytes).
#[test]
fn file_read_is_io_read() {
    // `File.read` and `IO.read` are the same method, so the mode
    // string's encoding parts apply to both — including `BOM|`.
    run_test_once(
        r##"
            path = "/tmp/monoruby_file_read_bom_#{Process.pid}_#{rand(100000)}"
            begin
              r = []
              r << File.method(:read).owner.to_s
              File.binwrite(path, "\xEF\xBB\xBFdata")
              r << File.read(path, mode: "rb:BOM|utf-8").force_encoding("binary")
              File.binwrite(path, "\xFF\xFEd\x00")
              r << File.read(path, mode: "rb:BOM|utf-8").force_encoding("binary").bytes
              File.binwrite(path, "plain")
              r << File.read(path, mode: "rb:BOM|utf-8").force_encoding("binary")
              r << File.read(path, 2)
              r << File.read(path, 2, 1)
              r << File.read(path, encoding: "ASCII-8BIT").encoding.to_s
              r
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn errno_message_binary_path() {
    run_tests(&[
        r##"
            begin
              File.stat("/missing\xE3E4".b)
            rescue SystemCallError => e
              [e.class.to_s, e.message.encoding.to_s, e.message.include?("/missing\xE3E4".b)]
            end
            "##,
        r##"
            begin
              File.ftype("/missing\xE3E4".b)
            rescue SystemCallError => e
              [e.class.to_s, e.message.encoding.to_s, e.message.include?("/missing\xE3E4".b)]
            end
            "##,
        r##"
            begin
              File.size("/missing\xE3E4".b)
            rescue SystemCallError => e
              [e.message.encoding.to_s, e.message.include?("/missing\xE3E4".b)]
            end
            "##,
        r##"
            begin
              File.mtime("/missing\xE3E4".b)
            rescue SystemCallError => e
              [e.message.encoding.to_s, e.message.include?("/missing\xE3E4".b)]
            end
            "##,
        // File.read / File.readlink funnel the same raw-path errnos
        r##"
            begin
              File.read("/missing\xE3E4".b)
            rescue SystemCallError => e
              [e.message.encoding.to_s, e.message.include?("/missing\xE3E4".b)]
            end
            "##,
        r##"
            begin
              File.readlink("/missing\xE3E4".b)
            rescue SystemCallError => e
              [e.message.encoding.to_s, e.message.include?("/missing\xE3E4".b)]
            end
            "##,
        // a plain UTF-8 path keeps the UTF-8 message
        r##"
            begin
              File.stat("/missing_utf8_ぱす")
            rescue SystemCallError => e
              [e.message.encoding.to_s, e.message.include?("ぱす")]
            end
            "##,
    ]);
}

#[test]
fn file_path_ops_preserve_encoding() {
    // basename/extname/split/join/path/absolute_path/expand_path
    // preserve the path argument's encoding in their results.
    run_test_once(
        r##"(p="/foo/bar.baz".encode(Encoding::EUC_JP); [File.basename(p).encoding.name, File.basename(p, ".baz").encoding.name, File.basename(p, ".*"), File.extname(p).encoding.name, File.split(p).map { |x| x.encoding.name }, File.join(p, "q").encoding.name, File.path(p).encoding.name, File.absolute_path(p).encoding.name, File.expand_path("./a".encode(Encoding::Windows_1251)).encoding.name, File.expand_path(p).encoding.name])"##,
    );
}

#[test]
fn file_path_ops_reject_ascii_incompatible() {
    // UTF-16/32 path arguments raise Encoding::CompatibilityError
    // (before the NUL-byte scan — UTF-32 "ab" contains NULs).
    run_test_once(
        r##"(f = ->(x) { begin; x.call; rescue => e; e.class; end }; [f.(-> { File.basename("/foo/bar".encode(Encoding::UTF_16LE)) }), f.(-> { File.path("ab".encode(Encoding::UTF_32BE)) }), f.(-> { File.extname("a.b".encode(Encoding::UTF_16BE)) }), f.(-> { Dir.glob("nope*".encode(Encoding::UTF_16BE)) }), (begin; Dir.glob("x*".encode(Encoding::UTF_16BE)); rescue => e; e.message; end)])"##,
    );
}

#[test]
fn file_expand_path_slashes_and_tilde() {
    // Leading slash runs survive verbatim, interior runs squeeze,
    // ~user expands via getpwnam, mid-path ~ stays literal.
    // ~root is OS-dependent (/root vs /var/root) — live CRuby.
    run_test_once_live(
        r##"[File.expand_path("////some/path"), File.expand_path("//some/path"), File.expand_path("/some////path"), File.expand_path("/a/./b/../c//d/"), File.expand_path("~root/x"), File.expand_path("/~root/a"), File.expand_path("a", "/"), File.expand_path("../../bin", "/tmp/x")]"##,
    );
    // The unknown-user error is CRuby's own, OS-independent — keep
    // it oracle-backed so a live ruby (whose miss lookup can hang
    // for 45 s behind WSL2's nss-systemd) is spawned at most once,
    // at recording time.
    run_test_once(
        r##"(begin; File.expand_path("~no_such_user_zzq"); rescue => e; [e.class, e.message]; end)"##,
    );
}

#[test]
fn file_realpath_component_resolution() {
    // dir/file/../ resolves lexically (no ENOTDIR); a missing
    // intermediate component reports CRuby's realpath error message;
    // a self-referential symlink is ELOOP.
    // /tmp resolves through /private on macOS — live CRuby.
    run_test_once_live(
        r##"(d="/tmp/mono_rp_#{Process.pid}"; Dir.mkdir(d); File.write("#{d}/file", ""); a=(File.realpath("#{d}/file/../")==d); b=(begin; File.realpath("/no_such_dir_zzq/x"); rescue => e; [e.class, e.message]; end); File.symlink("#{d}/self", "#{d}/self"); c=(begin; File.realpath("#{d}/self"); rescue => e; e.class; end); c2=(begin; File.realdirpath("#{d}/self"); rescue => e; e.class; end); File.unlink("#{d}/self"); File.unlink("#{d}/file"); Dir.rmdir(d); [a,b,c,c2])"##,
    );
}

#[test]
fn file_realdirpath_dangling_symlinks() {
    // The final component may be absent; a dangling symlink resolves
    // to its (absent) target; a missing intermediate dir is ENOENT.
    // /tmp resolves through /private on macOS — live CRuby.
    run_test_once_live(
        r##"(d="/tmp/mono_rdp_#{Process.pid}"; Dir.mkdir(d); a=(File.realdirpath("#{d}/missing") == "#{d}/missing"); File.symlink("#{d}/absent_file", "#{d}/link"); b=(File.realdirpath("#{d}/link") == "#{d}/absent_file"); c=(begin; File.realdirpath("#{d}/no_dir/file"); rescue => e; [e.class, e.message.sub(d, "")]; end); File.unlink("#{d}/link"); Dir.rmdir(d); [a, b, c])"##,
    );
}

#[test]
fn file_realpath_result_encoding() {
    // Resolved paths convert to the argument's encoding; realpath
    // forces it when the conversion fails, realdirpath keeps UTF-8.
    run_test_once(
        r##"(d="/tmp/mono_rpe_あ_#{Process.pid}"; Dir.mkdir(d); a=File.realpath(".".encode(Encoding::ISO_8859_1), d).encoding.name; b=File.realdirpath(".".encode(Encoding::ISO_8859_1), d).encoding.name; c=File.realpath(d.encode(Encoding::EUC_JP)).encoding.name rescue c=$!.class; Dir.rmdir(d); [a, b])"##,
    );
}

#[test]
fn file_open_integer_modes() {
    // Integer modes keep their creation bits: CREAT creates,
    // CREAT|EXCL raises EEXIST, TRUNC truncates a read-only open,
    // WRONLY|APPEND appends without truncating.
    run_test_once(
        r##"(f="/tmp/mono_om_#{Process.pid}"; a=File.open(f, File::CREAT) { |x| x.class }; b=(begin; File.open(f, File::CREAT|File::EXCL); rescue => e; e.class; end); File.write(f, "hello\n"); File.open(f, File::WRONLY|File::APPEND) { |x| x.write("more\n") }; c=File.read(f); d=File.open(f, File::TRUNC) { |x| x.gets }; e2=File.read(f); File.delete(f); [a,b,c,d,e2])"##,
    );
}

#[test]
fn file_open_mode_string_x_flag_and_errors() {
    // 'wx' maps to O_EXCL; 'rx'/'ax'/unknown modes raise CRuby's
    // lowercase "invalid access mode"; 4 positional args raise the
    // arity error.
    run_test_once(
        r##"(f="/tmp/mono_x_#{Process.pid}"; a=File.open(f, "wx") { |x| x.write("c") }; b=File.read(f); c=(begin; File.open(f, "wx"); rescue => e; e.class; end); d=(begin; File.open(f, "rx"); rescue => e; [e.class, e.message]; end); e2=(begin; File.open(f, "ax"); rescue => e; e.message; end); g=(begin; File.open(f, "fake"); rescue => e; e.message; end); h=(begin; File.open(f, "w", 0o644, "extra"); rescue => e; [e.class, e.message]; end); File.delete(f); [a,b,c,d,e2,g,h])"##,
    );
}

#[test]
fn file_open_keyword_options() {
    // mode:/flags:/perm: keywords; flags: ORs onto both string and
    // integer modes; binmode+newline is rejected.
    run_test_once(
        r##"(f="/tmp/mono_kw_#{Process.pid}"; File.write(f, ""); a=(begin; File.open(f, "w", flags: File::EXCL) {}; rescue => e; e.class; end); b=(begin; File.open(f, File::WRONLY|File::CREAT, flags: File::EXCL) {}; rescue => e; e.class; end); c=File.open(f, mode: "r") { |x| x.class }; d=(begin; File.open(f, "rb", newline: :universal) {}; rescue => e; [e.class, e.message]; end); File.delete(f); g="/tmp/mono_kw2_#{Process.pid}"; File.open(g, "w", perm: 0o600) {}; h=format("%o", File.stat(g).mode & 0o7777); File.delete(g); [a,b,c,d,h])"##,
    );
}

#[test]
fn file_new_ignores_block_and_fd_creation_flags() {
    // File.new never yields a given block (returns the File), and
    // creation flags on an existing fd raise Errno::EINVAL.
    run_test_once(
        r##"(f="/tmp/mono_nb_#{Process.pid}"; fh=File.new(f, "w") { raise "block called" }; a=fh.class; fh.close; b=File.exist?(f); io=File.new(f); c=(begin; File.new(io.fileno, File::CREAT|File::TRUNC|File::WRONLY); rescue => e; [e.class, e.message]; end); c2=File.new(io.fileno, File::TRUNC, autoclose: false).class; io.close; File.delete(f); [a,b,c,c2])"##,
    );
}

#[test]
fn file_to_path_preserves_open_encoding() {
    // IO#path/#to_path reproduce the exact path argument, including
    // its encoding tag.
    run_test_once(
        r##"(f="/tmp/mono_tpe_#{Process.pid}"; File.write(f, ""); io=File.new(f.encode(Encoding::EUC_JP)); a=[io.to_path.encoding.name, io.path == f]; io.close; File.delete(f); a)"##,
    );
}

#[test]
fn io_write_open_args_option() {
    // IO.write's :open_args — a trailing Hash inside the array is
    // keyword-splatted into File.open.
    run_test_once(
        r##"(f="/tmp/mono_oa_#{Process.pid}"; n=IO.write(f, "hi", open_args: ["w", nil, {encoding: "UTF-8"}]); r=File.read(f); File.delete(f); [n, r])"##,
    );
}

#[test]
fn file_to_path_coercion() {
    // Path arguments accept #to_path objects (CRuby's rb_get_path):
    // absolute_path?, fnmatch, chmod, symlink, lstat, realpath, delete.
    run_test_once(
        r##"(o=Object.new; def o.to_path; "/tmp/mono_tp_#{Process.pid}"; end; p2=Object.new; def p2.to_path; "/tmp/mono_tp2_#{Process.pid}"; end; File.write(o.to_path, "abc"); a=File.absolute_path?(o); b=File.fnmatch("*tp*", o); File.chmod(0o644, o); File.symlink(o, p2); c=File.lstat(p2.to_path).symlink?; d=(File.realpath(p2)==File.realpath(o.to_path)); e2=File.delete(p2, o); [a,b,c,d,e2])"##,
    );
}

#[test]
fn file_size_to_io_and_fd() {
    // File.size/size? accept #to_io objects (fstat on the fd); File#size
    // survives an unlink (fstat) and raises IOError once closed.
    run_test_once(
        r##"(f="/tmp/mono_sz_#{Process.pid}"; File.write(f,"12345"); io=File.open(f); o=Object.new; o.define_singleton_method(:to_io){io}; a=File.size(o); b=File.size?(o); c=File.size?("/tmp/mono_sz_none_#{Process.pid}"); e0="/tmp/mono_sz_e_#{Process.pid}"; File.write(e0,""); d=File.size?(e0); h=io.size; File.delete(f); i=io.size; io.close; j=(begin; io.size; rescue => e; e.class; end); File.delete(e0); [a,b,c,d,h,i,j])"##,
    );
}

#[test]
fn file_utime_nil_truncate_einval_binread_offset() {
    // utime(nil, nil) = "now"; truncate/-length → Errno::EINVAL;
    // #truncate on a read-only stream → IOError; binread with a
    // negative offset → Errno::EINVAL.
    run_test_once(
        r##"(f="/tmp/mono_ut_#{Process.pid}"; File.write(f,"x"*10); n=File.utime(nil, nil, f); a=(Time.now - File.mtime(f) < 600); b=(begin; File.truncate(f, -5); rescue => e; e.class; end); io=File.open(f, "r"); c=(begin; io.truncate(3); rescue => e; e.class; end); io.close; w=File.open(f, "a"); d=(begin; w.truncate(-1); rescue => e; e.class; end); w.close; e2=(begin; File.binread(f, 2, -3); rescue => x; x.class; end); g=File.binread(f, 3, 2); File.delete(f); [n,a,b,c,d,e2,g])"##,
    );
}

#[test]
fn file_extname_edges() {
    run_tests(&[
        r##"File.extname("foo.")"##,
        r##"File.extname(".foo.")"##,
        r##"File.extname("...")"##,
        r##"File.extname("..a")"##,
        r##"File.extname(".profile")"##,
        r##"File.extname("/a.b/c")"##,
        r##"File.extname("a.b.c.d.e")"##,
        r##"File.dirname("/////foo/bar/")"##,
    ]);
}

#[test]
fn file_aliases_and_fd_stat() {
    // unlink/delete and empty?/zero? are true aliases (Method#==);
    // IO#stat / File#stat are fstat(2)-based; File#lstat keeps the
    // opened path's symlink.
    run_test_once(
        r##"(a=(File.method(:unlink)==File.method(:delete)); b=(File.method(:empty?)==File.method(:zero?)); f="/tmp/mono_st_#{Process.pid}"; File.write(f,"12345678"); File.chmod(0o644, f); st=File.stat(f); c=st.inspect.include?("mode=0100644"); io=File.open(f); d=io.stat.file?; e2=io.lstat.file?; io.close; File.delete(f); [a,b,c,d,e2])"##,
    );
}

#[test]
fn file_size_realpath_error_paths() {
    // realpath's basedir also goes through #to_path; File.size error
    // paths: #to_io returning a non-IO, a closed IO, a missing path;
    // birthtime returns a Time (or NotImplementedError on filesystems
    // without btime — identical in both interpreters).
    run_test_once(
        r##"(f="/tmp/mono_ep_#{Process.pid}"; File.write(f,"abc"); base=Object.new; def base.to_path; "/tmp"; end; rel="mono_ep_#{Process.pid}"; a=(File.realpath(rel, base)==File.realpath(f)); bad=Object.new; def bad.to_io; "x"; end; b=(begin; File.size(bad); rescue => e; e.class; end); io=File.open(f); io.close; c2=Object.new; c2.define_singleton_method(:to_io){io}; c=(begin; File.size(c2); rescue => e; e.class; end); d=(begin; File.size("/tmp/mono_ep_none_#{Process.pid}"); rescue => e; e.class; end); g=(begin; File.birthtime(f).class; rescue Exception => e; e.class; end); File.delete(f); [a,b,c,d,g])"##,
    );
}

#[test]
fn file_instance_method_coverage() {
    // File# instance timestamps, #truncate (ftruncate on the fd), and
    // #chmod/#chown (return 0).
    run_test_once(
        r##"(f="/tmp/mono_cov_#{Process.pid}.txt"; File.write(f,"hello world"); io=File.open(f,"r+"); a=(io.mtime==File.mtime(f)); b=io.atime.class; c=io.ctime.class; io.truncate(5); io.close; d=File.read(f); g=File.open(f); e2=g.chmod(0o600); h=g.chown(nil,nil); g.close; File.delete(f); [a,b,c,d,e2,h])"##,
    );
}

#[test]
fn file_directory_and_join_coverage() {
    // File.directory? on an IO / #to_io object and its TypeError branch,
    // File.join array flattening + NUL check, and lexical dirname edges.
    run_test_once(
        r##"(a=File.directory?(STDIN); o=Object.new; def o.to_io; STDIN; end; b=File.directory?(o); c=(begin; File.directory?(1); rescue => e; e.class; end); d=(begin; File.directory?(nil); rescue => e; e.class; end); e2=File.join("a",["b","c"]); f=(begin; File.join("\x00x","y"); rescue => x; [x.class,x.message]; end); [a,b,c,d,e2,f,File.dirname("/.."),File.dirname("./b"),File.dirname("..")])"##,
    );
}

#[test]
fn file_join_encoding_negotiation() {
    // CRuby's `rb_file_join` starts from an empty BINARY buffer, copies
    // the first component's encoding and appends the rest, so the result
    // encoding is negotiated pairwise and content-dependently. The whole
    // 10x10 cross product of (encoding x 7-bit/non-7-bit/empty) is
    // compared against CRuby, including the incompatible pairs.
    run_test_once(
        r##"(s={us7: "a".encode("US-ASCII"), us0: "".encode("US-ASCII"), u87: "b", u8hi: "あ", u80: "", euc: "い".encode("EUC-JP"), euc7: "c".encode("EUC-JP"), bin7: "d".b, binhi: "ÿ".b, bin0: "".b}; r=[]; s.each { |ka, a| s.each { |kb, b| r << (begin; "#{ka}+#{kb}=#{File.join(a, b).encoding.name}"; rescue => e; "#{ka}+#{kb}=#{e.class}: #{e.message}"; end) } }; r)"##,
    );
}

#[test]
fn file_join_encoding_edges() {
    // Three-component folds (the US-ASCII accumulator yielding, and a
    // 7-bit component keeping the accumulated encoding), the BINARY
    // empty result, nested arrays, and the two NUL / ASCII-compatibility
    // complaints — which CRuby words differently for a String component
    // and for one converted through `to_path`, and orders so that an
    // ASCII-incompatible argument outranks an earlier NUL byte.
    run_test_once(
        r##"(f=->(&b){ begin; v=b.call; v.is_a?(String) ? [v.bytes, v.encoding.name] : v; rescue => e; [e.class.to_s, e.message]; end }; o=Object.new; def o.to_path; "a b"; end; [
              f.call { File.join("a".encode("US-ASCII"), "b".encode("US-ASCII"), "c") },
              f.call { File.join("b", "a".encode("US-ASCII"), "c".encode("EUC-JP")) },
              f.call { File.join("あ", "b".b, "c".encode("US-ASCII")) },
              f.call { File.join() },
              f.call { File.join([]) },
              f.call { File.join([], []) },
              f.call { File.join("a".encode("US-ASCII"), ["あ"]) },
              f.call { File.join("a b", "x") },
              f.call { File.join("a b", "x".encode("UTF-16LE")) },
              f.call { File.join(["a b"], "x".encode("UTF-16LE")) },
              f.call { File.join(o, "x") },
              f.call { File.join("あ".encode("UTF-16BE")) },
            ])"##,
    );
}

#[test]
fn basename_suffix() {
    run_tests(&[
        r##"File.basename("complex.so", ".*")"##,
        r##"File.basename("a.tar.gz", ".*")"##,
        r##"File.basename(".bashrc", ".*")"##,
        r##"File.basename("noext", ".*")"##,
        r##"File.basename("/x/y/foo.rb", ".rb")"##,
        r##"File.basename("/x/y/foo.rb")"##,
        r##"File.basename("dir.d/", ".*")"##,
    ]);
}

#[test]
fn join() {
    run_tests(&[
        r##"File.join("a","b")"##,
        r##"File.join("a/","b")"##,
        r##"File.join("a/","/b")"##,
        r##"File.join("a","/b")"##,
        r##"File.join("a",["b",["c",["d"]]])"##,
        r##"File.join("", "a",["b",["c",["d"]]])"##,
        r##"File.join("","","","a")"##,
        r##"File.join([])"##,
        r##"File.join"##,
    ]);
}

#[test]
fn expand_path() {
    // ".." (cwd) and "~" (HOME) are host-dependent: verify against a
    // live CRuby, not the oracle.
    run_test_live(r##"File.expand_path("..")"##);
    run_test(r##"File.expand_path("..", "/tmp")"##);
    run_test_live(r##"File.expand_path("~")"##);
}

#[test]
fn dirname() {
    run_tests(&[
        r##"File.dirname("dir/file.ext")"##,
        r##"File.dirname("file.ext")"##,
        r##"File.dirname("foo/bar/")"##,
        r##"File.basename("dir/file.ext")"##,
        r##"File.basename("file.ext")"##,
        r##"File.basename("foo/bar/")"##,
        r##"File.basename("")"##,
        r##"File.basename("/")"##,
        r##"File.basename("//")"##,
        r##"File.basename("..")"##,
        r##"File.basename("/..")"##,
        r##"File.basename("/../")"##,
        r##"File.basename("/../.")"##,
        r##"File.extname("foo/foo.txt")"##,
        r##"File.extname("foo/foo.tar.gz")"##,
        r##"File.extname("foo/bar")"##,
        r##"File.extname("foo/.bar")"##,
        r##"File.extname("foo.txt/bar")"##,
        r##"File.extname(".foo")"##,
        r##"File.extname("foo.")"##,
    ]);
}

#[test]
fn read() {
    run_test(r##"File.read("../LICENSE-MIT")"##);
    run_test(r##"File.binread("../LICENSE-MIT")"##);
    run_test(r##"File.binread("../LICENSE-MIT", 20)"##);
    run_test(r##"File.binread("../LICENSE-MIT", 20, 10)"##);
    run_test(r##"File.exist?("../LICENSE-MIT")"##);
    run_test(r##"File.exist?("../LICENCE-MIT")"##);
}

#[test]
fn file_() {
    run_test(r##"File.file?("monoruby")"##);
    run_test(r##"File.file?("README.md")"##);
    run_test(r##"File.file?("readme.md")"##);
}

/// `exist?` / `file?` are one `stat` each: a symlink answers for its
/// target, a dangling one is absent, a directory exists but is no file,
/// a trailing slash on a file is ENOTDIR, and a non-path argument is a
/// TypeError — for `File` and `FileTest` alike.
#[test]
fn exist_and_file_are_a_stat() {
    run_test(
        r##"
            d = "/tmp/mono_ex_#{Process.pid}"
            Dir.mkdir(d)
            f = "#{d}/f"
            File.write(f, "x")
            File.symlink(f, "#{d}/link")
            File.symlink("#{d}/nope", "#{d}/dangling")
            res = [
              File.exist?(f), File.file?(f),
              File.exist?(d), File.file?(d),
              File.exist?("#{d}/link"), File.file?("#{d}/link"),
              File.exist?("#{d}/dangling"), File.file?("#{d}/dangling"),
              File.exist?("#{d}/nope"), File.file?("#{d}/nope"),
              File.exist?(""), File.file?(""),
              File.exist?("#{f}/"), File.file?("#{f}/"),
              File.exist?("#{d}/"), File.file?("#{d}/."),
              FileTest.exist?(f), FileTest.file?(d),
              (File.exist?(nil) rescue $!.class), (File.file?(1) rescue $!.class),
            ]
            File.delete("#{d}/link", "#{d}/dangling", f)
            Dir.rmdir(d)
            res
        "##,
    );
}

#[test]
fn directory_() {
    run_test(r##"File.directory?("monoruby")"##);
    run_test(r##"File.directory?("bin")"##);
    run_test(r##"File.directory?("README.md")"##);
    run_test(r##"File.directory?("readme.md")"##);
}

#[test]
fn path() {
    run_test(r##"File.path("/dev/null")"##);
    run_test(
        r##"
        class MyPath
          def to_path
            "../"
          end
        end
        File.path(MyPath.new)
        "##,
    );
}

#[test]
fn realpath() {
    // All host/OS-dependent (cwd-relative, and /tmp resolves through the
    // /private symlink on macOS): verify against a live CRuby.
    run_test_live(r##"File.realpath(".")"##);
    run_test_live(r##"File.realpath("./../../../")"##);
    run_test_live(r##"File.realpath("../monoruby")"##);
    run_test_live(r##"File.realpath("..", "/tmp")"##);
    run_test_live(r##"File.realpath("tmp", "/")"##);
}

#[test]
fn executable_() {
    run_test(r##"File.executable?("/bin/sh")"##);
    run_test(r##"File.executable?("../LICENSE-MIT")"##);
    run_test(r##"File.executable?("nonexistent_file_xyz")"##);
    run_test(r##"FileTest.executable?("/bin/sh")"##);
}

#[test]
fn readable_writable() {
    run_test(r##"File.readable?("/bin/sh")"##);
    run_test(r##"File.readable?("nonexistent_file_xyz")"##);
    run_test(r##"FileTest.readable?("/bin/sh")"##);
    run_test(r##"File.writable?("/tmp")"##);
    run_test(r##"File.writable?("nonexistent_file_xyz")"##);
    run_test(r##"FileTest.writable?("/tmp")"##);
}

#[test]
fn open() {
    // The resolved path differs between monoruby (vendored stdlib under
    // ~/.monoruby/lib) and the reference CRuby (host install), so we
    // assert the shape instead of comparing the absolute path.
    run_test(
        r##"
              res = $LOAD_PATH.resolve_feature_path("pp")
              [res.class, res[0], res[1].is_a?(String), res[1].end_with?("/pp.rb")]
            "##,
    );
    run_test(r##"$LOAD_PATH.resolve_feature_path("zzzz")"##);
}

#[test]
fn umask() {
    run_test_no_result_check(
        r#"
            old = File.umask(0022)
            cur = File.umask
            File.umask(old)
            raise "umask should be Integer" unless cur.is_a?(Integer)
            raise "umask should be 0022" unless cur == 0022
            "#,
    );
}

#[test]
fn fnmatch() {
    run_tests(&[
        r##"File.fnmatch("cat", "cat")"##,
        r##"File.fnmatch("cat", "category")"##,
        r##"File.fnmatch("c*", "cats")"##,
        r##"File.fnmatch("c?t", "cat")"##,
        r##"File.fnmatch("c?t", "cot")"##,
        r##"File.fnmatch("c?t", "ct")"##,
        r##"File.fnmatch("c[ao]t", "cat")"##,
        r##"File.fnmatch("c[ao]t", "cot")"##,
        r##"File.fnmatch("c[ao]t", "cut")"##,
        r##"File.fnmatch?("cat", "cat")"##,
    ]);
}

#[test]
fn absolute_path() {
    run_test(r##"File.absolute_path("/tmp")"##);
    run_test(r##"File.absolute_path?("/tmp")"##);
    run_test(r##"File.absolute_path?("tmp")"##);
}

#[test]
fn absolute_path_relative() {
    run_test(r##"File.absolute_path("foo", "/tmp")"##);
}

#[test]
fn file_split() {
    run_test(r##"File.split("/home/user/file.txt")"##);
    run_test(r##"File.split("file.txt")"##);
    run_test(r##"File.split("/home/user/")"##);
}

#[test]
fn file_new() {
    run_test(
        r#"
            f = File.new("Cargo.toml", "r")
            result = f.read(10).is_a?(String)
            f.close
            result
            "#,
    );
}

/// `File::Stat#birthtime` (#2076) and the timestamps at nanosecond
/// precision, which `File.mtime` and friends used to cut to
/// microseconds. Live: whether the file system records a birth time
/// decides between a Time and NotImplementedError.
#[test]
fn file_stat_birthtime() {
    run_test_once_live(
        r#"
            s = File.stat("Cargo.toml")
            b = begin
              [s.birthtime.class, s.birthtime == File.birthtime("Cargo.toml")]
            rescue NotImplementedError => e
              e.class
            end
            [b, s.mtime == File.mtime("Cargo.toml"), s.atime == File.atime("Cargo.toml"),
             s.ctime == File.ctime("Cargo.toml"),
             (File::Stat.allocate.birthtime rescue $!.class)]
            "#,
    );
}

#[test]
fn file_delete() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_delete_#{Process.pid}"
            File.write(path, "hello")
            n = File.delete(path)
            raise "expected 1" unless n == 1
            raise "file should not exist" if File.exist?(path)
            "#,
    );
}

#[test]
fn file_unlink() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_unlink_#{Process.pid}"
            File.write(path, "hello")
            n = File.unlink(path)
            raise "expected 1" unless n == 1
            raise "file should not exist" if File.exist?(path)
            "#,
    );
}

#[test]
fn file_chmod_test() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_chmod_#{Process.pid}"
            File.write(path, "hello")
            n = File.chmod(0644, path)
            raise "expected 1" unless n == 1
            File.delete(path)
            "#,
    );
}

#[test]
fn file_symlink_test() {
    run_test_no_result_check(
        r#"
            target = "/tmp/monoruby_test_symlink_target_#{Process.pid}"
            link = "/tmp/monoruby_test_symlink_link_#{Process.pid}"
            File.delete(link) if File.exist?(link)
            File.delete(target) if File.exist?(target)
            File.write(target, "hello")
            result = File.symlink(target, link)
            raise "expected 0" unless result == 0
            raise "link should exist" unless File.exist?(link)
            raise "content mismatch" unless File.read(link) == "hello"
            File.delete(link)
            File.delete(target)
            "#,
    );
}

#[test]
fn file_test_real_predicates() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_real_pred_#{Process.pid}"
            File.write(path, "x")
            raise unless FileTest.readable_real?(path) == true
            raise unless FileTest.writable_real?(path) == true
            raise unless File.readable_real?(path) == true
            raise unless FileTest.executable_real?(path) == false
            raise unless FileTest.readable_real?("/tmp/nope_#{Process.pid}_zzz") == false
            File.delete(path)
            "#,
    );
}

#[test]
fn file_readlines_test() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_readlines_#{Process.pid}"
            File.write(path, "line1\nline2\nline3\n")
            lines = File.readlines(path)
            raise "expected 3 lines" unless lines.length == 3
            raise "expected line1" unless lines[0] == "line1\n"
            raise "expected line2" unless lines[1] == "line2\n"
            raise "expected line3" unless lines[2] == "line3\n"
            File.delete(path)
            "#,
    );
}

#[test]
fn file_path() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_path_#{Process.pid}"
            File.write(path, "x")
            f = File.open(path)
            raise "path mismatch" unless f.path == path
            raise "to_path mismatch" unless f.to_path == path
            raise "class mismatch" unless f.path.is_a?(String)
            f.close
            File.delete(path)
            "#,
    );
}

#[test]
fn file_open_with_fd() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_fd_#{Process.pid}"
            File.write(path, "hello fd")
            fd = IO.sysopen(path)
            f = File.open(fd)
            content = f.read
            f.close
            raise "expected 'hello fd' but got '#{content}'" unless content == "hello fd"
            File.delete(path)
            "#,
    );
}

#[test]
fn file_open_mode_binary() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_mode_#{Process.pid}"
            f = File.open(path, "wb")
            f.write("binary")
            f.close
            f = File.open(path, "rb")
            content = f.read
            f.close
            raise "expected 'binary'" unless content == "binary"
            File.delete(path)
            "#,
    );
}

#[test]
fn file_open_mode_with_encoding() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_enc_#{Process.pid}"
            f = File.open(path, "w:UTF-8")
            f.write("encoded")
            f.close
            f = File.open(path, "r:UTF-8")
            content = f.read
            f.close
            raise "expected 'encoded'" unless content == "encoded"
            File.delete(path)
            "#,
    );
}

#[test]
fn file_open_mode_rplus_b() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_rpb_#{Process.pid}"
            File.write(path, "abcdef")
            f = File.open(path, "r+b")
            f.write("XY")
            f.close
            content = File.read(path)
            raise "expected 'XYcdef' but got '#{content}'" unless content == "XYcdef"
            File.delete(path)
            "#,
    );
}

#[test]
fn file_open_invalid_fd() {
    run_test_error(r#"File.open(-1)"#);
    run_test_error(r#"File.open(9999)"#);
}

#[test]
fn file_predicate_aliases() {
    // Pure-Ruby aliases over the existing predicates. Idempotent on
    // any path that exists in the workspace, so safe under run_tests'
    // 25-iteration loop.
    run_tests(&[
        r#"File.empty?("Cargo.toml")"#,
        r#"File.empty?("nonexistent_xyz_qq")"#,
        r#"File.readable_real?("Cargo.toml")"#,
        r#"File.writable_real?("Cargo.toml")"#,
        r#"File.executable_real?("Cargo.toml")"#,
        r#"File.executable_real?("/bin/sh")"#,
        r#"FileTest.empty?("Cargo.toml")"#,
    ]);
}

#[test]
fn file_ftype() {
    run_tests(&[
        r#"File.ftype("Cargo.toml")"#,
        r#"File.ftype(".")"#,
        r#"File.ftype("/dev/null")"#,
    ]);
}

#[test]
fn file_owned_grpowned() {
    run_tests(&[
        r#"File.owned?("Cargo.toml")"#,
        r#"File.grpowned?("Cargo.toml")"#,
        r#"File.owned?("/etc/hostname")"#,
        r#"FileTest.owned?("Cargo.toml")"#,
        r#"FileTest.grpowned?("Cargo.toml")"#,
    ]);
}

#[test]
fn file_mode_predicates() {
    run_tests(&[
        r#"File.setuid?("Cargo.toml")"#,
        r#"File.setgid?("Cargo.toml")"#,
        r#"File.sticky?("Cargo.toml")"#,
        r#"File.sticky?("/tmp")"#,
        r#"FileTest.setuid?("Cargo.toml")"#,
        r#"FileTest.setgid?("Cargo.toml")"#,
        r#"FileTest.sticky?("Cargo.toml")"#,
    ]);
}

#[test]
fn file_world_readable_writable() {
    // Cargo.toml is typically owner-writable but world-readable; the
    // exact mode bits depend on the workspace umask, so compare against
    // CRuby (which runs the same code path on the same file).
    run_tests(&[
        r#"File.world_readable?("Cargo.toml").nil?"#,
        r#"File.world_writable?("Cargo.toml").nil?"#,
        r#"File.world_readable?("/dev/null").nil?"#,
        r#"FileTest.world_readable?("Cargo.toml").nil?"#,
        r#"FileTest.world_writable?("Cargo.toml").nil?"#,
    ]);
}

#[test]
fn file_type_predicates() {
    run_tests(&[
        r#"File.socket?("Cargo.toml")"#,
        r#"File.chardev?("Cargo.toml")"#,
        r#"File.chardev?("/dev/null")"#,
        r#"File.blockdev?("Cargo.toml")"#,
        r#"File.pipe?("Cargo.toml")"#,
        r#"FileTest.chardev?("/dev/null")"#,
        r#"FileTest.pipe?("Cargo.toml")"#,
    ]);
}

#[test]
fn file_identical() {
    run_tests(&[
        r#"File.identical?("Cargo.toml", "Cargo.toml")"#,
        r#"File.identical?("Cargo.toml", "README.md")"#,
        r#"File.identical?("Cargo.toml", "nonexistent_xyz")"#,
        r#"FileTest.identical?("Cargo.toml", "Cargo.toml")"#,
    ]);
}

#[test]
fn file_realdirpath() {
    run_tests(&[
        r#"File.realdirpath(".") == File.realpath(".")"#,
        r#"File.realdirpath("Cargo.toml") == File.realpath("Cargo.toml")"#,
        // Tail component need not exist (parent must, though).
        r#"File.realdirpath("./no_such_file_xyz").end_with?("/no_such_file_xyz")"#,
        r#"File.realdirpath("..", "/tmp")"#,
    ]);
}

#[test]
fn file_time_methods_class() {
    // The exact times will not match across two separate processes, so
    // assert on the returned class and the relative ordering instead.
    run_tests(&[
        r#"File.atime("Cargo.toml").is_a?(Time)"#,
        r#"File.mtime("Cargo.toml").is_a?(Time)"#,
        r#"File.ctime("Cargo.toml").is_a?(Time)"#,
        // mtime <= atime usually holds on a freshly checked-out repo,
        // but is not guaranteed on every filesystem; skip ordering and
        // just validate the type.
        r#"File.atime("Cargo.toml").class.name"#,
    ]);
}

#[test]
fn file_binwrite_basic() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_binwrite_#{Process.pid}_#{rand(100000)}"
            begin
              n = File.binwrite(path, "hello")
              [n, File.binread(path)]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_binwrite_with_offset() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_binwrite_off_#{Process.pid}_#{rand(100000)}"
            begin
              File.binwrite(path, "0123456789")
              File.binwrite(path, "AB", 2)
              File.binread(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_truncate() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_trunc_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "hello world")
              File.truncate(path, 5)
              File.read(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_rename() {
    run_test_once(
        r#"
            base = "/tmp/monoruby_test_rename_#{Process.pid}_#{rand(100000)}"
            from = base + ".from"
            to   = base + ".to"
            begin
              File.write(from, "payload")
              File.rename(from, to)
              [File.exist?(from), File.exist?(to), File.read(to)]
            ensure
              File.unlink(from) rescue nil
              File.unlink(to)   rescue nil
            end
            "#,
    );
}

#[test]
fn file_link_readlink() {
    run_test_once(
        r#"
            base = "/tmp/monoruby_test_link_#{Process.pid}_#{rand(100000)}"
            target = base + ".target"
            sym    = base + ".sym"
            hard   = base + ".hard"
            begin
              File.write(target, "payload")
              File.symlink(target, sym)
              File.link(target, hard)
              [
                File.readlink(sym) == target,
                File.read(hard),
                File.identical?(target, hard),
                File.identical?(target, sym),
              ]
            ensure
              [hard, sym, target].each { |p| File.unlink(p) rescue nil }
            end
            "#,
    );
}

#[test]
fn expand_path_home_encoding() {
    // `~` puts the filesystem-encoded home directory at the head of
    // the result, so the result carries that encoding whatever the
    // argument's own encoding was.
    //
    // A remainder that is *not* all-ASCII is the ordinary
    // String-append incompatibility. Only the BINARY one is
    // asserted: every ASCII-compatible filesystem encoding refuses
    // it, so the answer is the same on every host, while a UTF-8
    // remainder turns on the filesystem encoding's identity — which
    // CRuby reports as UTF8-MAC on macOS while monoruby folds that
    // onto plain UTF-8.
    run_test_once(
        r##"(fs=Encoding.find("filesystem"); f=->(s){ File.expand_path(s).encoding == fs }; g=(begin; File.expand_path("~/" + "\xFF".dup.force_encoding("binary")); :ok; rescue Encoding::CompatibilityError; :incompat; end); [f.call("~"), f.call("~/foo"), f.call("~root"), f.call("~/foo".encode("EUC-JP")), g])"##,
    );
}

#[test]
fn file_raw_byte_paths() {
    // A path (or a symlink target) whose bytes are not valid UTF-8
    // reaches the kernel untouched: CRuby passes the bytes through,
    // it does not render them as `\xHH`.
    run_test_once(
        r##"
            d = "/tmp/monoruby_test_rawpath_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(d)
            begin
              t = "\xE3\x81\x82".dup.force_encoding("binary")
              link = "#{d}/l"
              File.symlink(t, link)
              f = "#{d}/" + t
              File.write(f, "x")
              File.chmod(0600, f)
              [File.readlink(link).bytes, File.stat(f).mode & 0777,
               File.delete(f), File.exist?(f)]
            ensure
              File.unlink(link) rescue nil
              Dir.rmdir(d) rescue nil
            end
            "##,
    );
}

#[test]
fn file_readlink_encoding() {
    // CRuby tags the link target with `Encoding.find("filesystem")`
    // (a plain associate: the bytes pass through untouched even when
    // they are not valid in it), not with a fixed UTF-8.
    run_test_once(
        r#"
            sym = "/tmp/monoruby_test_rl_enc_#{Process.pid}_#{rand(100000)}.sym"
            target = "\u3042/target"
            begin
              File.symlink(target, sym)
              s = File.readlink(sym)
              [s.bytes == target.bytes, s.encoding.name == Encoding.find("filesystem").name]
            ensure
              File.unlink(sym) rescue nil
            end
            "#,
    );
}

#[test]
fn file_utime_roundtrip() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_utime_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "x")
              t = Time.at(1_700_000_000)
              File.utime(t, t, path)
              [File.atime(path).to_i, File.mtime(path).to_i]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_open_with_integer_mode() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_intmode_#{Process.pid}_#{rand(100000)}"
            begin
              f = File.new(path, File::WRONLY | File::CREAT | File::TRUNC)
              f.write("ok")
              f.close
              File.read(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_open_with_mode_kw() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_modekw_#{Process.pid}_#{rand(100000)}"
            begin
              f = File.new(path, mode: "w")
              f.write("ok")
              f.close
              File.read(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_lutime() {
    // lutime updates timestamps on the symlink itself rather than its
    // target. Verify the call returns the count of paths processed and
    // that the target's mtime is unchanged afterwards (only the link's
    // metadata moves).
    run_test_once(
        r##"
            base = "/tmp/monoruby_test_lutime_#{Process.pid}_#{rand(100000)}"
            target = base + ".target"
            sym    = base + ".sym"
            begin
              File.write(target, "x")
              File.symlink(target, sym)
              orig = File.mtime(target).to_i
              t = Time.at(1_700_000_000)
              n = File.lutime(t, t, sym)
              [n, File.mtime(target).to_i == orig]
            ensure
              [sym, target].each { |p| File.unlink(p) rescue nil }
            end
            "##,
    );
}

#[test]
fn file_chown_unchanged() {
    // Pass nil/nil so chown is a no-op (kernel leaves uid/gid alone)
    // and only validates the path. CRuby and monoruby should both
    // return the count of paths processed.
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_chown_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "x")
              n = File.chown(nil, nil, path)
              [n, File.owned?(path)]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_lchown_unchanged() {
    run_test_once(
        r#"
            base = "/tmp/monoruby_test_lchown_#{Process.pid}_#{rand(100000)}"
            target = base + ".target"
            sym    = base + ".sym"
            begin
              File.write(target, "x")
              File.symlink(target, sym)
              n = File.lchown(nil, nil, sym)
              n
            ensure
              [sym, target].each { |p| File.unlink(p) rescue nil }
            end
            "#,
    );
}

#[test]
fn file_mkfifo() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_mkfifo_#{Process.pid}_#{rand(100000)}"
            begin
              File.mkfifo(path)
              [File.pipe?(path), File.ftype(path)]
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn file_birthtime_class() {
    // birthtime is unsupported on some filesystems and raises
    // NotImplementedError. Run inside `rescue` so monoruby/CRuby agree
    // on the rescued shape regardless of the underlying FS.
    run_test_once(
        r#"
            t = File.birthtime("Cargo.toml") rescue :unsupported
            t == :unsupported || t.is_a?(Time)
            "#,
    );
}

// ----- error patterns --------------------------------------------------

#[test]
fn file_ftype_nonexistent_raises() {
    run_test_error(r#"File.ftype("monoruby_no_such_file_xyz_qq")"#);
}

#[test]
fn file_readlink_not_a_link_raises() {
    run_test_error(r#"File.readlink("Cargo.toml")"#);
}

#[test]
fn file_truncate_nonexistent_raises() {
    run_test_error(r#"File.truncate("monoruby_no_such_file_xyz", 0)"#);
}

#[test]
fn file_rename_nonexistent_raises() {
    run_test_error(r#"File.rename("monoruby_no_such_file_xyz", "/tmp/monoruby_target_qq")"#);
}

#[test]
fn file_link_existing_target_raises() {
    // Target already exists → EEXIST.
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_link_eexist_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "x")
              raised = false
              begin
                File.link("Cargo.toml", path)
              rescue SystemCallError
                raised = true
              end
              raised
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_chown_on_missing_path_raises() {
    run_test_error(r#"File.chown(nil, nil, "monoruby_no_such_file_xyz_qq")"#);
}

#[test]
fn file_mkfifo_existing_raises() {
    // Calling mkfifo on a path that already exists returns EEXIST.
    run_test_error(r#"File.mkfifo("Cargo.toml")"#);
}

#[test]
fn file_utime_missing_path_raises() {
    run_test_error(r#"File.utime(Time.now, Time.now, "monoruby_no_such_file_xyz_qq")"#);
}

#[test]
fn file_realdirpath_missing_parent_raises() {
    run_test_error(r#"File.realdirpath("/no_such_directory_xyz_qq/file")"#);
}

#[test]
fn file_binwrite_negative_offset_raises() {
    run_test_error(
        r##"
            path = "/tmp/monoruby_test_binwneg_#{Process.pid}"
            File.binwrite(path, "x", -5)
            "##,
    );
}

#[test]
fn file_binread_negative_length_raises() {
    run_test_error(r#"File.binread("Cargo.toml", -1)"#);
}

#[test]
fn file_truncate_negative_length_raises() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_trunc_neg_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "hello")
              raised = false
              begin
                File.truncate(path, -1)
              rescue ArgumentError, Errno::EINVAL
                raised = true
              end
              raised
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

/// `File.write(name, string, offset=nil, **opts)` — CRuby's full
/// arity. Before this was `(name, string)` (2 args max), so any
/// keyword (`mode:`, `perm:`, `encoding:`) raised ArgumentError
/// before reaching the I/O. The fix is registration-only: the
/// extra args are accepted for compatibility and ignored.
#[test]
fn file_write_accepts_perm_kwarg() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_filewrite_perm_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "hello", perm: 0o600)
              File.read(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_filewrite_kw_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "data", mode: "w", encoding: "UTF-8")
              File.read(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_stat_fields_and_predicates() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_stat_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "rubinius")
              s = File.stat(path)
              [
                s.class.name,
                s.size,
                s.file?,
                s.directory?,
                s.ino.is_a?(Integer),
                s.mode.is_a?(Integer),
                s.nlink.is_a?(Integer),
                s.uid.is_a?(Integer),
                s.gid.is_a?(Integer),
                s.ftype,
                s.zero?,
                s.size?,
                s.mtime.is_a?(Time),
                s.blksize.is_a?(Integer),
                s.blocks.is_a?(Integer),
                File::Stat.new(path).file?,
                File.lstat(path).file?,
              ]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
    // Directory ftype / predicate.
    run_test_once(r#"[File.stat("/tmp").directory?, File.stat("/tmp").ftype]"#);
}

#[test]
fn file_stat_missing_raises() {
    run_test_error(r#"File.stat("/nonexistent_monoruby_stat_path_xyz")"#);
    run_test_error(r#"File::Stat.new("/nonexistent_monoruby_stat_path_xyz")"#);
}

#[test]
fn file_instance_stat_method() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_instat_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "rubinius")
              f = File.open(path)
              begin
                s = f.stat
                [s.class.name, s.size, s.file?]
              ensure
                f.close
              end
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

/// The timestamps of `File.stat`, `File.lstat`, `File#stat`,
/// `File#lstat`, `File::Stat.new` and `File.atime` / `File.mtime` are
/// made without sending `Time.at`, as CRuby makes them. Sending it ran
/// a Ruby-level `Time.at` (ActiveSupport's `at_with_coercion`) in the
/// middle of filling a `File::Stat` in, and a collection there freed
/// the new object (a "Dead object" panic) or the Times already made
/// (`File::Stat.new`'s atime / mtime then read another Time's cell).
#[test]
fn file_stat_survives_gc_in_time_at() {
    run_test_once(
        r#"
            $at_calls = 0
            class << Time
              alias_method :__stat_gc_orig_at, :at
              def at(*args, **kw)
                $at_calls += 1
                GC.start
                __stat_gc_orig_at(*args, **kw)
              end
            end
            path = "/tmp/monoruby_test_stat_gc_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "rubinius")
              File.utime(1000, 2000, path)
              stats = 3.times.flat_map do
                [File.stat(path), File.lstat(path), File.open(path) { _1.stat },
                 File.open(path) { _1.lstat }, File::Stat.new(path)]
              end
              [
                stats.map { |s| [s.class, s.size, s.atime.to_i, s.mtime.to_i, s.atime.equal?(s.mtime)] }.uniq,
                File.atime(path).to_i, File.mtime(path).to_i, $at_calls,
              ]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_open_integer_flags_no_truncate() {
    // WRONLY|CREAT without TRUNC must not truncate an existing
    // file; bare WRONLY opens an existing file without creating.
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_flags_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "hello")
              File.open(path, File::WRONLY | File::CREAT) { |f| f.write("A") }
              a = File.read(path)
              File.open(path, File::WRONLY) { |f| f.write("B") }
              b = File.read(path)
              [a, b]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

/// `File.new` / `File.open` given a raw file descriptor. The fresh File
/// is reachable only from a Rust local while `init_io_encodings` and
/// the `File::new() does not take block` warning re-enter Ruby, which
/// is what the rooting guards. Also covers the encoding-mode default
/// derived from the fd's access mode when no String mode is passed.
#[test]
fn file_from_fd_modes_and_block() {
    run_test_once(
        r#"
            path = "/tmp/mono_cov_file_fd_#{Process.pid}"
            begin
              File.write(path, "hello")
              # Read-only fd, no mode argument -> "r".
              f = File.new(IO.sysopen(path, "r"))
              a = [f.class, f.read]
              f.close
              # Write-only fd -> "w"; read-write fd -> "r+".
              f = File.new(IO.sysopen(path, "w"))
              b = f.class
              f.close
              f = File.new(IO.sysopen(path, "r+"))
              c = f.class
              f.close
              # File.open(fd) with a block closes the File at block exit.
              d = File.open(IO.sysopen(path, "r")) { |io| io.read }
              # File.new(fd) with a block warns and ignores the block.
              f = File.new(IO.sysopen(path, "r")) { |io| :never_called }
              e = [f.class, f.read]
              f.close
              [a, b, c, d, e]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

/// A `SystemCallError` names the C function CRuby failed in, and
/// the `File` class methods that share an implementation there
/// share its name: `apply2files` for the whole chmod / chown /
/// utime / delete family, whatever the Ruby-level method was.
#[test]
fn errno_messages_name_the_function_cruby_fails_in() {
    run_test_once_live(
        r#"
            require "tmpdir"
            Dir.mktmpdir do |d|
              ok = File.join(d, "ok"); File.write(ok, "x")
              sub = File.join(d, "sub"); Dir.mkdir(sub)
              miss = File.join(d, "no")
              {
                delete:   -> { File.delete(miss) },
                unlink:   -> { File.unlink(miss) },
                delete_d: -> { File.delete(sub) },
                chmod:    -> { File.chmod(0600, miss) },
                lchmod:   -> { File.lchmod(0600, miss) },
                chown:    -> { File.chown(nil, nil, miss) },
                lchown:   -> { File.lchown(nil, nil, miss) },
                utime:    -> { File.utime(Time.now, Time.now, miss) },
                truncate: -> { File.truncate(miss, 0) },
                trunc_neg:-> { File.truncate(ok, -1) },
                trunc_dir:-> { File.truncate(sub, 0) },
                readlink: -> { File.readlink(ok) },
                lstat:    -> { File.lstat(miss) },
                stat:     -> { File.stat(miss) },
                chdir:    -> { Dir.chdir(miss) },
                chdir_f:  -> { Dir.chdir(ok) },
                # The block form fails one function further in.
                chdir_blk:-> { Dir.chdir(miss) { 1 } },
                chdir_blkf:-> { Dir.chdir(ok) { 2 } },
              }.map do |name, b|
                begin
                  b.call
                  [name, :ok]
                rescue => e
                  [name, e.class.to_s, e.message.gsub(d, "<D>")]
                end
              end
            end
            "#,
    );
}

/// The calls that name an old and a new path report both, as
/// `(old, new)` — except on `EEXIST`, where CRuby names the second
/// one alone under the helper's own function name.
#[test]
fn errno_messages_carry_both_paths_of_a_two_path_call() {
    run_test_once_live(
        r#"
            require "tmpdir"
            Dir.mktmpdir do |d|
              ok = File.join(d, "ok"); File.write(ok, "x")
              ok2 = File.join(d, "ok2"); File.write(ok2, "y")
              sub = File.join(d, "sub"); Dir.mkdir(sub)
              miss = File.join(d, "no")
              bad = (d + "/\xFF").dup.force_encoding("ASCII-8BIT")
              {
                symlink:   -> { File.symlink("x", File.join(miss, "y")) },
                symlink_e: -> { File.symlink("x", ok) },
                link:      -> { File.link(miss, File.join(d, "l")) },
                link_e:    -> { File.link(ok, ok2) },
                rename:    -> { File.rename(miss, File.join(d, "r")) },
                rename_2:  -> { File.rename(ok, File.join(miss, "y")) },
                rename_nd: -> { File.rename(sub, ok) },
                # A path that is not UTF-8 keeps its own bytes in the
                # message, on both sides of the pair.
                rename_raw:-> { File.rename(bad, File.join(d, "r")) },
                link_raw:  -> { File.link(File.join(d, "l"), bad) },
                symlink_raw: -> { File.symlink("x", bad + "/y") },
              }.map do |name, b|
                begin
                  b.call
                  [name, :ok]
                rescue => e
                  # The encoding is only reported for a message that
                  # carries raw bytes: what an all-ASCII message is
                  # tagged with is #1476, not this.
                  raw = e.message.bytes.any? { |x| x >= 0x80 }
                  [name, e.class.to_s, e.message.gsub(d, "<D>").bytes,
                   raw ? e.message.encoding.name : nil]
                end
              end
            end
            "#,
    );
}

/// `File.chmod` used to walk off the end of its argument list when
/// the mode was missing, which aborted the process rather than
/// raising; `File.lchmod` was absent altogether.
#[test]
fn chmod_wants_a_mode_even_without_a_file() {
    run_test_once_live(
        r#"
            require "tmpdir"
            [
              (File.chmod rescue [$!.class.to_s, $!.message]),
              (File.lchmod rescue [$!.class.to_s, $!.message]),
              File.chmod(0600), File.lchmod(0600), File.delete,
              File.respond_to?(:lchmod),
              Dir.mktmpdir { |d|
                f = File.join(d, "f"); File.write(f, "x")
                [File.lchmod(0600, f), format("%o", File.stat(f).mode & 0777)]
              },
            ]
            "#,
    );
}

/// `File.new(path)` given a block warns and ignores it, returning the
/// open File (the block form is `File.open`).
#[test]
fn file_new_with_block_warns() {
    run_test_once(
        r#"
            path = "/tmp/mono_cov_file_new_#{Process.pid}"
            begin
              File.write(path, "hello")
              f = File.new(path, "r") { |io| :never_called }
              res = [f.class, f.read]
              f.close
              res
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

/// `File.open` / `File.new` keep the Hash they fold the keywords into
/// rooted until the encodings are set: a `to_path` (or a `path:`
/// keyword's `to_str`, on the fd form) collects in between.
#[test]
fn file_open_keywords_survive_gc_in_to_path() {
    run_test_once(
        r##"
            class GCPath
              def initialize(s) = @s = s
              def to_path
                GC.start
                $junk = Array.new(2_000) { [_1] }
                @s
              end
              def to_str = to_path
            end
            path = "/tmp/monoruby_test_open_kw_gc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "hello")
            begin
              r = []
              r << 3.times.map { File.open(GCPath.new(path), "r", encoding: "ISO-8859-1") { |f| [f.external_encoding.name, f.read] } }.uniq
              r << 3.times.map { f = File.new(GCPath.new(path), "r", external_encoding: "ISO-8859-1"); e = f.external_encoding.name; f.close; e }.uniq
              r << 3.times.map do
                fd = IO.sysopen(path)
                File.open(fd, "r", path: GCPath.new(path), encoding: "ISO-8859-1") { |f| [f.external_encoding.name, f.path == path] }
              end.uniq
              r
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// Opening a FIFO parks the thread until a writer appears, and the
/// File made after that carries the path's encoding; the String
/// `to_path` made must not be needed by then (the main thread collects
/// meanwhile). A reader that never shows as parked fails the test
/// after a deadline rather than hanging it.
#[test]
fn file_open_fifo_path_survives_gc_while_parked() {
    run_test_once(
        r##"
            class FreshPath
              def initialize(s) = @s = s
              def to_path = String.new(@s)
            end
            fifo = "/tmp/monoruby_test_open_fifo_gc_#{Process.pid}_#{rand(100000)}"
            File.mkfifo(fifo)
            begin
              3.times.map do
                t = Thread.new do
                  File.open(FreshPath.new(fifo), "r", encoding: "ISO-8859-1") { |f| [f.external_encoding.name, f.read] }
                end
                deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + 30
                while t.alive? && t.status != "sleep"
                  if Process.clock_gettime(Process::CLOCK_MONOTONIC) > deadline
                    # Let the reader go (a writer that never blocks) before failing.
                    File.open(fifo, File::WRONLY | File::NONBLOCK) { } rescue nil
                    raise "the reader never parked"
                  end
                  Thread.pass
                end
                GC.start
                $junk = Array.new(2_000) { [_1] }
                File.open(fifo, "w") { |f| f.write("hello") } if t.alive?
                t.value
              end.uniq
            ensure
              File.unlink(fifo)
            end
            "##,
    );
}

/// `File.open { }` keeps the block's value, its exception and its
/// `break` value rooted while a Ruby `close` collects, on the path and
/// the fd forms alike.
#[test]
fn file_open_block_result_survives_gc_in_close() {
    run_test_once(
        r##"
            module CloseGC
              def close
                r = super
                GC.start
                $junk = Array.new(2_000) { [_1] }
                r
              end
            end
            File.prepend(CloseGC)
            class MyErr < StandardError; end
            path = "/tmp/monoruby_test_block_close_gc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "hello world " * 10)
            begin
              r = []
              r << 3.times.map { File.open(path) { |f| f.read + "!" * 30 } }.map(&:size).uniq
              r << 3.times.map { begin; File.open(path) { raise MyErr, "boom" + "!" * 30 }; rescue MyErr => e; [e.class, e.message.size]; end }.uniq
              r << 3.times.map { File.open(path) { |f| break f.read(5) + "-brk" * 10 } }.uniq
              r << 3.times.map do
                fd = IO.sysopen(path)
                File.open(fd) { |f| f.read(5) + "-fd" * 10 }
              end.uniq
              r
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// `File.expand_path`, `absolute_path`, `realpath`, `realdirpath` and
/// `basename` keep the String the first argument's `to_path` made
/// rooted while the second argument's `to_path` / `to_str` collects.
#[test]
fn file_path_functions_survive_gc_in_second_argument() {
    run_test_once(
        r##"
            class FreshPath
              def initialize(s) = @s = s
              def to_path = String.new(@s)
            end
            class GCPath
              def initialize(s) = @s = s
              def to_path
                GC.start
                $junk = Array.new(2_000) { [_1] }
                @s
              end
              alias to_str to_path
            end
            dir = "/tmp/monoruby_test_paths_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            name = "some_reasonably_long_file_name_abcdef.txt"
            File.write("#{dir}/#{name}", "")
            begin
              rel = "some/relative/path/that/is/long/enough/to/matter"
              r = []
              r << 3.times.map { File.expand_path(FreshPath.new(rel), GCPath.new("/base/dir")) }.uniq
              r << 3.times.map { File.absolute_path(FreshPath.new(rel), GCPath.new("/base/dir")) }.uniq
              r << 3.times.map { File.realpath(FreshPath.new(name), GCPath.new(dir)) == File.realpath("#{dir}/#{name}") }.uniq
              r << 3.times.map { File.realdirpath(FreshPath.new("not_there_" + name), GCPath.new(dir)) == File.realdirpath("#{dir}/not_there_#{name}") }.uniq
              r << 3.times.map { File.basename(FreshPath.new("/a/b/#{name}"), GCPath.new(".txt")) }.uniq
              r
            ensure
              File.unlink("#{dir}/#{name}")
              Dir.rmdir(dir)
            end
            "##,
    );
}

/// `File.join` reads a nested Array as it stands at each step, as
/// CRuby does: a `to_path` that clears it ends the walk instead of
/// handing on elements nothing holds any more, and one that drops the
/// Array from its parent does not free it under the walk.
#[test]
fn file_join_reads_array_live() {
    run_test_once(
        r##"
            class Clearer
              def to_path
                $inner.clear
                GC.start
                $junk = Array.new(2_000) { [_1] }
                "a"
              end
            end
            class Dropper
              def to_path
                $outer.clear
                GC.start
                $junk = Array.new(2_000) { [_1] }
                "x"
              end
            end
            def build_inner
              $inner = [Clearer.new, "b" + "c" * 30 + "!", ["d" + "e" * 30 + "!"]]
              nil
            end
            def build_outer
              $outer = [[Dropper.new, "y" + "z" * 30 + "!", "w" + "v" * 30 + "!"]]
              nil
            end
            r = []
            r << 3.times.map { build_inner; File.join($inner) }.uniq
            r << 3.times.map { build_outer; File.join($outer) }.uniq
            r
            "##,
    );
}

/// `File.directory?`, `File.size` and `File.size?` fall back to `to_io`
/// when `to_path` raises, and raise that error when `to_io` gives no
/// IO; its exception object must survive a collection in `to_io`.
#[test]
fn file_stat_predicates_keep_to_path_error_rooted() {
    run_test_once(
        r##"
            class MyErr < StandardError; end
            class NoPath
              def to_path = raise(MyErr.new("bad" + "path"))
              def to_io
                GC.start
                $junk = Array.new(2_000) { [_1] }
                nil
              end
            end
            [
              3.times.map { (File.directory?(NoPath.new) rescue [$!.class, $!.message]) }.uniq,
              3.times.map { (File.size(NoPath.new) rescue [$!.class, $!.message]) }.uniq,
              3.times.map { (File.size?(NoPath.new) rescue [$!.class, $!.message]) }.uniq,
            ]
            "##,
    );
}

/// `File.new` / `File.open` allocate an instance of the class they
/// are called on and dispatch `initialize` (#2130): a subclass's own
/// `initialize` runs, reaches `File#initialize` through `super`, and
/// one that never does leaves the stream uninitialized.
#[test]
fn file_subclass_initialize_runs() {
    run_test_once(
        r##"
            path = "/tmp/mono_file_sub_init_#{Process.pid}"
            File.write(path, "first line\nsecond\n")
            def t; yield; rescue Exception => e; [e.class, e.message]; end
            class FSub1 < File; end
            class FSub2 < File; def initialize; end; end
            class FSub3 < File; def initialize(a, b); super(a); @b = b; end; attr_reader :b; end
            class FSub4 < File; def initialize(*) = (super; @x = 1); attr_reader :x; end
            class FSub5 < File; def initialize(p, **kw); super(p, **kw); end; end
            begin
              [
                t { f = FSub1.new(path); r = [f.class, f.gets]; f.close; r },
                t { FSub1.open(path) { |f| [f.class, f.gets] } },
                t { FSub2.new.read },
                t { FSub2.new.closed? },
                t { FSub2.open { |f| 1 } },
                t { f = FSub3.new(path, 7); r = [f.class, f.b, f.gets]; f.close; r },
                t { FSub4.open(path) { |f| [f.class, f.x, f.path == path] } },
                t { FSub5.open(path, mode: "r") { |f| f.read(5) } },
                t { FSub3.new(path) },
              ]
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// `File#initialize` opens a path on an allocated File, once.
#[test]
fn file_initialize_on_allocated_file() {
    run_test_once(
        r##"
            path = "/tmp/mono_file_alloc_init_#{Process.pid}"
            File.write(path, "first line\n")
            def t; yield; rescue Exception => e; [e.class, e.message]; end
            begin
              [
                t { f = File.allocate; r = f.send(:initialize, path); g = f.gets; f.close; [r.equal?(f), g] },
                t { f = File.new(path); begin; f.send(:initialize, path); ensure; f.close; end },
                t { f = File.new(path); f.close; f.send(:initialize, path) },
                t { File.allocate.read },
                t { File.allocate.path },
                t { File.new },
                t { File.open },
                t { File.new(path, "r", 0644, 1) },
                File.instance_method(:initialize).owner,
                File.instance_method(:initialize).arity,
                File.private_instance_methods(false).include?(:initialize),
                File.method(:new).owner == IO.singleton_class,
                File.method(:open).owner == IO.singleton_class,
                [File.method(:new).arity, File.method(:open).arity],
              ]
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// `File.open` is allocate + `initialize`, not `new` (a redefined
/// `new` or `allocate` is not called), the block goes on to
/// `initialize`, and the close at block exit is skipped for a stream
/// that says it is closed.
#[test]
fn file_open_allocates_and_initializes() {
    run_test_once(
        r##"
            path = "/tmp/mono_file_open_alloc_#{Process.pid}"
            File.write(path, "first line\n")
            def t; yield; rescue Exception => e; [e.class, e.message]; end
            class FBlk < File; def initialize(*a); $bg = block_given?; super; end; end
            class FNew < File; def self.new(*) = raise("new called"); end
            class FAlloc < File; def self.allocate = raise("allocate called"); end
            class FClose < File; def close; $closes = ($closes || 0) + 1; super; end; end
            class IOSub < IO; def initialize(*); end; end
            begin
              [
                t { FBlk.open(path) { |f| $bg } },
                t { FNew.open(path) { |f| f.class } },
                t { FAlloc.open(path) { |f| f.class } },
                t { f = FAlloc.new(path); f.close; f.class },
                t { FClose.open(path) { |f| f.close }; $closes },
                t { FClose.open(path) { |f| 1 }; $closes },
                t { f = File.open(path) { |f| f }; f.closed? },
                t { File.open(path) { |f| f.close; 1 } },
                t { File.open(path) { |f| raise "in block" } },
                t { IOSub.open(1) { |io| io.class } },
              ]
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// The mode and `perm` are each given once, as a positional argument
/// or a keyword; a positional Hash is not an options Hash, and `perm`
/// is converted as an Integer.
#[test]
fn file_open_mode_and_perm_given_once() {
    run_test_once(
        r##"
            path = "/tmp/mono_file_mode_once_#{Process.pid}"
            File.write(path, "first line\n")
            def t; yield; rescue Exception => e; [e.class, e.message]; end
            o = Object.new; def o.to_str = "r"; def o.to_int = 0
            begin
              [
                t { File.open(path, "r", mode: "r") { 1 } },
                t { File.open(path, "q", mode: "r") { 1 } },
                t { File.open(path, File::RDONLY, mode: "r") { 1 } },
                t { File.open(path, nil, mode: "r") { 1 } },
                t { File.open(path, mode: nil) { 1 } },
                t { File.open(path, "r", 0644, perm: 0600) { 1 } },
                t { File.open(path, "r", nil, perm: 0600) { 1 } },
                t { File.open(path, perm: 0600) { 1 } },
                t { File.open(path, "r", "x") { 1 } },
                t { File.open(path, "r", 420.0) { 1 } },
                t { File.open(path, {mode: "r"}) { 1 } },
                t { File.open(path, o) { 1 } },
                t { File.open(nil, "q") { 1 } },
                t { File.open(path, mode: "r", no_such_option: 1) { 1 } },
              ]
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// A descriptor in place of the path makes `File#initialize` act as
/// `IO#initialize` — with at most a mode after it: `perm` is File's
/// own, so three positional arguments always name a path.
#[test]
fn file_new_with_descriptor_is_io_initialize() {
    run_test_once(
        r##"
            path = "/tmp/mono_file_fd_init_#{Process.pid}"
            File.write(path, "\xEF\xBB\xBFfirst line\n")
            def t; yield; rescue Exception => e; [e.class, e.message]; end
            fd = proc { IO.sysopen(path) }
            o = Object.new; def o.to_int = 99_999
            begin
              [
                t { File.new(-1) },
                t { File.new(99_999) },
                t { File.new(o) },
                t { File.new(99_999.5) },
                t { File.new(nil) },
                t { File.new(:sym) },
                t { File.new(1, "w", 0644) },
                t { File.open(fd.(), "r:BOM|UTF-8") { |f| [f.external_encoding.to_s, f.read] } },
                t { File.open(fd.(), encoding: "BOM|UTF-8") { |f| [f.external_encoding.to_s, f.read] } },
                t { File.open(fd.(), "r", encoding: "BOM|UTF-8") { |f| [f.external_encoding.to_s, f.read] } },
                t { IO.open(fd.(), "r:BOM|UTF-8") { |f| [f.external_encoding.to_s, f.read] } },
                t { File.open(path, encoding: "BOM|UTF-8") { |f| [f.external_encoding.to_s, f.read] } },
                t { File.open(path, "r", encoding: "bom|utf-8") { |f| [f.external_encoding.to_s, f.read] } },
                t { File.open(fd.(), "w") { 1 } },
                t { File.open(fd.(), File::RDONLY) { |f| f.gets.size } },
                t { File.open(fd.(), mode: "r", path: "foo") { |f| [f.path, f.to_path, f.class] } },
                t { n = fd.(); begin; File.open(n, "r", mode: "r") { 1 }; ensure; IO.for_fd(n).close; end },
                t { File.open(fd.(), "rb") { |f| [f.binmode?, f.external_encoding.to_s] } },
                t { File.open(fd.(), binmode: true) { |f| [f.binmode?, f.external_encoding.to_s] } },
                t { IO.open(fd.(), "r", binmode: true) { |f| [f.binmode?, f.external_encoding.to_s] } },
                t { n = fd.(); begin; File.open(n, {mode: "r"}) { 1 }; ensure; IO.for_fd(n).close; end },
                t { n = fd.(); begin; IO.new(n, {mode: "r"}); ensure; IO.for_fd(n).close; end },
              ]
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// `IO.new` is allocate + `initialize` for IO itself too, so a
/// redefined `IO#initialize` runs.
#[test]
fn io_new_dispatches_initialize() {
    run_test_once(
        r##"
            path = "/tmp/mono_io_new_init_#{Process.pid}"
            File.write(path, "first line\n")
            class IO
              alias __orig_initialize initialize
              def initialize(*a, **k)
                $io_init = ($io_init || 0) + 1
                __orig_initialize(*a, **k)
              end
            end
            begin
              io = IO.new(IO.sysopen(path))
              r = [io.class, io.gets, $io_init]
              io.close
              r << IO.open(IO.sysopen(path)) { |f| f.gets } << $io_init
              r << IO.method(:new).arity
              r << (IO.new rescue [$!.class, $!.message])
              r << (IO.new(1, "w", 3) rescue [$!.class, $!.message])
            ensure
              class IO
                alias initialize __orig_initialize
              end
              File.unlink(path)
            end
            "##,
    );
}
/// #2209: `external_encoding:` / `internal_encoding:` are
/// `rb_to_encoding` — an unknown name raises, before anything is
/// opened — while the mode string's suffix and `encoding:` warn and
/// keep the default (`parse_mode_enc`).
#[test]
fn open_unknown_encoding_names() {
    run_test_once(
        r##"
            $w = []
            def Warning.warn(m, category: nil) = $w << m.sub(/\A.+?:\d+: warning: /, "LOC ").chomp
            def t
              $w.clear
              v = yield
              [v, $w.dup]
            rescue Exception => e
              [e.class, e.message, $w.dup]
            end
            de = Encoding.default_external
            Encoding.default_external = Encoding::ISO_8859_1
            path = "/tmp/mr_unknown_enc_#{Process.pid}.txt"
            File.binwrite(path, "abc\n")
            made = path + ".made"
            ee = ->(f) { [f.external_encoding.to_s, f.internal_encoding.to_s] }
            fd = -> { IO.sysopen(path) }
            res = [
              # The issue's cases.
              t { File.open(path, external_encoding: "nosuch") { |f| ee.(f) } },
              t { File.open(path, internal_encoding: "nosuch") { |f| ee.(f) } },
              t { File.open(path, encoding: "nosuch") { |f| ee.(f) } },
              t { File.open(path, "r:nosuch") { |f| ee.(f) } },
              t { IO.new(fd.(), external_encoding: "nosuch") },
              t { File.open(path, external_encoding: "BOM|UTF-8") { |f| ee.(f) } },
              # `parse_mode_enc`: the last colon separates, each half is
              # looked up on its own, and `BOM|` wants a UTF name.
              t { File.open(path, encoding: "utf-8:nosuch") { |f| ee.(f) } },
              t { File.open(path, encoding: "nosuch:utf-8") { |f| ee.(f) } },
              t { File.open(path, encoding: "nosuch:nosuch2") { |f| ee.(f) } },
              t { File.open(path, encoding: "euc-jp:utf-8:sjis") { |f| ee.(f) } },
              t { File.open(path, encoding: ":utf-8") { |f| ee.(f) } },
              t { File.open(path, encoding: "") { |f| ee.(f) } },
              t { File.open(path, encoding: "x" * 70) { |f| ee.(f) } },
              t { File.open(path, "r:") { |f| ee.(f) } },
              t { File.open(path, "r:BOM|nosuch") { |f| ee.(f) } },
              t { File.open(path, "r:BOM|euc-jp") { |f| ee.(f) } },
              t { File.open(path, "r:utf-8:-") { |f| ee.(f) } },
              t { File.open(path, "r:utf-8:utf-8") { |f| ee.(f) } },
              t { File.open(path, mode: "r:nosuch") { |f| ee.(f) } },
              # A name that turned out unknown still counts as given:
              # binary mode does not choose ASCII-8BIT, and a second
              # spelling is "twice".
              t { File.open(path, "rb:nosuch") { |f| ee.(f) } },
              t { File.open(path, "rb", encoding: "nosuch") { |f| ee.(f) } },
              t { File.open(path, "rb") { |f| ee.(f) } },
              t { File.open(path, "r:utf-8", encoding: "nosuch") { |f| ee.(f) } },
              t { File.open(path, "r:nosuch", encoding: "utf-8") { |f| ee.(f) } },
              t { File.open(path, "r:utf-8", external_encoding: "nosuch") { |f| ee.(f) } },
              # `rb_to_encoding`: a name or an Encoding, nothing else.
              t { File.open(path, external_encoding: :utf_8) { |f| ee.(f) } },
              t { File.open(path, internal_encoding: 1) { |f| ee.(f) } },
              t { File.open(path, encoding: :utf_8) { |f| ee.(f) } },
              t { File.open(path, external_encoding: "euc-jp:utf-8") { |f| ee.(f) } },
              t { File.open(path, external_encoding: nil) { |f| ee.(f) } },
              t { File.open(path, internal_encoding: nil) { |f| ee.(f) } },
              t { File.open(path, internal_encoding: "-") { |f| ee.(f) } },
              t { File.open(path, external_encoding: "utf-8", internal_encoding: "utf-8") { |f| ee.(f) } },
              t { File.open(path, external_encoding: "euc-jp", internal_encoding: Encoding::UTF_8) { |f| ee.(f) } },
              # `encoding:` gives way to either of the other two.
              t { File.open(path, encoding: "nosuch", external_encoding: "utf-8") { |f| ee.(f) } },
              t { File.open(path, encoding: "sjis", external_encoding: "nosuch") { |f| ee.(f) } },
              t { File.open(path, encoding: "sjis", internal_encoding: "utf-8") { |f| ee.(f) } },
              t { File.open(path, encoding: Encoding::EUC_JP, internal_encoding: nil) { |f| ee.(f) } },
              t { File.open(path, encoding: "sjis", external_encoding: nil) { |f| ee.(f) } },
              # Nothing is created, and the options are read before the
              # path or the descriptor is tried.
              t { File.open(made, "w", external_encoding: "nosuch") { } },
              t { File.exist?(made) },
              t { File.open(made, "w", encoding: "nosuch") { |f| ee.(f) } },
              t { File.open("/nonexistent/x", external_encoding: "nosuch") { } },
              t { File.open("/nonexistent/x", "r:nosuch") { }.class },
              t { File.open(path, "r", 0644, external_encoding: "nosuch", perm: 1) { } },
              t { IO.new(-1, external_encoding: "nosuch") },
              # IO.new reads them the same way.
              t { IO.new(fd.(), internal_encoding: "nosuch") },
              t { ee.(IO.new(fd.(), encoding: "nosuch")) },
              t { ee.(IO.new(fd.(), "r:utf-8:nosuch")) },
              t { ee.(IO.new(fd.(), "r:BOM|nosuch")) },
              t { ee.(IO.new(fd.(), encoding: "nosuch", external_encoding: "utf-8")) },
              t { IO.new(fd.(), external_encoding: :nosuch) },
              t { ee.(IO.new(fd.(), internal_encoding: "-")) },
              t { IO.new(fd.(), "r:utf-8", encoding: "nosuch") },
            ]
            File.delete(path)
            File.delete(made) if File.exist?(made)
            Encoding.default_external = de
            res
            "##,
    );
}

/// #2209 for the callers that open a file themselves: the class-level
/// readers and writers, `IO.popen` (which must not run the command)
/// and `Dir`.
#[test]
fn class_reads_and_popen_unknown_encoding_names() {
    run_test_once(
        r##"
            $w = []
            def Warning.warn(m, category: nil) = $w << m.sub(/\A.+?:\d+: warning: /, "LOC ").chomp
            def t
              $w.clear
              v = yield
              [v, $w.dup]
            rescue Exception => e
              [e.class, e.message, $w.dup]
            end
            de = Encoding.default_external
            Encoding.default_external = Encoding::ISO_8859_1
            path = "/tmp/mr_unknown_enc2_#{Process.pid}.txt"
            File.binwrite(path, "abc\n")
            mark = path + ".mark"
            dir = File.dirname(File.expand_path(path))
            res = [
              t { File.read(path, encoding: "nosuch").encoding.to_s },
              t { File.read(path, external_encoding: "nosuch") },
              t { File.read(path, internal_encoding: "nosuch") },
              t { File.read(path, mode: "r:utf-8:nosuch").encoding.to_s },
              t { File.read(path, encoding: "euc-jp:nosuch").encoding.to_s },
              t { File.read(path, mode: "rb", encoding: "nosuch").encoding.to_s },
              t { File.read(path, external_encoding: "BOM|UTF-8") },
              t { File.read(path, open_args: ["r:nosuch"]).encoding.to_s },
              t { File.read(path, open_args: ["r", { external_encoding: "nosuch" }]) },
              t { File.readlines(path, encoding: "nosuch").map { _1.encoding.to_s } },
              t { File.readlines(path, external_encoding: "nosuch") },
              t { File.foreach(path, encoding: "nosuch").map { _1.encoding.to_s } },
              t { File.foreach(path, external_encoding: "nosuch") { } },
              t { File.write(path + ".w", "x", encoding: "nosuch") },
              t { File.write(path + ".w", "x", external_encoding: "nosuch") },
              t { open(path, external_encoding: "nosuch") { } },
              t { open(path, "r:nosuch") { |f| f.external_encoding.to_s } },
              t { IO.popen("echo x > #{mark}", external_encoding: "nosuch") { |f| f.read } },
              t { File.exist?(mark) },
              t { IO.popen("echo x", encoding: "nosuch") { |f| [f.external_encoding.to_s, f.read] } },
              t { IO.popen("echo x", "r:nosuch") { |f| [f.external_encoding.to_s, f.read] } },
              t { IO.popen("echo x", "r:utf-8", encoding: "sjis") { |f| f.read } },
              t { Dir.new(dir, encoding: "nosuch") },
              t { Dir.new("/nonexistent", encoding: "nosuch") },
              t { Dir.open(dir, encoding: "nosuch") { } },
              t { Dir.entries(dir, encoding: "nosuch") },
              t { Dir.children(dir, encoding: "nosuch") },
              t { Dir.foreach(dir, encoding: "nosuch") { } },
              t { Dir.entries(dir, encoding: 1) },
              t { Dir.open(dir, encoding: "euc-jp") { |d| d.read.encoding.to_s } },
              t { Dir.entries(dir, encoding: Encoding::EUC_JP).first.encoding.to_s },
            ]
            [path, path + ".w", mark].each { |f| File.delete(f) if File.exist?(f) }
            Encoding.default_external = de
            res
            "##,
    );
}

#[test]
fn class_readers_consume_a_bom() {
    // #2217: `File.read` / `readlines` / `foreach` consume a
    // byte-order mark under a `BOM|` encoding, as an opened stream
    // does, and a stream that finds no mark drops the external half
    // of the pair (`io_set_encoding_by_bom`).
    run_test_once(
        r##"
            def t
              yield
            rescue Exception => e
              [e.class, e.message]
            end
            de = Encoding.default_external
            Encoding.default_external = Encoding::ISO_8859_1
            pre = "/tmp/mr_bomread_#{Process.pid}"
            b = pre + "_b"; n = pre + "_n"; e = pre + "_e"; s = pre + "_s"
            File.binwrite(b, "\xEF\xBB\xBFabc\ndef\n")
            File.binwrite(n, "abc\ndef\n")
            File.binwrite(e, "\xEF\xBB\xBF")
            File.binwrite(s, "\xEF\xBB")
            d = ->(a) { a.map { |x| [x.b, x.encoding.to_s] } }
            ee = ->(f) { [f.external_encoding.to_s, f.internal_encoding.to_s] }
            res = [
              # The mark is consumed and names the external encoding.
              t { d.(File.readlines(b, encoding: "BOM|utf-8")) },
              t { d.(File.foreach(b, encoding: "BOM|utf-8").to_a) },
              t { d.(File.readlines(b, mode: "r:BOM|utf-8")) },
              t { d.(File.foreach(b, mode: "r:BOM|utf-8").to_a) },
              t { d.([File.read(b, encoding: "BOM|utf-8")]) },
              t { d.([File.read(b, mode: "r:BOM|utf-8")]) },
              t { d.(IO.readlines(b, open_args: ["r:BOM|utf-8"])) },
              t { d.(IO.foreach(b, open_args: ["r:BOM|utf-8"]).to_a) },
              # Without `BOM|` the mark is data.
              t { d.(File.readlines(b, encoding: "utf-8")) },
              # A sized or offset read strips it too.
              t { d.([File.read(b, 4, encoding: "BOM|utf-8")]) },
              t { d.([File.read(b, 4, 1, encoding: "BOM|utf-8")]) },
              t { d.([File.read(b, nil, 1, encoding: "BOM|utf-8")]) },
              # The other line-read arguments still apply.
              t { d.(File.readlines(b, chomp: true, encoding: "BOM|utf-8")) },
              t { d.(File.readlines(b, nil, encoding: "BOM|utf-8")) },
              t { d.(File.readlines(b, 2, encoding: "BOM|utf-8")) },
              t { d.(File.readlines(b, "", encoding: "BOM|utf-8")) },
              t { r = []; File.foreach(b, encoding: "BOM|utf-8") { |l| r << [l.b, $.] }; r },
              # A mark of another encoding than the one named wins.
              t { d.(File.readlines(b, encoding: "BOM|utf-16le:utf-8")) },
              # No mark: the named external encoding is dropped and the
              # internal one is all that is left.
              t { d.(File.readlines(n, encoding: "BOM|utf-8")) },
              t { d.(File.readlines(n, encoding: "BOM|utf-8:euc-jp")) },
              t { d.([File.read(n, encoding: "BOM|utf-8:euc-jp")]) },
              t { d.(File.readlines(b, encoding: "BOM|utf-8:euc-jp")) },
              # A truncated or absent mark leaves the bytes alone.
              t { d.(File.readlines(e, encoding: "BOM|utf-8")) },
              t { d.(File.readlines(s, encoding: "BOM|utf-8")) },
              t { d.([File.read(e, encoding: "BOM|utf-8")]) },
              # The same on an opened stream, for comparison.
              t { File.open(n, "r:BOM|utf-8:euc-jp") { |f| [ee.(f), d.([f.read])] } },
              t { File.open(b, "r:BOM|utf-8:euc-jp") { |f| [ee.(f), d.([f.read])] } },
              t { File.open(n, "r:BOM|utf-8") { |f| [ee.(f), d.([f.read])] } },
              t { File.open(b, "r:BOM|utf-8") { |f| [ee.(f), d.([f.read])] } },
              t { File.open(n, "r:BOM|utf-8:utf-8") { |f| [ee.(f), d.([f.read])] } },
              t { File.open(b, "r:BOM|utf-8:utf-8") { |f| [ee.(f), d.([f.read])] } },
              t { File.open(n, "r+:BOM|utf-8:euc-jp") { |f| [ee.(f), d.([f.read])] } },
              t { IO.new(IO.sysopen(n), "r:BOM|utf-8:euc-jp").then { |f| [ee.(f), d.([f.read])] } },
            ]
            [b, n, e, s].each { |f| File.delete(f) if File.exist?(f) }
            Encoding.default_external = de
            res
            "##,
    );
}

#[test]
fn file_size_counts_pending_writes() {
    // #2664: `rb_file_size` flushes a writable file before `fstat`.
    run_test_once(
        r##"
        require "tempfile"
        path = "/tmp/monoruby_file_size_flush_#{Process.pid}"
        res = []
        File.open(path, "w") do |f|
          f.print("hello")
          res << f.size
          f.write("!" * 100_000)
          res << f.size
        end
        File.open(path, "a+") { |f| f.print("x"); res << f.size }
        File.open(path) { |f| res << f.size }
        File.delete(path)
        t = Tempfile.new("size")
        t.print("abc")
        res << t.size
        t.close!
        f = File.open("/dev/null")
        f.close
        res << (f.size rescue $!.class)
        res
        "##,
    );
}

// `NUM2MODET`: the argument goes through `NUM2UINT`.
#[test]
fn umask_argument_range() {
    run_test_once(
        r##"
            old = File.umask
            begin
              [022, 1.9, 2**32, -2**31 - 1, 2**64, 1e30, nil, "x"].map do |v|
                File.umask(v)
                File.umask
              rescue Exception => e
                [e.class, e.message]
              end
            ensure
              File.umask(old)
            end
            "##,
    );
}

#[test]
fn file_join_string_components() {
    run_tests(&[
        r#"[[], [""], ["", ""], ["usr//", "/bin"], ["usr/", "//bin"], ["a" * 64, "あ"]].map { |a| s = File.join(*a); [s, s.encoding.name] }"#,
        r#"s = +"foo"; p = File.join(s); p << "bar"; [s, p]"#,
        r#"File.join("a\0", "b".encode("UTF-16LE")) rescue $!.class.name"#,
    ]);
    run_test_error(r#"File.join("a", "b\0c")"#);
}
