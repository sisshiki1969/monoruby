use super::*;
use crate::tests::*;

#[test]
fn copy_stream_fd_paths_and_seek_errors() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_copy_stream_cov_#{Process.pid}"
            src = path + ".src"
            File.write(src, "0123456789abcdef")
            res = []
            # The source's read-ahead counts against the length.
            File.open(src) do |s|
              s.getc
              File.open(path, "w") { |d| res << IO.copy_stream(s, d, 5) }
              res << File.read(path) << s.pos
            end
            # Not a regular file: the read loop, `pread` at the offset of
            # a source handed in, `lseek` of one opened by path.
            File.open("/dev/zero") do |z|
              File.open(path, "w") { |d| res << IO.copy_stream(z, d, 4, 3) }
              res << File.binread(path).bytes << z.pos
            end
            File.open(path, "w") { |d| res << IO.copy_stream("/dev/zero", d, 3, 5) }
            res << File.binread(path).bytes
            res << File.open(src) do |f|
              f.sysseek(-1)
            rescue SystemCallError => e
              [e.class, e.message == "Invalid argument @ rb_io_sysseek - #{src}"]
            end
            res << IO.popen("true") do |io|
              io.seek(0)
            rescue SystemCallError => e
              e.class
            end
            File.delete(path, src)
            res
            "##,
    );
}

#[test]
fn io_sysseek_whence_symbols_and_advise() {
    // sysseek accepts :SET/:CUR/:END (and integers); an unknown symbol
    // is ArgumentError; an unknown advice is NotImplementedError.
    run_test_once(
        r##"(f="/tmp/mono_ss_#{Process.pid}"; File.write(f,"0123456789"); io=File.open(f); a=io.sysseek(3, :SET); b=io.sysseek(2, :CUR); c=io.sysseek(-1, :END); d=io.sysseek(4, IO::SEEK_SET); e2=io.sysseek(1); g=(begin; io.sysseek(0, :XX); rescue => e; e.class; end); h=(begin; io.advise(:bogus); rescue Exception => e; [e.class, e.message]; end); io.close; File.delete(f); [a,b,c,d,e2,g,h])"##,
    );
}

#[test]
fn io_close_halves_on_non_duplex() {
    // close_read/close_write: no-op on a closed stream; fully close a
    // non-duplex stream missing the other side; refuse when the other
    // side is live.
    run_test_once(
        r##"(f="/tmp/mono_ch_#{Process.pid}"; File.write(f,"x"); r=File.open(f); r.close_read; a=r.closed?; r.close_read; b=File.open(f){|x| begin; x.close_write; rescue => e; e.class; end}; w=File.open(f,"w"); w.close_write; c=w.closed?; w.close_write; d=File.open(f,"w"){|x| begin; x.close_read; rescue => e; e.class; end}; e2=File.open(f){|x| x.close_read; x.closed?}; File.delete(f); [a,b,c,d,e2])"##,
    );
}

#[test]
fn io_sync_putc_to_i() {
    // #sync round-trips (default: true only for stderr), #putc handles
    // String/Integer/#to_int and closed streams, #to_i aliases #fileno.
    run_test_once(
        r##"(f="/tmp/mono_sy_#{Process.pid}"; io=File.open(f,"w"); a=[io.sync, STDERR.sync]; io.sync="x"; b=io.sync; io.putc("AB"); io.putc(66); o=Object.new; def o.to_int; 67; end; io.putc(o); c=(io.to_i==io.fileno); d=(IO.instance_method(:to_i)==IO.instance_method(:fileno)); io.close; e2=(begin; io.putc("a"); rescue => e; e.class; end); g=File.read(f); h=[IO.include?(File::Constants), IO.include?(Enumerable), File::SYNC.is_a?(Integer), File::Constants::SHARE_DELETE, File::NOCTTY.is_a?(Integer), File::Constants::FNM_DOTMATCH]; File.delete(f); [a,b,c,d,e2,g,h])"##,
    );
}

#[test]
fn io_test() {
    run_test_no_result_check(
        r#"
            $stdout << "a"
            $stdout << 5
            $stdout.puts 100
            $stdout.print 100
            $stdout.printf("%b%10.5f", 100, 3.14)
            File.open("/dev/null", "w") << 5
            File.open("/dev/null", "w+") << 5
            $stdin.sync
            $stdin.sync = true
            [$stdin.isatty, $stdout.isatty, $stderr.isatty]
        "#,
    );
}

#[test]
fn read() {
    run_test_error(r#"$stdout.read"#);
    run_test_error(r#"$stderr.read"#);
    run_test_error(r#"File.open("")"#);
    run_test(
        r#"
            f = File.open("Cargo.toml", "r")
            f.read
        "#,
    );
    run_test(
        r#"
            f = File.open("Cargo.toml", "r")
            f.read(17)
        "#,
    );
    run_test(
        r#"
            f = File.open("/dev/null")
            f.read
        "#,
    );
    run_test(
        r#"
            f = File.open("/dev/null", "r")
            f.read(0)
        "#,
    );
    run_test(
        r#"
            f = File.open("/dev/null", "r+")
            f.read(nil)
        "#,
    );
    run_test(
        r#"
            f = File.open("Cargo.toml", "r")
            f.readline
        "#,
    );
}

#[test]
fn each_line() {
    run_test(
        r##"
        f = File.open("a.rb");
        res = []
        f.each_line do |line|
            res << line
        end
        res
        "##,
    );
}

#[test]
fn stringio_write() {
    run_tests(&[
        r#"
            require "stringio"
            sio = StringIO.new
            sio.write("hello", "", " world")
            sio.string
        "#,
        r#"
            require "stringio"
            sio = StringIO.new
            n = sio.write("ab", "cd", "ef")
            [sio.string, n]
        "#,
        r#"
            require "stringio"
            sio = StringIO.new
            n = sio.write("", "hello", "")
            [sio.string, n]
        "#,
    ]);
}

#[test]
fn io_sysopen() {
    run_test_no_result_check(
        r#"
            fd = IO.sysopen("Cargo.toml", "r")
            raise "should be integer" unless fd.is_a?(Integer)
            raise "should be positive" unless fd > 0
            "#,
    );
}

#[test]
fn external_encoding() {
    run_test_no_result_check(
        r#"
            # CRuby: STDOUT/STDERR have no external encoding until one
            # is set explicitly; STDIN defaults to default_external.
            raise "stdout should be nil" unless $stdout.external_encoding.nil?
            raise "stderr should be nil" unless $stderr.external_encoding.nil?
            raise "stdin should be Encoding" unless $stdin.external_encoding.is_a?(Encoding)
            "#,
    );
}

#[test]
fn io_encoding_state() {
    run_test(
        r#"
            File.write("/tmp/mr_enc.txt", "")
            r = []
            File.open("/tmp/mr_enc.txt", "r:utf-8:euc-jp") do |f|
              r << f.external_encoding.equal?(Encoding::UTF_8)
              r << f.internal_encoding.equal?(Encoding::EUC_JP)
            end
            File.open("/tmp/mr_enc.txt", "rb") do |f|
              r << f.external_encoding.equal?(Encoding::BINARY)
              r << f.internal_encoding.nil?
              r << f.binmode?
            end
            File.open("/tmp/mr_enc.txt", "w") do |f|
              r << f.external_encoding.nil?
              r << f.internal_encoding.nil?
              f.set_encoding(Encoding::US_ASCII, Encoding::IBM437)
              r << f.external_encoding.equal?(Encoding::US_ASCII)
              r << f.internal_encoding.equal?(Encoding::IBM437)
              f.binmode
              r << f.external_encoding.equal?(Encoding::BINARY)
              r << f.internal_encoding.nil?
              r << f.binmode?
            end
            File.unlink("/tmp/mr_enc.txt")
            r
            "#,
    );
}

#[test]
fn io_encoding_resolution() {
    // default_internal unset, read mode: external tracks
    // default_external live; internal nil.
    run_test_once(
        r#"
            File.write("/tmp/mr_enc2.txt", "")
            Encoding.default_internal = nil
            Encoding.default_external = Encoding::IBM866
            r = []
            File.open("/tmp/mr_enc2.txt", "r") do |f|
              r << f.external_encoding.equal?(Encoding::IBM866)
              r << f.internal_encoding.nil?
              Encoding.default_external = Encoding::IBM437
              r << f.external_encoding.equal?(Encoding::IBM437)
            end
            Encoding.default_external = Encoding::UTF_8
            File.unlink("/tmp/mr_enc2.txt")
            r
            "#,
    );
    // default_internal set: external is snapshot of default_external
    // at creation (frozen); internal = default_internal.
    run_test_once(
        r#"
            File.write("/tmp/mr_enc3.txt", "")
            Encoding.default_external = Encoding::IBM437
            Encoding.default_internal = Encoding::IBM866
            r = []
            File.open("/tmp/mr_enc3.txt", "r") do |f|
              Encoding.default_external = Encoding::UTF_8
              r << f.external_encoding.equal?(Encoding::IBM437)
              r << f.internal_encoding.equal?(Encoding::IBM866)
              f.set_encoding(nil, nil)
              r << f.external_encoding.equal?(Encoding::UTF_8)
              r << f.internal_encoding.nil?
            end
            Encoding.default_external = Encoding::UTF_8
            Encoding.default_internal = nil
            File.unlink("/tmp/mr_enc3.txt")
            r
            "#,
    );
    // di == de => internal nil.
    run_test_once(
        r#"
            File.write("/tmp/mr_enc4.txt", "")
            Encoding.default_external = Encoding::IBM866
            Encoding.default_internal = Encoding::IBM866
            r = []
            File.open("/tmp/mr_enc4.txt", "r") do |f|
              r << f.external_encoding.equal?(Encoding::IBM866)
              r << f.internal_encoding.nil?
            end
            Encoding.default_external = Encoding::UTF_8
            Encoding.default_internal = nil
            File.unlink("/tmp/mr_enc4.txt")
            r
            "#,
    );
    // IO.new with :external_encoding / :internal_encoding options;
    // set_encoding with a string name (enc_same name fallback).
    run_test_once(
        r#"
            File.write("/tmp/mr_enc5.txt", "")
            r = []
            f = File.open("/tmp/mr_enc5.txt", "r")
            io = IO.new(f.fileno, "r",
                        external_encoding: "EUC-JP",
                        internal_encoding: Encoding::UTF_8,
                        autoclose: false)
            r << io.external_encoding.equal?(Encoding::EUC_JP)
            r << io.internal_encoding.equal?(Encoding::UTF_8)
            io.set_encoding("shift_jis")
            r << io.external_encoding.equal?(Encoding::SHIFT_JIS)
            r << io.internal_encoding.nil?
            f.close
            File.unlink("/tmp/mr_enc5.txt")
            r
            "#,
    );
    // Pipe / stdio not created through the open path: external
    // reports default_external, internal nil.
    run_test(
        r#"
            r, w = IO.pipe
            v = [r.external_encoding.equal?(Encoding.default_external),
                 r.internal_encoding.nil?, $stdin.internal_encoding.nil?]
            r.close; w.close
            v
            "#,
    );
}

#[test]
fn io_read_encoding_tagging() {
    // NB: only explicit encodings are asserted — the default
    // external encoding differs between the sandbox CRuby (LANG
    // unset => US-ASCII) and CI, so asserting it would be flaky.
    run_test(
        r#"
            File.write("/tmp/mr_rd.txt", "hello world\nsecond\n")
            r = []
            File.open("/tmp/mr_rd.txt", "r") do |f|
              r << f.read   # content only (encoding is env-dependent)
            end
            File.open("/tmp/mr_rd.txt", "r") do |f|
              r << f.read(5).encoding.name
              r << f.read(0).encoding.name
            end
            File.open("/tmp/mr_rd.txt", "r:iso-8859-1") do |f|
              r << f.read.encoding.name
            end
            File.open("/tmp/mr_rd.txt", "r:iso-8859-1") do |f|
              r << f.gets.encoding.name
            end
            File.open("/tmp/mr_rd.txt", "r:iso-8859-1") do |f|
              r << f.readlines.map { |l| l.encoding.name }
            end
            File.unlink("/tmp/mr_rd.txt")
            r
            "#,
    );
    run_test(
        r#"
            File.write("/tmp/mr_rd2.txt", "abc")
            r = []
            File.open("/tmp/mr_rd2.txt", "r:utf-8:utf-16le") do |f|
              s = f.read
              r << s.encoding.name
              r << s.bytes
            end
            File.unlink("/tmp/mr_rd2.txt")
            r
            "#,
    );
}

#[test]
fn io_getc_readchar_encoding() {
    // EUC-JP external, no internal: one EUC-JP char, tagged EUC-JP.
    run_test(
        r#"
            File.binwrite("/tmp/mr_gc.txt", [164, 162, 164, 164].pack("C*"))
            r = []
            File.open("/tmp/mr_gc.txt", "r:euc-jp") do |f|
              c = f.getc
              r << c.bytes
              r << c.encoding.name
              r << f.readchar.bytes
            end
            File.unlink("/tmp/mr_gc.txt")
            r
            "#,
    );
    // external EUC-JP -> internal UTF-8: transcoded char, UTF-8 tag.
    // (Assert bytes/name only — printing the raw char hits a
    // sandbox-CRuby locale inspect artifact.)
    run_test(
        r#"
            File.binwrite("/tmp/mr_gc2.txt", [164, 162].pack("C*"))
            r = []
            File.open("/tmp/mr_gc2.txt", "r:euc-jp:utf-8") do |f|
              c = f.readchar
              r << c.encoding.name
              r << c.bytes
            end
            File.unlink("/tmp/mr_gc2.txt")
            r
            "#,
    );
    // Plain UTF-8 multibyte still works (regression guard).
    run_test(
        r#"
            File.write("/tmp/mr_gc3.txt", "A" + [0xC3, 0xA8].pack("C*").force_encoding("UTF-8"))
            r = File.open("/tmp/mr_gc3.txt", "r:utf-8") do |f|
              [f.getc.bytes, f.getc.bytes, f.getc]
            end
            File.unlink("/tmp/mr_gc3.txt")
            r
            "#,
    );
    // Shift_JIS (2-byte lead), UTF-16LE (2-byte units), UTF-32LE
    // (4-byte units) and a single-byte encoding (ISO-8859-1)
    // exercise the remaining per-encoding width arms.
    run_test(
        r#"
            File.binwrite("/tmp/mr_gc4.txt", [0x82, 0xA0, 0x41].pack("C*"))
            r = []
            File.open("/tmp/mr_gc4.txt", "r:shift_jis") do |f|
              c = f.getc
              r << [c.bytes, c.encoding.name]
              r << f.getc.bytes
            end
            File.binwrite("/tmp/mr_gc4.txt", [0x41, 0x00, 0x42, 0x00].pack("C*"))
            File.open("/tmp/mr_gc4.txt", "rb:utf-16le") do |f|
              r << f.getc.bytes
            end
            File.binwrite("/tmp/mr_gc4.txt", [0x41, 0, 0, 0].pack("C*"))
            File.open("/tmp/mr_gc4.txt", "rb:utf-32le") do |f|
              r << f.getc.bytes
            end
            File.binwrite("/tmp/mr_gc4.txt", [0xE9, 0x41].pack("C*"))
            File.open("/tmp/mr_gc4.txt", "r:iso-8859-1") do |f|
              c = f.getc
              r << [c.bytes, c.encoding.name]
            end
            File.unlink("/tmp/mr_gc4.txt")
            r
            "#,
    );
}

#[test]
fn gets_separator_limit_chomp() {
    // Full IO#gets / #readline argument semantics: separator
    // (default/$-slash/custom/paragraph/nil), byte limit (with UTF-8
    // character completion), chomp:, argument coercion, and the
    // lineno / `$.` / `$_` bookkeeping.
    run_test_once(
        r##"
            require "tempfile"
            t = Tempfile.new("mrb_gets")
            path = t.path
            File.write(path, "one x\ntwo x\n\n\n\nthree\nfour\n")
            r = []
            f = File.open(path); r << f.gets << f.gets << f.lineno << $.; f.close
            f = File.open(path); r << f.gets(nil); f.close
            f = File.open(path); r << f.gets("") << f.gets("") << f.gets(""); f.close
            f = File.open(path); r << f.gets("x") << f.gets("x", 2); f.close
            f = File.open(path); r << f.gets(4) << f.gets(0) << f.gets; f.close
            f = File.open(path); r << f.gets(chomp: true) << f.gets("", chomp: true); f.close
            f = File.open(path); r << f.gets("x", chomp: true) << f.gets(nil, chomp: true); f.close
            f = File.open(path); f.gets(""); r << f.gets; f.close # positioned at next paragraph
            f = File.open(path); r << f.readline(chomp: true); f.close
            f = File.open(path); f.readline; r << $_; f.close
            f = File.open(path); 9.times { f.readline } rescue r << :eof; f.close
            sep = Object.new; def sep.to_str = "x"
            lim = Object.new; def lim.to_int = 3
            f = File.open(path); r << f.gets(sep, lim) << f.gets(lim); f.close
            f = File.open(path); begin; f.gets(2**64); rescue RangeError; r << :range; end; f.close
            f = File.open(path); begin; f.gets({chomp: true}); rescue TypeError; r << :tyerr; end; f.close
            f = File.open(path); r << f.gets(foo: 1); f.close # unknown kwargs tolerated
            $/ = "o"
            f = File.open(path); r << f.gets; f.close
            $/ = nil
            f = File.open(path); r << f.gets&.bytesize; f.close
            $/ = "\n"
            # UTF-8 character completion when the limit cuts mid-character
            File.binwrite(path, "朝日")
            f = File.open(path); r << [f.gets(1)&.bytes, f.gets(1)&.bytes]; f.close
            t.close!
            r
            "##,
    );
}

#[test]
fn lines_family_separator_limit_chomp() {
    // IO#each_line / IO#readlines / IO.foreach / IO.readlines share
    // the gets argument semantics; foreach also maintains `$.`/`$_`
    // and returns an Enumerator without a block.
    run_test_once(
        r##"
            require "tempfile"
            t = Tempfile.new("mrb_lines")
            path = t.path
            File.write(path, "one x\ntwo x\n\n\n\nthree\nfour\n")
            r = []
            f = File.open(path); r << f.each_line.to_a; f.close
            f = File.open(path); a = []; f.each_line("") { |l| a << l }; r << a; f.close
            f = File.open(path); a = []; f.each_line(4) { |l| a << l }; r << a; f.close
            f = File.open(path); a = []; f.each_line("x", chomp: true) { |l| a << l }; r << a; f.close
            f = File.open(path); begin; f.each_line(0) {}; rescue ArgumentError => e; r << e.message; end; f.close
            f = File.open(path); r << f.readlines(chomp: true) << f.readlines; f.close
            f = File.open(path); r << f.readlines("", 8).first(2); f.close
            f = File.open(path); r << f.readlines(foo: 70).size; f.close
            r << IO.readlines(path, chomp: true).first(3)
            r << IO.readlines(path, "x", 3)
            r << IO.readlines(path, nil).size
            begin; IO.readlines(path, {chomp: true}); rescue TypeError; r << :t1; end
            begin; IO.readlines(path, "", {chomp: true}); rescue TypeError; r << :t2; end
            a = []; IO.foreach(path) { |l| a << [l, $.] }; r << a << $_.inspect
            r << IO.foreach(path).to_a
            r << IO.foreach(path, "", chomp: true).to_a
            r << IO.foreach(path).size.inspect
            mock = Object.new
            mock.define_singleton_method(:to_path) { path }
            r << IO.foreach(mock).to_a.size << IO.readlines(mock).size
            begin; IO.readlines(path, mode: "w"); rescue IOError; r << :notread; end
            r << File.read(path) # mode "w" rejection truncates first, like CRuby
            t.close!
            r
            "##,
    );
}

#[test]
fn read_with_output_buffer() {
    // IO#read(length, outbuf): the buffer is replaced with the read
    // bytes and returned; frozen buffers raise up front; a sized read
    // keeps the buffer's encoding, an unsized read retags it.
    run_test_once(
        r##"
            require "tempfile"
            t = Tempfile.new("mrb_readbuf")
            path = t.path
            File.write(path, "1234567890")
            r = []
            f = File.open(path); b = +"seed"; ret = f.read(6, b); r << [ret.equal?(b), b]; f.close
            f = File.open(path); b = +"a much longer buffer"; f.read(3, b); r << b; f.close
            f = File.open(path); b = +"z"; ret = f.read(nil, b); r << [ret.equal?(b), b, b.encoding.name]; f.close
            f = File.open(path); f.read; b = +"left"; r << [f.read(nil, b), b]; f.close
            f = File.open(path); f.read; b = +"left"; r << [f.read(5, b), b]; f.close
            f = File.open(path); begin; f.read(5, "s".freeze); rescue FrozenError; r << :frozen; end; f.close
            f = File.open(path)
            m = Object.new; inner = +"m"; m.define_singleton_method(:to_str) { inner }
            ret = f.read(4, m); r << [ret.equal?(inner), inner]; f.close
            f = File.open(path); b = (+"x").force_encoding("ISO-8859-1"); f.read(3, b); r << b.encoding.name; f.close
            t.close!
            r
            "##,
    );
}

#[test]
fn universal_newline_on_read() {
    // #1875: "rt" / `textmode:` / `universal_newline:` / `newline:
    // :universal` turn "\r\n" and "\r" into "\n" on read, for the
    // instance readers and the class-level ones alike.
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_universal_newline_#{Process.pid}"
            File.binwrite(path, "a\r\nb\rc\n\r\r\nd\r")
            res = []
            res << File.open(path, "r", universal_newline: true) { |io| io.read }
            res << File.open(path, "r:UTF-8:EUC-JP", universal_newline: true) { |io| io.read }
            res << File.open(path, "rt") { |io| [io.gets, io.gets, io.gets, io.pos, io.gets] }
            res << File.open(path, "rt") { |io| io.readlines(chomp: true) }
            res << File.open(path, "rt") { |io| io.each_char.to_a }
            res << File.open(path, "rt") { |io| r = []; while (c = io.getc); r << c; end; r }
            res << File.open(path, "rt") { |io| [io.read(4), io.read] }
            res << File.open(path, "rt") { |io| [io.gets(""), io.gets("")] }
            res << File.open(path, "rt") { |io| [io.gets(2), io.gets(2), io.gets(2), io.gets("b")] }
            res << File.open(path, "rt") { |io| io.gets(nil, 4) }
            res << File.open(path, "r", newline: :universal) { |io| io.read }
            res << File.open(path, "r", newline: :lf) { |io| io.read }
            res << File.open(path, "r", textmode: true) { |io| io.read }
            res << File.open(path, "rt") { |io| io.binmode; io.read }
            res << File.open(path, "r", universal_newline: false) { |io| io.read }
            res << File.open(path, "rt", crlf_newline: false) { |io| io.read }
            res << IO.read(path, mode: "rt")
            res << File.read(path, universal_newline: true)
            res << IO.read(path, open_args: ["rt"])
            res << IO.read(path, open_args: ["r", {newline: :universal}])
            res << IO.read(path, 4, mode: "rt")
            res << IO.readlines(path, mode: "rt")
            res << IO.readlines(path, chomp: true, textmode: true)
            res << IO.foreach(path, mode: "rt").to_a
            res << IO.foreach(path, nil, mode: "rt").to_a
            res << File.open(path) { |io| IO.new(io.fileno, "rt", autoclose: false).read }
            res << File.open(path) { |io| IO.new(io.fileno, universal_newline: true, autoclose: false).read }
            [
              -> { File.open(path, "rb", universal_newline: true) {} },
              -> { File.open(path, "r", binmode: true, cr_newline: true) {} },
              -> { File.open(path, "rb", lf_newline: true) {} },
              -> { IO.read(path, mode: "rb", universal_newline: true) },
              -> { IO.readlines(path, binmode: true, newline: :cr) },
              -> { File.open(path) { |io| IO.new(io.fileno, "rb", crlf_newline: true, autoclose: false) } },
            ].each do |f|
              f.call
              res << :ok
            rescue ArgumentError => e
              res << e.message
            end
            res << File.open(path, "rb", universal_newline: false) { |io| io.read }
            res << File.binread(path)
            # A CR at the end of what is available waits for the next byte.
            r, w = IO.pipe
            rt = IO.new(r.fileno, "rt", autoclose: false)
            th = Thread.new { w.write "a\r"; sleep 0.05; w.write "\nb\r"; sleep 0.05; w.write "c\r"; w.close }
            res << [rt.gets, rt.gets, rt.gets, rt.gets]
            th.join
            r.close
            File.delete(path)
            res
            "##,
    );
}

#[test]
fn ungetc_under_internal_encoding() {
    // #1896: with an internal encoding `ungetc` pushes into the
    // converted buffer, so the next read returns the characters as
    // given instead of converting them a second time.
    run_test_once(
        r##"
            def t; yield; rescue => e; "#{e.class}: #{e.message}"; end
            res = []
            path = "/tmp/monoruby_test_ungetc_enc2_#{Process.pid}"
            File.binwrite(path, "a\xE9b\nc\xE9\nd\n")
            o = ->(m = "r:ISO-8859-1:UTF-8", **kw, &b) { File.open(path, m, **kw) { |io| t { b.(io) } } }
            res << o.() { |io| io.ungetc("é"); [io.getc, io.read] }
            res << o.() { |io| io.ungetc("é"); io.gets }
            res << o.() { |io| io.ungetc("é\nx"); [io.gets, io.gets, io.gets] }
            res << o.() { |io| io.ungetc("é\nx"); io.gets(chomp: true) }
            res << o.() { |io| io.ungetc("éx"); io.gets(chomp: true) }
            res << o.() { |io| io.ungetc("é"); io.gets(nil) }
            res << o.() { |io| io.ungetc("é"); io.gets(2) }
            res << o.() { |io| io.ungetc("é"); io.gets(1) }
            res << o.() { |io| io.ungetc("é"); io.gets(4) }
            res << o.() { |io| io.ungetc("éx"); io.gets("x") }
            res << o.() { |io| io.ungetc("é"); io.gets("b") }
            res << o.() { |io| io.ungetc("é\n\nz"); [io.gets(""), io.gets("")] }
            res << o.() { |io| io.ungetc("é"); io.readlines }
            res << o.() { |io| io.ungetc("é"); io.each_char.to_a }
            res << o.() { |io| io.ungetc("é"); io.read.encoding.name }
            res << o.() { |io| io.ungetc("é"); [io.getc.encoding.name] }
            res << o.() { |io| io.ungetc(233); [io.getc, io.read] }
            res << o.() { |io| io.ungetc(0x3042); io.getc }
            res << o.() { |io| io.ungetc("é"); io.getbyte }
            res << o.() { |io| io.ungetc("é"); io.read(1) }
            res << o.() { |io| io.ungetc("é"); io.eof? }
            res << o.() { |io| io.ungetc("é"); io.ungetbyte(65) }
            res << o.() { |io| io.ungetbyte(0xE9); io.read }
            res << o.() { |io| io.ungetc("é"); io.rewind; io.getc }
            res << o.() { |io| io.ungetc("é"); s = +"buf"; io.read(nil, s); s }
            res << o.() { |io| io.ungetc("é"); io.set_encoding("ISO-8859-1:UTF-8"); io.getc }
            res << o.() { |io| io.getc; io.ungetc("é"); io.read }
            res << o.("r:UTF-8:UTF-8") { |io| io.ungetc("é"); io.getbyte }
            res << o.("r:UTF-8:UTF-16LE") { |io| io.ungetc("é".encode("UTF-16LE")); [io.getc, io.getc].map(&:bytes) }
            res << o.("r:ISO-8859-1:UTF-8", universal_newline: true) { |io| io.ungetc("é\r"); [io.getc, io.getc, io.read] }
            res << o.("rt:ISO-8859-1:UTF-8") { |io| io.ungetc("é\r"); io.gets }
            res << o.("r:ISO-8859-1:UTF-8", invalid: :replace) { |io| io.ungetc("\xff"); io.getc.bytes }
            File.delete(path)
            res
            "##,
    );
}

#[test]
fn popen_text_binary_and_newline_options() {
    // #1895: IO.popen honours "t" / "b" / `mode:` / `binmode:` /
    // `textmode:` and the newline decorator options.
    run_test_once(
        r##"
            def t; yield; rescue => e; "#{e.class}: #{e.message}"; end
            res = []
            c = ["printf", "a\\r\\nb\\rc"]
            res << t { IO.popen(c, "rt", &:read) }
            res << t { IO.popen(c, "r", universal_newline: true, &:read) }
            res << t { IO.popen(c, textmode: true, &:gets) }
            res << t { IO.popen(c, "r", newline: :universal, &:read) }
            res << t { IO.popen(c, "rt", universal_newline: false, &:read) }
            res << t { IO.popen(c, "rb", &:binmode?) }
            res << t { IO.popen(c, "r", binmode: true) { |io| [io.binmode?, io.external_encoding.name, io.read] } }
            res << t { IO.popen(c, "rb", universal_newline: true, &:read) }
            res << t { IO.popen(c, "rt:UTF-8", &:read) }
            res << t { IO.popen(c, "rt") { |io| io.ungetc("\r"); io.read } }
            res << t { IO.popen(c, mode: "rt", &:read) }
            res << t { IO.popen("printf 'x\\r\\ny'", "rt", &:readlines) }
            res << t { IO.popen(c, "r+t") { |io| io.read } }
            res << t { IO.popen(["cat"], "r+t") { |io| io.write("a\r\nb"); io.close_write; io.read } }
            res << t { IO.popen(["cat"], "w+", universal_newline: true) { |io| io.write("a\r\nb"); io.close_write; io.read } }
            res << t { IO.popen(c, "r", mode: "r", &:read) }
            res << t { IO.popen(c, mode: "rb", &:binmode?) }
            res << t { IO.popen(c, "rb", encoding: "UTF-8") { |io| [io.binmode?, io.external_encoding.name] } }
            res << t { IO.popen(c, "rb:UTF-8") { |io| [io.binmode?, io.external_encoding.name] } }
            res << t { IO.popen(c, binmode: true, textmode: true, &:read) }
            res << t { IO.popen(c, "rt", binmode: true, &:read) }
            res << t { IO.popen(c, "rb", newline: :universal, &:read) }
            res << t { IO.popen(c, "r", newline: :lf, &:read) }
            res << t { IO.popen(c, "rt", newline: :crlf, &:read) }
            res << t { IO.popen(["cat"], "w", crlf_newline: true) { |io| io.write("x\n") } }
            res << t { IO.popen(c, "rt:ISO-8859-1:UTF-8", &:read) }
            res << t { IO.popen(c, "rt") { |io| io.binmode; io.read } }
            res << t { IO.popen(c, "r", universal_newline: true) { |io| [io.getc, io.getc, io.getc, io.gets] } }
            res << t { IO.popen(c, "r", textmode: true, universal_newline: false, &:read) }
            res
            "##,
    );
}

#[test]
fn set_encoding_newline_options() {
    // #1895: `set_encoding` options replace the newline decorator when
    // the options are read at all (two encodings or an "ext:int" String).
    run_test_once(
        r##"
            def t; yield; rescue => e; "#{e.class}: #{e.message}"; end
            res = []
            path = "/tmp/monoruby_test_setenc_newline_#{Process.pid}"
            File.binwrite(path, "a\r\nb\rc\n")
            o = ->(m = "r", **kw, &b) { File.open(path, m, **kw) { |io| t { b.(io) } } }
            res << o.() { |io| io.set_encoding("UTF-8", universal_newline: true); io.read }
            res << o.() { |io| io.set_encoding("UTF-8", newline: :universal); io.read }
            res << o.() { |io| io.set_encoding("UTF-8:UTF-8", universal_newline: true); io.read }
            res << o.() { |io| io.set_encoding("UTF-8", "UTF-8", universal_newline: true); io.read }
            res << o.() { |io| io.set_encoding(Encoding::UTF_8, universal_newline: true); io.read }
            res << o.() { |io| io.set_encoding(nil, universal_newline: true); io.read }
            res << o.("rt") { |io| io.set_encoding("UTF-8", universal_newline: false); io.read }
            res << o.("rt") { |io| io.set_encoding("UTF-8", newline: :lf); io.read }
            res << o.("rt") { |io| io.set_encoding("UTF-8"); io.read }
            res << o.("rt") { |io| io.set_encoding("UTF-8", invalid: :replace); io.read }
            res << o.("rt") { |io| io.set_encoding(Encoding::UTF_8, universal_newline: false); io.read }
            res << o.("rt") { |io| io.set_encoding("UTF-8", crlf_newline: true); io.read }
            res << o.("rb") { |io| io.set_encoding("UTF-8", universal_newline: true); io.read }
            res << o.() { |io| io.set_encoding("ISO-8859-1:UTF-8", universal_newline: true); io.read }
            res << o.() { |io| io.set_encoding("UTF-8", universal_newline: true); [io.gets, io.gets, io.gets] }
            res << o.() { |io| io.set_encoding("UTF-8", universal_newline: true); io.set_encoding("UTF-8"); io.read }
            res << o.("r+") { |io| io.set_encoding("UTF-8", crlf_newline: true); io.seek(0, :END); io.write("x\n"); io.rewind; io.read }
            res << o.("r+t") { |io| io.set_encoding("UTF-8", crlf_newline: true); io.read }
            File.delete(path)
            res
            "##,
    );
}

#[test]
fn open_boolean_newline_options() {
    // The boolean spellings of the write decorators on File.open.
    run_test_once(
        r##"
            res = []
            path = "/tmp/monoruby_test_open_newline_bool_#{Process.pid}"
            File.open(path, "w", crlf_newline: true) { |f| f.write("a\nb\n") }
            res << File.binread(path)
            File.open(path, "w", cr_newline: true) { |f| f.write("a\nb\n") }
            res << File.binread(path)
            File.binwrite(path, "a\r\nb\rc")
            File.open(path, "r", universal_newline: true) { |f| p f.read }
            File.open(path, "rt", newline: :lf) { |f| p f.read }
            File.open(path, "rt", crlf_newline: true) { |f| p f.read }
            File.delete(path)
            res
            "##,
    );
}

#[test]
fn ungetc_on_universal_newline_stream() {
    // #1883: on a universal-newline stream `ungetc` pushes into the
    // converted buffer (CRuby's `cbuf`): what was pushed back comes
    // out as given, and byte-oriented reads refuse the stream while
    // any of it is pending.
    run_test_once(
        r##"
            def t; yield; rescue => e; "#{e.class}: #{e.message}"; end
            path = "/tmp/monoruby_test_ungetc_universal_#{Process.pid}"
            File.binwrite(path, "a\r\nb\rc\n\r\n\r\nd\n")
            o = ->(m = "rt", **kw, &b) { File.open(path, m, **kw) { |io| t { b.(io) } } }
            res = []
            res << o.() { |io| io.ungetc("\r"); io.read }
            res << o.() { |io| io.ungetc("\r"); [io.getc, io.getc] }
            res << o.() { |io| io.ungetc(13); io.readchar }
            res << o.() { |io| io.ungetc("\r"); io.gets }
            res << o.() { |io| io.ungetc("x\r\ny"); [io.gets, io.gets, io.gets] }
            res << o.() { |io| io.ungetc("x\r"); [io.gets(nil), io.gets(nil)] }
            res << o.() { |io| io.ungetc("x\r"); io.gets(2) }
            res << o.() { |io| io.ungetc("x\r"); io.gets("\ra") }
            res << o.() { |io| io.ungetc("x\r"); io.gets(chomp: true) }
            res << o.() { |io| io.ungetc("x\r"); io.readlines }
            res << o.() { |io| io.ungetc("x\r"); io.each_char.to_a }
            res << o.() { |io| io.ungetc("x\n\n\r"); [io.gets(""), io.gets("")] }
            res << o.("rt:UTF-8") { |io| io.ungetc("é\r"); [io.getc, io.getc, io.getc] }
            res << o.("rt:UTF-8") { |io| io.ungetc("\xff\r"); [io.getc, io.getc].map(&:bytes) }
            res << o.("rt:Shift_JIS") { |io| io.ungetc("\x82\xa0\r".b); [io.getc, io.getc].map(&:bytes) }
            res << o.() { |io| io.ungetc("\r"); io.ungetc("Q"); io.read }
            res << o.() { |io| io.ungetbyte("\r"); io.ungetc("Z"); io.read }
            res << o.() { |io| io.getc; io.ungetc("\r"); io.read }
            res << o.() { |io| io.gets; io.ungetc("\r"); io.ungetc("\r"); io.read }
            # Byte-oriented reads refuse pending characters.
            res << o.() { |io| io.ungetc("\r"); io.getbyte }
            res << o.() { |io| io.ungetc("\r"); io.readbyte }
            res << o.() { |io| io.ungetc("\r"); io.each_byte.to_a }
            res << o.() { |io| io.ungetc("\r"); io.read(2) }
            res << o.() { |io| io.ungetc("\r"); io.read(0) }
            res << o.() { |io| io.ungetc("\r"); io.readpartial(5) }
            res << o.() { |io| io.ungetc("\r"); io.read_nonblock(5) }
            res << o.() { |io| io.ungetc("\r"); io.sysread(5) }
            res << o.() { |io| io.ungetc("\r"); io.pread(2, 0) }
            res << o.() { |io| io.ungetc("\r"); io.ungetbyte("\r") }
            res << o.() { |io| io.ungetc("\r"); io.sysseek(0) }
            res << o.() { |io| io.ungetc("\r"); IO.copy_stream(io, "/dev/null") }
            # Positioning: seek / pos= / pos keep them unless bytes were
            # read ahead, rewind / binmode / set_encoding drop them; eof?
            # sees them.
            res << o.() { |io| io.ungetc("\r"); io.eof? }
            res << o.() { |io| io.read; io.ungetc("\r"); [io.eof?, io.read, io.eof?] }
            res << o.() { |io| io.ungetc("\r"); [io.pos, io.read] }
            res << o.() { |io| io.ungetc("\r"); io.seek(0); io.read }
            res << o.() { |io| io.ungetc("\r"); io.pos = 3; io.read }
            res << o.() { |io| io.getc; io.ungetc("\r"); io.seek(3); io.read }
            res << o.() { |io| io.getc; io.ungetc("\r"); io.pos = 3; io.read }
            res << o.() { |io| io.getc; io.ungetc("\r"); [io.pos, io.read] }
            res << o.() { |io| io.ungetbyte("q"); io.ungetc("\r"); io.seek(0, :CUR); io.read }
            res << o.("r:UTF-8:UTF-16LE") { |io| io.getc; io.ungetc("Z".encode("UTF-16LE")); io.seek(1); io.getc.bytes }
            res << o.("r:UTF-8:UTF-16LE") { |io| io.ungetc("Z".encode("UTF-16LE")); io.seek(1); io.getc.bytes }
            res << o.() { |io| io.ungetc("\r"); io.rewind; io.read }
            res << o.() { |io| io.ungetc("\r"); io.binmode; io.read }
            res << o.() { |io| io.ungetc("\r"); io.set_encoding("UTF-8"); io.read }
            res << o.() { |io| io.ungetc("\r"); io.dup.read }
            res << o.() { |io| io.ungetc("\r"); io.close; io.ungetc("a") }
            res << o.("r", textmode: true) { |io| io.ungetc("\r"); io.read }
            # Without the decorator `ungetc` is a byte pushback as before.
            res << o.("r") { |io| io.ungetc("\r"); [io.getbyte, io.read] }
            # A blocking line read keeps the pending characters across the
            # wait for more data.
            r, w = IO.pipe
            rt = IO.new(r.fileno, "rt", autoclose: false)
            rt.ungetc("x\r")
            th = Thread.new { sleep 0.05; w.write "a\r"; sleep 0.05; w.write "b\r\nc"; w.close }
            res << [rt.gets, rt.gets, rt.gets, rt.gets]
            th.join
            r.close
            File.delete(path)
            res
            "##,
    );
}

#[test]
fn io_foreach_test() {
    run_test(
        r#"
            path = "/tmp/monoruby_test_foreach_#{Process.pid}"
            File.write(path, "hello\nworld\nfoo\n")
            res = []
            IO.foreach(path) { |line| res << line }
            File.delete(path)
            res
            "#,
    );
}

#[test]
fn file_foreach_test() {
    run_test(
        r#"
            path = "/tmp/monoruby_test_file_foreach_#{Process.pid}"
            File.write(path, "aaa\nbbb\n")
            res = []
            File.foreach(path) { |line| res << line }
            File.delete(path)
            res
            "#,
    );
}

#[test]
fn copy_stream_semantics() {
    // IO.copy_stream: endpoint forms (IO / path / #to_path / object
    // protocol), length/offset handling (offset leaves the source
    // position untouched), open/close responsibilities, and the
    // zero-length no-dispatch rule.
    run_test_once(
        r##"
            require "tempfile"
            src = Tempfile.new("mrb_cs_src"); to = Tempfile.new("mrb_cs_dst")
            content = "Line one\nLine two\nLine three\nAnd so on...\n"
            File.write(src.path, content)
            r = []
            er = ->(&b) { begin; b.call; :no_raise; rescue => e; [e.class]; end }
            r << IO.copy_stream(src.path, to.path) << File.read(to.path)
            r << IO.copy_stream(src.path, to.path, 8) << File.read(to.path)
            r << IO.copy_stream(src.path, to.path, 8, 4) << File.read(to.path)
            m = Object.new; sp = src.path; m.define_singleton_method(:to_path) { sp }
            r << IO.copy_stream(m, to.path)
            bad = Object.new; bad.define_singleton_method(:to_path) { 42 }
            r << er.call { IO.copy_stream(bad, to.path) }
            f = File.open(src.path, "rb"); f.pos = 10
            r << IO.copy_stream(f, to.path, 8, 4) << f.pos
            r << IO.copy_stream(f, to.path) << f.pos << f.closed?; f.close
            f = File.open(to.path, "a")
            r << er.call { IO.copy_stream(f, src.path) }; f.close
            File.write(to.path, "0123456789")
            f = File.open(src.path, "rb"); g = File.open(to.path, "rb+"); g.pos = 3
            r << IO.copy_stream(f, g, 4) << g.pos
            g.seek(0, IO::SEEK_SET); r << g.read << g.closed?
            f.close; g.close
            rd, wr = IO.pipe
            wr.write "pipe data"; wr.close
            r << IO.copy_stream(rd, to.path) << File.read(to.path) << rd.closed?
            rd.close
            rd, wr = IO.pipe
            wr.write "x"; wr.close
            r << er.call { IO.copy_stream(rd, to.path, 1, 0) }; rd.close
            reader = Object.new
            fsrc = File.open(src.path, "rb")
            reader.define_singleton_method(:read) { |size, buf| fsrc.read(size, buf) }
            r << IO.copy_stream(reader, to.path) << File.read(to.path)
            fsrc.close
            writer = Object.new; sink = +""
            writer.define_singleton_method(:write) { |s| sink << s; s.bytesize }
            r << IO.copy_stream(src.path, writer) << sink
            zr = Object.new; zr.define_singleton_method(:read) { |*| raise "read called" }
            zw = Object.new; zw.define_singleton_method(:write) { |*| raise "write called" }
            r << IO.copy_stream(zr, zw, 0)
            File.write(src.path, "A" * 17_000)
            r << IO.copy_stream(src.path, to.path) << File.read(to.path).bytesize
            src.close!; to.close!
            r
            "##,
    );
}

#[test]
fn io_new_mode_and_option_semantics() {
    // IO.new / IO.for_fd / IO#initialize argument semantics
    // (CRuby's rb_io_extract_modeenc): mode conflicts, binmode /
    // textmode keyword interactions, encoding resolution and
    // conflicts, EINVAL for an incompatible fd mode, and coercions.
    run_test_once(
        r##"
            require "tempfile"
            t = Tempfile.new("mrb_ionew")
            path = t.path
            File.write(path, "x")
            r = []
            er = ->(&b) { begin; b.call; :no_raise; rescue => e; [e.class, e.message]; end }
            wfd = -> { IO.sysopen(path, "w") }
            drain = ->(fd) { IO.new(fd, "w").close }
            io = IO.new(wfd.call, "w"); r << io.class; io.close
            m = Object.new; fdv = wfd.call; m.define_singleton_method(:to_int) { fdv }
            io = IO.new(m, "w"); r << (io.fileno == fdv); io.close
            fd = wfd.call; r << er.call { IO.new(fd, "w", {flags: 1}) }; drain.(fd)
            fd = wfd.call; r << er.call { IO.new(fd, "w", nil) }; drain.(fd)
            fd = wfd.call; r << er.call { IO.new(fd, "w", mode: "w") }; drain.(fd)
            fd = wfd.call; r << er.call { IO.new(fd, "") }; drain.(fd)
            fd = wfd.call; r << er.call { IO.new(fd, "r") }; drain.(fd)   # EINVAL
            r << er.call { IO.new("4", "w") } << er.call { IO.new(STDOUT, "w") }
            r << er.call { IO.new(-1, "w") }.first
            io = IO.new(wfd.call, nil, mode: "w"); r << :mode_kw; io.close
            io = IO.new(wfd.call, File::WRONLY); r << :int_mode; io.close
            mi = Object.new; mi.define_singleton_method(:to_int) { File::Constants::WRONLY }
            io = IO.new(wfd.call, mode: mi); r << :toint_kw; io.close
            io = IO.new(wfd.call, 'w:utf-8:ISO-8859-1')
            r << [io.external_encoding.to_s, io.internal_encoding.to_s]; io.close
            io = IO.new(wfd.call, 'w', encoding: 'utf-8:ISO-8859-1')
            r << [io.external_encoding.to_s, io.internal_encoding.to_s]; io.close
            io = IO.new(wfd.call, 'w', external_encoding: 'utf-8', internal_encoding: 'utf-8')
            r << [io.external_encoding.to_s, io.internal_encoding.inspect]; io.close
            io = IO.new(wfd.call, 'w', external_encoding: 'utf-8', internal_encoding: '-')
            r << io.internal_encoding.inspect; io.close
            fd = wfd.call; r << er.call { IO.new(fd, 'w:ISO-8859-1', encoding: 'ISO-8859-1') }; drain.(fd)
            io = IO.new(wfd.call, 'wb'); r << [io.binmode?, io.external_encoding.to_s]; io.close
            io = IO.new(wfd.call, 'w', binmode: true); r << [io.binmode?, io.external_encoding.to_s]; io.close
            io = IO.new(wfd.call, 'wb:iso-8859-1'); r << io.external_encoding.to_s; io.close
            io = IO.new(wfd.call, 'w:iso-8859-1', binmode: true); r << io.external_encoding.to_s; io.close
            fd = wfd.call; r << er.call { IO.new(fd, "wb", binmode: true) }; drain.(fd)
            fd = wfd.call; r << er.call { IO.new(fd, "wb", textmode: false) }; drain.(fd)
            fd = wfd.call; r << er.call { IO.new(fd, "wt", binmode: true) }; drain.(fd)
            fd = wfd.call; r << er.call { IO.new(fd, "w", textmode: true, binmode: true) }; drain.(fd)
            io = IO.new(wfd.call, 'w', binmode: false); r << io.binmode?; io.close
            io = IO.new(wfd.call, "w", flags: File::CREAT); r << io.write("foo"); io.close
            io = IO.new(wfd.call, 'w', autoclose: false); r << io.autoclose?; io.autoclose = true; io.close
            io = IO.new(wfd.call, "w"); fd2 = wfd.call
            io.send(:initialize, fd2, "w"); r << (io.fileno == fd2); io.close
            io = IO.for_fd(wfd.call, "w"); r << io.class; io.close
            r << IO.open(wfd.call, "w") { :blockval }
            io2 = nil; IO.open(wfd.call, "w") { |i| io2 = i }; r << io2.closed?
            r << er.call { IO.open(wfd.call, "w") { raise ArgumentError, "boom" } }
            t.close!
            r
            "##,
    );
}

#[test]
fn io_pipe_encodings_subclass_block() {
    // IO.pipe: read-end encodings from Encoding/String/"ext:int"/
    // "BOM|" arguments (write end has none), block form closing both
    // ends, subclass allocation via #initialize (never `new`).
    run_test_once(
        r##"
            r = []
            IO.pipe { |a, b| r << [a.external_encoding&.to_s, a.internal_encoding&.to_s,
                                   b.external_encoding&.to_s, b.internal_encoding&.to_s] }
            IO.pipe(Encoding::ISO_8859_1) { |a, b| r << [a.external_encoding.to_s, a.internal_encoding.inspect] }
            IO.pipe("ISO-8859-1", "UTF-8") { |a, b| r << [a.external_encoding.to_s, a.internal_encoding.to_s] }
            IO.pipe("ISO-8859-1:UTF-8") { |a, b| r << [a.external_encoding.to_s, a.internal_encoding.to_s] }
            IO.pipe("BOM|UTF-8:ISO-8859-1") { |a, b| r << [a.external_encoding.to_s, a.internal_encoding.to_s] }
            IO.pipe("UTF-8", "UTF-8") { |a, b| r << a.internal_encoding.inspect }
            IO.pipe("ISO-8859-1", "UTF-8", invalid: :replace) { |a, b| r << a.external_encoding.to_s }
            mo = Object.new; mo.define_singleton_method(:to_str) { "ISO-8859-1:UTF-8" }
            IO.pipe(mo) { |a, b| r << a.external_encoding.to_s }
            opts = Object.new; opts.define_singleton_method(:to_hash) { { invalid: :replace } }
            IO.pipe("UTF-8", "ISO-8859-1", **opts) { |a, b| r << :tohash_ok }
            r << IO.pipe { :blockresult }
            a2 = b2 = nil; IO.pipe { |x, y| a2 = x; b2 = y }; r << [a2.closed?, b2.closed?]
            begin
              IO.pipe { |x, y| a2 = x; b2 = y; raise "boom" }
            rescue RuntimeError
              r << [a2.closed?, b2.closed?]
            end
            IO.pipe { |x, y| x.close; y.close; r << :inner_close_ok }
            class MrbPipeSub < IO; end
            a3, b3 = MrbPipeSub.pipe
            r << [a3.class, b3.class]; a3.close; b3.close
            $rec = []
            class MrbPipeSub2 < IO
              def self.new(...); $rec << :new; super; end
              def initialize(...); $rec << :init; super; end
            end
            a4, b4 = MrbPipeSub2.pipe
            r << $rec << [a4.class, b4.class]; a4.close; b4.close
            rd, wr = IO.pipe
            wr.puts "through"; wr.close
            r << rd.gets; rd.close
            r
            "##,
    );
}

#[test]
fn hash_splat_calls_to_hash() {
    // `f(**obj)` implicitly converts obj with #to_hash (and TypeErrors
    // when absent or when the result is not a Hash).
    run_test(
        r##"
            def f(**o) = o
            def g(a, **o) = [a, o]
            m = Object.new
            def m.to_hash; { a: 1 }; end
            r = [f(**m), g(1, **m), f(**{})]
            begin; f(**Object.new); rescue TypeError => e; r << e.message; end
            bad = Object.new
            def bad.to_hash; 42; end
            begin; f(**bad); rescue TypeError => e; r << e.message; end
            r
            "##,
    );
}

#[test]
fn io_new_invalid_fd() {
    run_test_error(r#"IO.new(-1)"#);
    run_test_error(r#"IO.new(9999)"#);
}

// The `IO.popen` tests below use `run_test_once` rather than `run_test`
// because `run_test` wraps the body in `for __i in 0..24` for JIT warmup,
// which would spawn 25 subprocesses per test — popen exercises Rust-side
// `posix_spawn`/`Command`, not the JIT, so the warmup loop adds no
// coverage but multiplies subprocess pressure by 25× and drags whole-
// suite wall time past minutes under default 8-thread parallelism on
// macOS. CRuby comparison still runs once for output parity.

/// `#lineno`, the encodings and binmode live in `IoInner` rather
/// than in hidden instance variables, so the paths that build a
/// *fresh* descriptor for an existing object — `#dup` /
/// `#initialize_copy` and `#reopen` — have to carry them over
/// explicitly. They used to ride along for free.
#[test]
fn io_per_object_state_survives_dup_and_reopen() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_iostate_#{Process.pid}_#{rand(100000)}"
            File.write(path, "one\ntwo\nthree\n")
            r = []
            f = File.open(path, "r:UTF-8:EUC-JP")
            f.gets
            r << [f.external_encoding.to_s, f.internal_encoding.to_s, f.lineno, f.binmode?]
            g = f.dup
            r << [g.external_encoding.to_s, g.internal_encoding.to_s, g.lineno, g.binmode?]
            g.close
            f.close
            # The encodings stay readable after close (CRuby keeps them).
            r << [f.external_encoding.to_s, f.internal_encoding.to_s]
            # binmode is per object and survives a dup too.
            h = File.open(path)
            h.binmode
            r << [h.binmode?, h.external_encoding.to_s, h.dup.binmode?]
            h.close
            # reopen swaps the stream, not the object.
            i = File.open(path)
            i.gets
            i.reopen(path)
            r << i.lineno
            i.close
            # #lineno= round-trips, and none of these are visible as
            # instance variables.
            j = File.open(path)
            j.lineno = 41
            j.gets
            r << [j.lineno, j.instance_variables]
            j.close
            File.unlink(path)
            r
            "##,
    );
}

#[test]
fn io_dup_ioctl_and_exact_reads() {
    // #dup wraps a dup(2)'d fd (distinct fileno, shared offset,
    // cloexec+autoclose set, IOError after close / on closed source);
    // sized reads consume the fd exactly, so syswrite lands at the
    // logical position; ioctl surfaces ENOTTY on a regular file and
    // IOError on a closed stream.
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_iodup_#{Process.pid}_#{rand(100000)}"
            File.write(path, "0123456789")
            r = []
            File.open(path) do |f|
              g = f.dup
              r << [g.fileno != f.fileno, g.autoclose?, g.close_on_exec?]
              f.read(3)
              r << g.read(3)
              g.close
              r << (begin; g.read(1); rescue IOError => e; e.message; end)
            end
            io = File.open(path); io.close
            r << (begin; io.dup; rescue IOError => e; e.message; end)
            File.open(path, "r+") { |f| f.read(2); f.syswrite("XY") }
            r << File.read(path)
            File.open(path) { |f| r << (begin; f.ioctl(0x5401); rescue SystemCallError => e; e.class.to_s; end) }
            r << (begin; io.ioctl(1); rescue IOError => e; e.message; end)
            r
            "##,
    );
}

#[test]
fn io_reopen_with_io() {
    // IO form: dup2 semantics — shared position, class/path
    // adoption, EOF reset, write redirection, error cases, #to_io
    // conversion, and the same-object no-op.
    run_test_once(
        r##"
            base = "/tmp/monoruby_test_reopen_#{Process.pid}_#{rand(100000)}"
            a = base + "_a"; b = base + "_b"
            File.write(a, "Line 1\nLine 2\n"); File.write(b, "Other 1\nOther 2\n")
            r = []
            # position of the other stream is adopted
            io = File.open(a); other = File.open(b)
            other.gets
            r << [io.reopen(other).equal?(io), io.gets, io.class.to_s, io.path == other.path]
            io.close; other.close
            # from the beginning when the other stream is unread; EOF resets
            io = File.open(a); other = File.open(b)
            io.read
            r << [io.eof?, io.reopen(other).eof?, io.gets]
            io.close; other.close
            # write redirection
            w1 = base + "_w1"; w2 = base + "_w2"
            io = File.open(w1, "w"); other = File.open(w2, "w")
            io.print "one"; io.reopen(other); io.print "two"; io.flush
            io.close; (other.close rescue nil)
            r << [File.read(w1), File.read(w2)]
            # closed argument / closed receiver raise IOError
            closed = File.open(a); closed.close
            io = File.open(a)
            r << (begin; io.reopen(closed); rescue IOError => e; e.message; end)
            io.close
            r << (begin; io.reopen(File.open(b)); rescue IOError => e; e.message; end)
            # to_io conversion; wrong-typed result is a TypeError
            conv = Object.new
            other = File.open(b)
            conv.define_singleton_method(:to_io) { other }
            io = File.open(a)
            r << [io.reopen(conv).class.to_s, io.gets]
            io.close; other.close
            bad = Object.new
            bad.define_singleton_method(:to_io) { "nope" }
            io = File.open(a)
            r << (begin; io.reopen(bad); rescue TypeError => e; e.message; end)
            # same-object reopen is a no-op
            r << io.reopen(io).equal?(io)
            io.close
            File.delete(a, b, w1, w2)
            r
            "##,
    );
}

#[test]
fn io_reopen_with_path() {
    // Path form: freopen semantics — rewind to 0, path update,
    // mode inference from the receiver (w/a create, r -> ENOENT),
    // explicit mode flags (append) pass through, #to_path
    // coercion, closed receivers allowed, close-on-exec reset.
    run_test_once(
        r##"
            require 'fcntl'
            base = "/tmp/monoruby_test_reopenp_#{Process.pid}_#{rand(100000)}"
            a = base + "_a"; b = base + "_b"; c = base + "_c"; d = base + "_d"
            File.write(a, "Line 1\nLine 2\n"); File.write(b, "Other 1\n")
            r = []
            io = File.open(a); io.gets
            io.reopen(b)
            r << [io.gets, File.basename(io.path) == File.basename(b)]
            io.close
            # closed receiver with explicit mode reopens fine
            io = File.open(a); io.close
            io.reopen(a, "r")
            r << [io.closed?, io.gets]
            io.close
            # to_path coercion
            pth = Object.new
            pth.define_singleton_method(:to_path) { b }
            io = File.open(a); io.reopen(pth); r << io.gets; io.close
            # mode inference: write-mode receivers create the target
            io = File.open(c, "w"); io.reopen(d); r << File.exist?(d); io.close
            io = File.open(c, "a"); File.delete(d); io.reopen(d); r << File.exist?(d); io.close
            # read-mode receiver + missing file -> ENOENT
            io = File.open(a)
            r << (begin; io.reopen(base + "_missing"); rescue Errno::ENOENT => e; e.class.to_s; end)
            io.close
            # explicit "ab" passes O_APPEND through; original data intact
            io = File.open(a); io.reopen(c, "ab")
            r << ((io.fcntl(Fcntl::F_GETFL) & File::APPEND) == File::APPEND)
            io.close
            # write flushed before switching; cloexec reset to true
            e1 = base + "_e1"; e2 = base + "_e2"
            io = File.open(e1, "w"); io.print "original data"
            io.close_on_exec = false
            io.reopen(e2)
            r << io.close_on_exec?
            io.print "new data"; io.flush; io.close
            r << [File.read(e1), File.read(e2)]
            File.delete(a, b, c, d, e1, e2)
            r
            "##,
    );
}

#[test]
fn io_reopen_path_modes() {
    // Explicit mode variants of the path form: "r+"/"w+"/"a+"
    // string modes, an integer-flags mode, the invalid-mode
    // ArgumentError, and mode inference from an "r+" receiver.
    run_test_once(
        r##"
            base = "/tmp/monoruby_test_reopenm_#{Process.pid}_#{rand(100000)}"
            a = base + "_a"; b = base + "_b"
            File.write(a, "aaaa"); File.write(b, "bbbb")
            r = []
            # "r+": read/write, no truncation, positioned at 0
            io = File.open(a); io.reopen(b, "r+")
            r << io.read(2); io.print "XX"; io.flush; io.close
            r << File.read(b)
            # "w+": truncates
            File.write(b, "bbbb")
            io = File.open(a); io.reopen(b, "w+")
            r << [io.read, File.read(b).bytesize]
            io.close
            # "a+": appends
            File.write(b, "bb")
            io = File.open(a); io.reopen(b, "a+")
            io.print "cc"; io.flush
            r << File.read(b)
            io.close
            # integer flags mode (WRONLY|CREAT|TRUNC == "w")
            File.write(b, "bbbb")
            io = File.open(a); io.reopen(b, File::WRONLY | File::CREAT | File::TRUNC)
            io.print "ii"; io.flush; io.close
            r << File.read(b)
            # invalid mode string
            io = File.open(a)
            r << (begin; io.reopen(b, "z"); rescue ArgumentError => e; e.class.to_s; end)
            io.close
            # mode inference from an "r+" receiver: no truncation
            File.write(b, "keep")
            io = File.open(a, "r+"); io.reopen(b)
            r << [io.read, File.read(b)]
            io.close
            File.delete(a, b)
            r
            "##,
    );
}

#[test]
fn io_reopen_mode_and_options() {
    // #2215: a mode or options make `IO#reopen` read them as
    // `rb_io_extract_modeenc` does and replace the stream's mode bits
    // and encodings wholesale; with neither, everything is kept.
    run_test_once(
        r##"
            de = Encoding.default_external
            Encoding.default_external = Encoding::ISO_8859_1
            base = "/tmp/monoruby_test_reopenopt_#{Process.pid}_#{rand(100000)}"
            a = base + "_a"; b = base + "_b"
            File.binwrite(a, "abc\r\ndef\n"); File.binwrite(b, "xyz\n")
            ee = ->(f) { [f.external_encoding.to_s, f.internal_encoding.to_s] }
            st = ->(f) { [ee.(f), f.binmode?, f.sync] }
            op = ->(m) { m ? File.open(a, m) : File.open(a) }
            r = []
            # The encodings a mode names replace the ones the stream had,
            # and a mode that names none resets them to the defaults.
            f = op.("r:euc-jp"); f.reopen(a, "r:utf-8"); r << ee.(f); f.close
            f = op.("r:euc-jp"); f.reopen(a, "r"); r << ee.(f); f.close
            f = op.("r:euc-jp:utf-8"); f.reopen(a, "r"); r << ee.(f); f.close
            f = op.("w:euc-jp"); f.reopen(b, "w"); r << ee.(f); f.close
            # No mode and no options keeps them (`**{}` included).
            f = op.("r:euc-jp"); f.reopen(a); r << ee.(f); f.close
            f = op.("r:euc-jp"); f.reopen(a, nil); r << ee.(f); f.close
            f = op.("r:euc-jp"); f.reopen(a, nil, **{}); r << ee.(f); f.close
            # The options are read too, with or without a mode.
            f = op.("r:euc-jp"); f.reopen(a, "r", encoding: "sjis"); r << ee.(f); f.close
            f = op.("r:euc-jp"); f.reopen(a, encoding: "sjis"); r << ee.(f); f.close
            f = op.(nil)
            f.reopen(a, external_encoding: "utf-8", internal_encoding: "euc-jp")
            r << ee.(f); f.close
            f = op.("r:euc-jp"); f.reopen(a, mode: "r:utf-8"); r << ee.(f); f.close
            f = op.(nil); f.reopen(a, "r", unknown_key: 1); r << ee.(f); f.close
            # `perm:` is accepted and ignored; a 3rd positional is not an
            # option Hash.
            f = op.(nil); f.reopen(a, "r", perm: 0644); r << ee.(f); f.close
            f = op.(nil)
            r << (begin; f.reopen(a, "r", 0644); rescue ArgumentError => e; e.message; end)
            f.close
            # Binary mode: set by the mode string or by `binmode:`, and
            # cleared by a mode without `b`.
            f = op.("r:euc-jp"); f.reopen(a, "rb"); r << st.(f); f.close
            f = op.("rb"); f.reopen(a, "r"); r << st.(f); f.close
            f = op.("rb"); f.reopen(a); r << st.(f); f.close
            f = op.(nil); f.binmode; f.reopen(a, "r"); r << st.(f); f.close
            f = op.(nil); f.reopen(a, binmode: true); r << st.(f); f.close
            f = op.("rb"); f.reopen(a, textmode: true); r << st.(f); f.close
            # Text mode and the newline options replace the decorator.
            f = op.("rt"); r << f.read; f.reopen(a, "r"); r << f.read; f.close
            f = op.(nil); f.reopen(a, "rt"); r << f.read; f.close
            f = op.(nil); f.reopen(a, "r", newline: :universal); r << f.read; f.close
            f = op.(nil); f.reopen(a, "r", universal_newline: true); r << f.read; f.close
            f = File.open(a, "r", newline: :universal); r << f.read
            f.reopen(a); r << f.read; f.close
            f = File.open(b, "w"); f.reopen(b, "w", newline: :crlf)
            f.write("a\nb\n"); f.close; r << File.binread(b)
            f = File.open(b, "w", newline: :crlf); f.reopen(b, "w")
            f.write("a\nb\n"); f.close; r << File.binread(b)
            # `flags:` ORs open(2) bits onto the mode's.
            File.binwrite(b, "xyz\n")
            f = op.(nil); f.reopen(b, flags: File::WRONLY | File::APPEND)
            f.write("q"); f.close; r << File.read(b)
            f = op.(nil); f.reopen(b, "w", flags: File::APPEND)
            f.write("r"); f.close; r << File.read(b)
            # The read-conversion options are replaced as well.
            File.binwrite(b, "\xE3\x81\x82\xFF\n")
            f = op.(nil)
            f.reopen(b, "r:utf-8:euc-jp", invalid: :replace, replace: "?")
            r << f.read.bytes; f.close
            f = File.open(b, "r:utf-8:euc-jp", invalid: :replace, replace: "?")
            f.reopen(b, "r:utf-8:euc-jp")
            r << (begin; f.read; rescue Encoding::InvalidByteSequenceError => e; e.message; end)
            f.close
            # `sync` goes with the mode bits, and `#lineno` does not.
            f = File.open(b, "w"); f.sync = true; f.reopen(b, "w"); r << f.sync; f.close
            f = File.open(b, "w"); f.sync = true; f.reopen(b); r << f.sync; f.close
            f = op.(nil); f.gets; f.reopen(a, "r"); r << [f.lineno, f.pos]; f.close
            # The IO form takes the other stream's encodings, and ignores
            # the options.
            f = op.("r:euc-jp"); g = op.("r:utf-8")
            f.reopen(g, encoding: "sjis"); r << ee.(f); f.close; g.close
            # A closed receiver may be reopened with a mode.
            f = op.("r:euc-jp"); f.close; f.reopen(a, "r:utf-8")
            r << [ee.(f), f.closed?]; f.close
            File.delete(a, b)
            Encoding.default_external = de
            r
            "##,
    );
}

#[test]
fn io_reopen_mode_and_options_errors() {
    // #2215: every error `rb_io_extract_modeenc` can raise reaches
    // `IO#reopen`, before the receiver's stream is disturbed, and one
    // of the process's own streams may not lose an access mode.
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
            base = "/tmp/monoruby_test_reopenerr_#{Process.pid}_#{rand(100000)}"
            a = base + "_a"
            File.binwrite(a, "abc\r\ndef\n")
            ee = ->(f) { [f.external_encoding.to_s, f.internal_encoding.to_s] }
            io = File.open(a)
            res = [
              t { io.reopen(a, "r", mode: "r:utf-8") },
              t { io.reopen(a, "r:utf-8", encoding: "sjis") },
              t { io.reopen(a, "rb", textmode: true) },
              t { io.reopen(a, "rt", binmode: true) },
              t { io.reopen(a, "rb", newline: :universal) },
              t { io.reopen(a, "r", newline: :bogus) },
              t { io.reopen(a, "r", invalid: :bogus) },
              t { io.reopen(a, external_encoding: "nosuch") },
              t { io.reopen(a, "r", internal_encoding: "nosuch") },
              t { io.reopen(a, "z") },
              t { io.reopen(a, :r) },
              # An unknown name in the mode string is a warning.
              t { io.reopen(a, "r:nosuch"); ee.(io) },
              # #2216 reaches the reopen paths too.
              t { io.reopen(a, "r:utf-16le") },
              t { (io.reopen(a, "rb:utf-16le"); [ee.(io), io.binmode?]) },
              t { io.reopen(a, "r:utf-16le:utf-8"); ee.(io) },
              # A `BOM|` name is read, but the mark is not consumed.
              t { io.reopen(a, "r:BOM|utf-8"); [ee.(io), io.read(3)] },
              # A failed extraction leaves the old state, a failed open
              # the new one.
              t { io.reopen(a, "r:euc-jp"); ee.(io) },
              t { (io.reopen(a, "r", external_encoding: "nosuch") rescue nil); ee.(io) },
              t { (io.reopen("/nonexistent/x", "r:utf-8") rescue nil); [ee.(io), io.closed?] },
              # The three streams the process started with.
              t { $stdin.reopen(a, "w") },
              t { $stderr.reopen(a, "r") },
            ]
            io.close
            File.delete(a)
            Encoding.default_external = de
            res
            "##,
    );
}

#[test]
fn ascii_incompatible_encoding_needs_binmode() {
    // #2216: a readable text-mode stream cannot take an external
    // encoding that is not ASCII-compatible unless what it reads is
    // converted. The check runs before anything is opened, created,
    // truncated or run.
    run_test_once(
        r##"
            def t
              yield
            rescue Exception => e
              [e.class, e.message]
            end
            de = Encoding.default_external
            Encoding.default_external = Encoding::ISO_8859_1
            path = "/tmp/mr_asc_#{Process.pid}.txt"
            File.binwrite(path, "abc\n")
            made = path + ".made"
            ex = -> { v = File.exist?(made); File.delete(made) if v; v }
            ee = ->(f) { [f.external_encoding.to_s, f.internal_encoding.to_s] }
            fd = -> { IO.sysopen(path) }
            res = [
              # The issue's cases.
              t { File.open(path, "r:utf-16le") { |f| ee.(f) } },
              t { File.open(path, external_encoding: "utf-16le") { |f| ee.(f) } },
              t { IO.new(fd.(), "r:utf-16le") },
              t { File.read(path, encoding: "utf-16le") },
              t { IO.popen("true", "r:utf-16le") { } },
              t { r, w = IO.pipe("utf-16le"); r.close; w.close },
              t { File.open(path) { |f| f.set_encoding("utf-16le") } },
              # Binary mode or a conversion makes it fine, and a write
              # stream is never checked.
              t { File.open(path, "rb:utf-16le") { |f| [ee.(f), f.binmode?] } },
              t { File.open(path, "r:utf-16le:utf-8") { |f| ee.(f) } },
              t { File.open(path, "r", binmode: true, encoding: "utf-16le") { |f| ee.(f) } },
              t { File.open(path, flags: File::BINARY, encoding: "utf-16le") { |f| ee.(f) } },
              t { File.open(made, "w:utf-16le") { |f| ee.(f) } }, ex.(),
              t { IO.popen("cat", "w:utf-16le") { |f| ee.(f) } },
              t { r, w = IO.pipe("utf-16le:utf-8"); a = ee.(r); r.close; w.close; a },
              t { r, w = IO.pipe("utf-16le", "utf-8"); a = ee.(r); r.close; w.close; a },
              # Nothing is created, truncated or run by a refused open.
              t { File.open(made, "w+:utf-16le") { } }, ex.(),
              t { File.open(made, "a+", encoding: "utf-32be") { } }, ex.(),
              t { File.open(made, File::RDWR | File::CREAT, encoding: "utf-16be") { } }, ex.(),
              t { IO.popen("touch #{made}", "r:utf-16le") { } }, ex.(),
              t { IO.popen("touch #{made}", "r+", external_encoding: "utf-16le") { } }, ex.(),
              # `"-"` and the external encoding twice mean no conversion.
              t { File.open(path, "r:utf-16le:-") { |f| ee.(f) } },
              t { File.open(path, "r:utf-16le:utf-16le") { |f| ee.(f) } },
              t { File.open(path, "r", external_encoding: "utf-16le", internal_encoding: "utf-16le") { |f| ee.(f) } },
              # A conversion *to* one is fine; so is a `BOM|` name with a
              # conversion behind it.
              t { File.open(path, "r:utf-8:utf-16le") { |f| ee.(f) } },
              t { File.open(path, "r:BOM|utf-16le") { |f| ee.(f) } },
              t { File.open(path, "rb:BOM|utf-16le") { |f| ee.(f) } },
              # Every encoding `rb_enc_asciicompat` says no to.
              t { File.open(path, "r:utf-16") { |f| ee.(f) } },
              t { File.open(path, "r:utf-32") { |f| ee.(f) } },
              t { File.open(path, "r:utf-7") { |f| ee.(f) } },
              t { File.open(path, "r:iso-2022-jp") { |f| ee.(f) } },
              t { File.open(path, "r:cp50221") { |f| ee.(f) } },
              t { File.open(path, "r:ibm037") { |f| ee.(f) } },
              t { File.open(path, "r:utf-32le") { |f| ee.(f) } },
              t { File.open(path, "r:sjis") { |f| ee.(f) } },
              # Text mode spelled by the mode string or an option.
              t { File.open(path, "rt:utf-16le") { |f| ee.(f) } },
              t { File.open(path, "r", textmode: true, encoding: "utf-16le") { |f| ee.(f) } },
              t { File.open(path, "r:utf-16le", newline: :universal) { |f| ee.(f) } },
              t { File.open(path, "r+:utf-16le") { |f| ee.(f) } },
              # The other open entry points.
              t { IO.for_fd(fd.(), "r:utf-16le") },
              t { File.new(path, "r:utf-16le") },
              t { open(path, "r:utf-16le") { } },
              t { File.readlines(path, encoding: "utf-16le") },
              t { File.foreach(path, encoding: "utf-16le") { } },
              t { IO.read(path, open_args: ["r:utf-16le"]) },
              t { IO.readlines(path, open_args: ["rb:utf-16le"]).size },
              t { File.write(made, "a", encoding: "utf-16le") }, ex.(),
              t { File.write(made, "a", mode: "r+", encoding: "utf-16le") }, ex.(),
            ]
            File.delete(path)
            Encoding.default_external = de
            res
            "##,
    );
}

#[test]
fn io_popen_argv_env_opts_forms() {
    // Array form [env, cmd, arg..., exec_opts], outside env hash,
    // chdir: (String and #to_path), subclass instantiation, and
    // encoding options on the read end.
    run_test_once(
        r##"
            r = []
            IO.popen([{"PV" => "pv"}, "sh", "-c", "echo $PV"]) { |io| r << io.read }
            IO.popen([{"PV" => "pv2"}, "sh", "-c", "echo $PV 1>&2", {err: [:child, :out]}], "r") { |io| r << io.read }
            IO.popen({"PV" => "pv3"}, ["sh", "-c", "echo $PV"], "r") { |io| r << io.read }
            IO.popen(["pwd"], "r", chdir: "/tmp") { |io| r << io.read }
            o = Object.new
            def o.to_path; "/tmp"; end
            IO.popen(["pwd"], chdir: o) { |io| r << io.read }
            myio = Class.new(IO)
            r << (myio.popen("echo sub") { |io| io.class == myio })
            IO.popen("echo enc", external_encoding: "iso-8859-1") { |io| r << io.read.encoding.name }
            IO.popen("echo enc2", "r:utf-8:iso-8859-1") { |io| r << [io.external_encoding.name, io.internal_encoding.name] }
            r
            "##,
    );
}

#[test]
fn io_popen_read_stdout() {
    run_test_once(
        r#"
            io = IO.popen("echo hello")
            s = io.read
            io.close
            s
            "#,
    );
}

#[test]
fn io_popen_with_block_returns_block_result() {
    run_test_once(
        r#"
            IO.popen("echo world") { |io| io.read.chomp }
            "#,
    );
}

#[test]
fn io_popen_block_sets_last_status() {
    run_test_once(
        r#"
            IO.popen(["true"]) { |io| io.read }
            [$?.class.to_s, $?.exitstatus]
            "#,
    );
    run_test_once(
        r#"
            IO.popen(["false"]) { |io| io.read }
            $?.exitstatus
            "#,
    );
}

#[test]
fn io_popen_write_mode() {
    run_test_no_result_check(
        r#"
            io = IO.popen("cat >/dev/null", "w")
            io.write("bar")
            io.close
            "#,
    );
}

#[test]
fn io_popen_array_command_avoids_shell() {
    // Array form should pass args directly without going through sh -c.
    run_test_once(
        r#"
            IO.popen(["echo", "a b"]) { |io| io.read }
            "#,
    );
}

#[test]
fn io_popen_stderr_to_stdout() {
    run_test_once(
        r#"
            IO.popen(["sh", "-c", "echo out; echo err 1>&2"], err: [:child, :out]) { |io| io.read }
            "#,
    );
}

#[test]
fn io_popen_err_redirect_forms() {
    // `err:` takes `spawn`'s redirect forms (it used to honor only
    // `[:child, :out]` and drop the rest silently).
    run_test_once(
        r#"
            require "tmpdir"
            cmd = ["sh", "-c", "echo out; echo err 1>&2"]
            Dir.mktmpdir do |dir|
              path = File.join(dir, "err.txt")
              res = []
              res << IO.popen(cmd, "r", err: path, &:read)
              res << File.read(path)
              File.write(path, "old\n")
              res << IO.popen(cmd, err: [path, "a"], &:read)
              res << File.read(path)
              res << IO.popen(cmd, err: File::NULL, &:read)
              r, w = IO.pipe
              res << IO.popen(cmd, err: w, &:read)
              w.close
              res << r.read
              r.close
              res << IO.popen(cmd, err: :close, &:read)
              begin
                IO.popen(cmd, err: :bogus)
              rescue ArgumentError => e
                res << e.message
              end
              res
            end
            "#,
    );
}

#[test]
fn io_popen_fork_form() {
    // `IO.popen("-")` forks (#1861): the parent reads/writes the
    // child's stdout/stdin, the child sees `nil`; with a block it runs
    // in both and the child leaves by `_exit(0)`, its exception
    // dropped.
    run_test_once(
        r#"
            res = []
            io = IO.popen("-")
            if io
              res << io.read
              io.close
              res << $?.success?
            else
              puts "child"
              exit!(0)
            end
            res << IO.popen("-") { |f| f ? f.read : (puts "blk"; raise "dropped") }
            res << $?.exitstatus
            res << IO.popen("-", "r+") { |f|
              if f
                f.puts "ping"
                f.close_write
                f.read
              else
                puts "got #{STDIN.gets}"
              end
            }
            res << IO.popen("-", "w") { |f| f ? (f.puts "x"; :parent) : (STDIN.read) }
            res
            "#,
    );
}

#[test]
fn io_popen_takes_spawn_options() {
    // The command runs through the spawn engine, so `IO.popen` takes
    // every exec option, checks them as `spawn` does, and reports a
    // failed child-side call by name (#1862).
    run_test_once(
        r#"
            res = []
            res << IO.popen(["sh", "-c", "umask"], umask: 0o27, &:read)
            res << IO.popen(["cat"], "r", in: File::NULL, &:read)
            res << IO.popen(["echo hi"]) { :ran } rescue res << $!.class
            res << IO.popen("echo hi | tr h H", &:read)
            res << IO.popen({"A" => "outer"}, [{"A" => "inner"}, "sh", "-c", "echo $A"], &:read)
            res << IO.popen("cat > /dev/null", "w") { |f| f.fileno.is_a?(Integer) }
            [
              -> { IO.popen(["true"], out: File::NULL) {} },
              -> { IO.popen(["cat"], "w", in: File::NULL) {} },
              -> { IO.popen(["true"], "w", err: [:child, :out]) {} },
              -> { IO.popen(["true"], err: 99) {} },
              -> { IO.popen(["true"], chdir: "/nonexistent-dir-xyzzy") {} },
              -> { IO.popen(["true"], 3 => "/nonexistent-dir-xyzzy/x") {} },
              -> { IO.popen(["no-such-cmd-xyzzy"]) {} },
              -> { IO.popen() },
              -> { IO.popen([]) },
            ].each do |f|
              f.call
              res << :no_error
            rescue => e
              res << [e.class, e.message]
            end
            res << $?.exitstatus
            res
            "#,
    );
}

#[test]
fn io_write_error_messages() {
    // A failed write names the function and the stream's path, as
    // CRuby's `rb_syserr_new_path_in` does; a stream without a path
    // (a pipe) gets the bare description (#1860). A close that fails
    // to flush still closes.
    run_test_once(
        r#"
            r, w = IO.pipe
            r.close
            io = IO.new(w.fileno, "w", path: "named", autoclose: false)
            res = []
            run = ->(&b) { begin; b.call; res << :ok; rescue => e; res << [e.class, e.message]; end }
            run.() { io.write "x"; io.flush }
            run.() { $VERBOSE = nil; io.syswrite "x" }
            run.() { io.write_nonblock "x" }
            run.() { io.pwrite "x", 0 }
            run.() { io.seek 0 }
            run.() { io.pos }
            run.() { io.write "x"; io.rewind }
            run.() { w.syswrite "x" }
            run.() { w.write_nonblock "x" }
            run.() { w.sync = false; w.write "x"; w.close }
            res << w.closed?
            run.() { io.write "x"; io.close }
            res << io.closed?
            res
            "#,
    );
    // `write_nonblock` lands after what a `write` buffered; `pwrite`
    // leaves the buffer alone.
    run_test_once(
        r##"
            require "tmpdir"
            Dir.mktmpdir do |d|
              res = []
              File.open("#{d}/a", "w+") { |f| f.write "aaaa"; f.pwrite "b", 0 }
              res << File.read("#{d}/a")
              r, w = IO.pipe
              w.sync = false
              w.write "1"
              w.write_nonblock "2"
              w.close
              res << r.read
            end
            "##,
    );
}

#[test]
fn file_open_block_close_error_replaces_the_blocks() {
    // `File.open` closes in an `ensure`: a flush that fails there
    // replaces the block's own exception. (/dev/full is Linux-only.)
    run_test_once_live(
        r#"
            if File.exist?("/dev/full")
              begin
                File.open("/dev/full", "w") { |f| f.write "x"; raise "block" }
              rescue => e
                [e.class, e.message]
              end
            end
            "#,
    );
}

#[test]
fn io_popen_pid_is_integer() {
    run_test_once(
        r#"
            io = IO.popen("true")
            pid = io.pid
            io.close
            pid.is_a?(Integer)
            "#,
    );
}

#[test]
fn io_popen_empty_args() {
    run_test_error(r#"IO.popen"#);
}

#[test]
fn io_wait_constants() {
    run_test(
        r#"
            [IO::READABLE, IO::WRITABLE, IO::PRIORITY]
            "#,
    );
}

#[test]
fn io_wait_require() {
    // `require "io/wait"` should succeed (the methods are built-in,
    // but the file must exist so libraries that require it don't
    // fail with LoadError).
    run_test(
        r#"
            require "io/wait"
            [IO.instance_method(:wait_readable).is_a?(UnboundMethod),
             IO.instance_method(:wait_writable).is_a?(UnboundMethod)]
            "#,
    );
}

#[test]
fn io_wait_pipe_readable() {
    // wait(events, timeout): when readable within the timeout, returns
    // the event mask (Integer form). When not, returns nil.
    run_test(
        r#"
            r, w = IO.pipe
            w.write("hi")
            a = r.wait(IO::READABLE, 1)
            b = r.wait_readable(1)
            [a, b == r]
            "#,
    );
    run_test(
        r#"
            r, _w = IO.pipe
            [r.wait(IO::READABLE, 0), r.wait_readable(0)]
            "#,
    );
}

#[test]
fn io_wait_pipe_writable() {
    // Fresh pipe writer is writable immediately.
    run_test(
        r#"
            _r, w = IO.pipe
            [w.wait(IO::WRITABLE, 0), w.wait_writable(0) == w]
            "#,
    );
}

#[test]
fn io_wait_returns_self_in_symbol_form() {
    // Any accepted symbol combination returns `self` on ready, `nil`
    // on timeout.
    run_test(
        r#"
            r, w = IO.pipe
            w.write("x")
            [
              r.wait(:r, 0) == r,
              r.wait(:read, 0) == r,
              r.wait(:readable, 0) == r,
              r.wait(0, :r) == r,
              r.wait(:r, 0, :w) == r,
            ]
            "#,
    );
    run_test(
        r#"
            r, _w = IO.pipe
            r.wait(:r, 0).nil?
            "#,
    );
}

#[test]
fn io_wait_writable_symbols() {
    run_test(
        r#"
            _r, w = IO.pipe
            [
              w.wait(:w, 0) == w,
              w.wait(:write, 0) == w,
              w.wait(:writable, 0) == w,
              w.wait(0, :rw) == w,
              w.wait(:read_write, 0) == w,
              w.wait(:readable_writable, 0) == w,
            ]
            "#,
    );
}

#[test]
fn io_wait_event_mask_not_ready() {
    // wait(events, 0) on a not-yet-readable pipe returns nil.
    run_test(
        r#"
            r, _w = IO.pipe
            r.wait(IO::READABLE, 0)
            "#,
    );
}

#[test]
fn io_wait_rejects_nonpositive_events() {
    run_test_error(r#"r, _w = IO.pipe; r.wait(0, 0)"#);
    run_test_error(r#"r, _w = IO.pipe; r.wait(-1, 0)"#);
}

#[test]
fn io_wait_rejects_unknown_symbol_mode() {
    run_test_error(r#"r, _w = IO.pipe; r.wait(:wrong, 0)"#);
}

#[test]
fn io_wait_rejects_multiple_timeouts() {
    run_test_error(r#"r, _w = IO.pipe; r.wait(0, 10, :r)"#);
}

#[test]
fn io_wait_rejects_too_many_positional_args() {
    run_test_error(r#"r, _w = IO.pipe; r.wait(IO::READABLE, 0, 1)"#);
}

#[test]
fn io_wait_on_closed_stream_raises() {
    run_test_error(
        r#"
            r, _w = IO.pipe
            r.close
            r.wait(IO::READABLE, 0)
            "#,
    );
    run_test_error(
        r#"
            r, _w = IO.pipe
            r.close
            r.wait_readable(0)
            "#,
    );
}

#[test]
fn io_wait_priority() {
    // `wait_priority` is a read-side event; call on the read end of the
    // pipe so it doesn't raise "not opened for reading" on CRuby.
    run_test(
        r#"
            r, _w = IO.pipe
            r.wait_priority(0).nil?
            "#,
    );
}

#[test]
fn io_seek() {
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_test_seek_#{Process.pid}"
            File.write(path, "0123456789")
            f = File.open(path)
            f.seek(3)
            s = f.read
            raise "expected '3456789' but got '#{s}'" unless s == "3456789"
            f.seek(0, IO::SEEK_SET)
            s = f.read(2)
            raise "expected '01' but got '#{s}'" unless s == "01"
            f.seek(2, IO::SEEK_CUR)
            s = f.read(2)
            raise "expected '45' but got '#{s}'" unless s == "45"
            f.seek(-3, IO::SEEK_END)
            s = f.read
            raise "expected '789' but got '#{s}'" unless s == "789"
            raise "seek should return 0" unless f.seek(0) == 0
            f.seek(0, :SET)
            raise "symbol :SET" unless f.read(1) == "0"
            f.seek(0, :END)
            raise "symbol :END" unless f.read == ""
            f.close
            File.delete(path)
            "#,
    );
}

#[test]
fn io_seek_errors() {
    run_test_error(
        r#"
            path = "/tmp/monoruby_test_seek_neg_#{Process.pid}"
            File.write(path, "abc")
            f = File.open(path)
            begin
              f.seek(-1)
            ensure
              f.close
              File.delete(path)
            end
            "#,
    );
    // An unseekable IO raises (Errno::ESPIPE). A pipe, not `$stdout`:
    // the test's stdout is whatever runs it, and when it is redirected to a
    // file (`cargo test > log`) seeking it succeeds.
    run_test_error(
        r#"
            r, w = IO.pipe
            begin
              w.seek(0)
            ensure
              r.close
              w.close
            end
            "#,
    );
}

#[test]
fn io_try_convert() {
    run_tests(&[
        r#"IO.try_convert($stdout).equal?($stdout)"#,
        r#"IO.try_convert("hello")"#,
        r#"IO.try_convert(42)"#,
        r#"IO.try_convert(nil)"#,
        // Custom #to_io that returns self.
        r#"
            klass = Class.new do
              def initialize(io); @io = io; end
              def to_io; @io; end
            end
            obj = klass.new($stdout)
            IO.try_convert(obj).equal?($stdout)
            "#,
    ]);
}

#[test]
fn io_class_write_binread_binwrite() {
    run_test_once(
        r#"
            base = "/tmp/monoruby_io_write_test_#{Process.pid}_#{rand(100000)}"
            paths = [base + ".w", base + ".bw"]
            begin
              n1 = IO.write(paths[0], "abc\ndef")
              n2 = IO.binwrite(paths[1], "binary\0content")
              [n1, n2, IO.binread(paths[0]), IO.binread(paths[1]),
               IO.binread(paths[0], 3), IO.binread(paths[0], 3, 4)]
            ensure
              paths.each { |p| File.unlink(p) rescue nil }
            end
            "#,
    );
}

#[test]
fn io_open_with_mode() {
    // IO.open routes through the same opener as File.open / File.new.
    // Exercise both fd and path forms with a string mode and an
    // Integer flag bag.
    run_test_once(
        r#"
            path = "/tmp/monoruby_test_io_open_#{Process.pid}_#{rand(100000)}"
            begin
              f = IO.open(IO.sysopen(path, "w"), "w")
              f.write("a-")
              f.close
              IO.open(IO.sysopen(path, "a"), File::WRONLY) { |g| g.write("b") }
              File.read(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_new_on_existing_fd_no_double_close() {
    // `IO.new(other.fileno)` / `IO.open(other.fileno)` must not create a
    // second *closing* owner of the fd: monoruby stores fds in Rust
    // `OwnedFd`s, which abort the process on a double close. The new IO
    // borrows the fd (same fileno) and only the original owner closes it.
    // Regression: previously this aborted with "IO Safety violation".
    run_test_once(
        r#"
            r, w = IO.pipe
            io2 = IO.new(w.fileno)
            same = (io2.fileno == w.fileno)
            w.close
            r.close
            GC.start
            same
            "#,
    );
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_dc_#{Process.pid}_#{rand(100000)}"
            begin
              f = File.open(path, "w")
              g = File.open(f.fileno, "w")
              same = (g.fileno == f.fileno)
              f.close
              GC.start
              same
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn file_path_survives_close_and_nul_paths_rejected() {
    // security/cve_2018_6914 + cve_2018_8779: tempfile.rb's cleanup
    // runs `File.unlink(file.path)` on a *closed* file, so `File#path`
    // must stay readable after close (CRuby keeps it; we previously
    // returned nil, giving "no implicit conversion of NilClass").
    run_test(
        r#"
            f = File.open("Cargo.toml")
            f.close
            [f.path, f.closed?]
            "#,
    );
    // Tempfile#close! end-to-end (unlink of the closed file).
    run_test_once(
        r#"
            require "tempfile"
            t = Tempfile.new("mrb_sec")
            path = t.path
            t.close!
            [path.nil?, File.exist?(path)]
            "#,
    );
    // security/cve_2018_8780: a NUL byte anywhere in a path raises
    // ArgumentError up front (previously an opaque RuntimeError from
    // the failed CString conversion).
    run_test(
        r#"
            %w[entries foreach children].map { |m|
              begin
                Dir.send(m, "/tmp\0x")
                :no_raise
              rescue ArgumentError => e
                e.message
              end
            } + [begin; File.open("/tmp\0x"); :no_raise; rescue ArgumentError => e; e.message; end]
            "#,
    );
}

#[test]
fn io_binmode_and_autoclose() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              [f.binmode.equal?(f), f.binmode?, f.autoclose?, (f.autoclose = false)]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_autoclose_round_trip() {
    // The flag must actually be tracked, not silently coerced. The
    // `File.new(other.fileno, autoclose: false)` pattern from
    // `logger/log_device.rb` aborts with "IO Safety violation" on GC if
    // the new wrapper still claims ownership of the borrowed fd.
    run_test(
        r#"
            File.open("Cargo.toml") do |f|
              before = f.autoclose?
              f.autoclose = false
              after = f.autoclose?
              [before, after, f.autoclose?]
            end
            "#,
    );
}

#[test]
fn io_new_with_autoclose_false() {
    // `File.new(integer_fd, autoclose: false, path: ...)` must parse the
    // options Hash so the wrapper does not double-close the borrowed fd.
    // This is the crash-on-GC pattern from `logger/log_device.rb`.
    run_test(
        r#"
            File.open("Cargo.toml") do |f|
              g = File.new(f.fileno, autoclose: false, path: "borrowed")
              ac = g.autoclose?
              g.close
              ac
            end
            "#,
    );
}

#[test]
fn io_advise() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              [
                f.advise(:normal),
                f.advise(:sequential, 0, 0),
                f.advise(:willneed, 0, 16),
              ]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_advise_unknown() {
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            begin
              f.advise(:bogus)
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_pos_tell_rewind() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              a = f.pos
              f.read(5)
              b = f.pos
              c = f.tell
              f.rewind
              [a, b, c, f.pos]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_pos_set() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              f.pos = 4
              [f.pos, f.read(2)]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_eof() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_eof_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "ab")
              f = File.open(path)
              before = f.eof?
              f.read
              after = f.eof?
              [before, after, f.eof]
            ensure
              f&.close
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_getbyte_readbyte() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              [f.getbyte, f.getbyte, f.readbyte]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_readbyte_eof_raises() {
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_readbyte_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "")
              f = File.open(path)
              begin
                f.readbyte
              ensure
                f.close
              end
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_getc_readchar() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              [f.getc, f.getc, f.readchar]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_readchar_eof_raises() {
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_readchar_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "")
              f = File.open(path)
              begin
                f.readchar
              ensure
                f.close
              end
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_sysseek() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              [f.sysseek(0), f.sysseek(3), f.sysseek(0, IO::SEEK_END) >= 0]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_lineno_accessors() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              before = f.lineno
              f.lineno = 10
              [before, f.lineno]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_to_io_to_i() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              [f.to_io.equal?(f), f.to_i == f.fileno]
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_inst_readlines() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_readlines_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "line1\nline2\nline3\n")
              f = File.open(path)
              lines = f.readlines
              f.close
              lines
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_class_readlines() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_classreadlines_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "a\nb\nc")
              IO.readlines(path)
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_class_readlines_foreach_encoding() {
    run_test(
        r#"
            File.write("/tmp/mr_rlf.txt", "a\nb\nc\n")
            r = []
            r << IO.readlines("/tmp/mr_rlf.txt")
            # (default-external name is locale-dependent in the sandbox
            # oracle, so only explicit encodings are asserted)
            r << IO.readlines("/tmp/mr_rlf.txt", encoding: "iso-8859-1")
                     .map { |l| l.encoding.name }.uniq
            r << IO.readlines("/tmp/mr_rlf.txt", nil)            # whole file, one elem
            r << IO.readlines("/tmp/mr_rlf.txt", 2)              # limit (ignored)
            r << IO.readlines("/tmp/mr_rlf.txt",
                              open_args: ["r:euc-jp"]).first.encoding.name
            acc = []
            IO.foreach("/tmp/mr_rlf.txt", encoding: "iso-8859-1") do |line|
              acc << [line, line.encoding.name]
            end
            r << acc
            ext = []
            IO.foreach("/tmp/mr_rlf.txt", external_encoding: "utf-8",
                       internal_encoding: "utf-16le") { |l| ext << l.encoding.name }
            r << ext.uniq
            File.unlink("/tmp/mr_rlf.txt")
            r
            "#,
    );
    // write/append-only mode (no :open_args) -> IOError.
    run_test_error(
        r#"File.write("/tmp/mr_rlf2.txt","x"); IO.readlines("/tmp/mr_rlf2.txt", mode: "w")"#,
    );
    run_test_error(
        r#"File.write("/tmp/mr_rlf3.txt","x"); IO.foreach("/tmp/mr_rlf3.txt", mode: "a") { |l| l }"#,
    );
    // missing file -> Errno::ENOENT.
    run_test_error(r#"IO.readlines("/tmp/mr_no_dir_qq/none.txt")"#);
}

#[test]
fn io_class_readlines_foreach_more_paths() {
    run_test(
        r#"
            File.write("/tmp/mr_rlf4.txt", "x\ny\nz\n")
            r = []
            # foreach: whole content when separator is nil
            acc = []
            IO.foreach("/tmp/mr_rlf4.txt", nil) { |c| acc << c }
            r << acc
            # limit object: #to_int is invoked (value not enforced) and
            # the lines are still yielded -> no error, full lines.
            lim = Object.new
            def lim.to_int; 3; end
            cnt = []
            IO.foreach("/tmp/mr_rlf4.txt", "\n", lim) { |l| cnt << l }
            r << cnt
            r << IO.readlines("/tmp/mr_rlf4.txt", "\n", lim)
            # tag_with_encs: external BINARY => internal ignored.
            s = IO.readlines("/tmp/mr_rlf4.txt", mode: "rb:binary:utf-8").first
            r << s.encoding.name
            File.unlink("/tmp/mr_rlf4.txt")
            r
            "#,
    );
    // A limit object that can't convert -> TypeError.
    run_test_error(
        r#"File.write("/tmp/mr_rlf5.txt","a\n"); IO.foreach("/tmp/mr_rlf5.txt", "\n", Object.new) { |l| l }"#,
    );
}

#[test]
fn io_gets() {
    // Read line-by-line via gets and stop at EOF (gets returns nil).
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_gets_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "alpha\nbeta\ngamma\n")
              f = File.open(path)
              lines = []
              while (line = f.gets); lines << line; end
              tail = f.gets
              f.close
              [lines, tail]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_flush() {
    // `IO#flush` returns self, but the IO instance identity differs
    // between monoruby and CRuby runs, so reduce the result to a
    // boolean.
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              f.flush.equal?(f)
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_closed_predicate() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_closed_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "x")
              f = File.open(path)
              before = f.closed?
              f.close
              [before, f.closed?]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_close_read_close_write() {
    // close_read / close_write are only valid for duplex IOs. Use a
    // bidirectional `popen` to exercise both halves.
    run_test_once(
        r#"
            io = IO.popen("cat", "r+")
            begin
              io.close_write
              writable_after = io.closed?
              io.close_read
              [writable_after, io.closed?]
            ensure
              io.close rescue nil
            end
            "#,
    );
}

#[test]
fn io_close_read_on_nonduplex_raises() {
    run_test_error(
        r#"
            r, w = IO.pipe
            begin
              w.close_read
            ensure
              r.close
              w.close
            end
            "#,
    );
}

#[test]
fn io_syswrite_returns_bytes_written() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_syswrite_#{Process.pid}_#{rand(100000)}"
            begin
              f = File.open(path, "w")
              n = f.syswrite("hello")
              f.close
              [n, File.read(path)]
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_pread_pwrite() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_prw_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "1234567890")
              f = File.open(path, "r+")
              res = []
              res << f.pread(4, 0)          # "1234"
              res << f.pread(3, 4)          # "567"
              buf = +"foo"
              res << f.pread(5, 0, buf).equal?(buf)  # true
              res << buf                    # "12345"
              res << f.read                 # whole file (pread didn't move pos)
              res << f.pwrite("XY", 2)      # 2
              res << f.pread(10, 0)         # "12XY567890"
              res << (f.pread(0, 400) == "")  # maxlen 0 ignores offset
              f.close
              res
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_pread_errors() {
    // EOFError past end-of-file.
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_pread_eof_#{Process.pid}_#{rand(100000)}"
            File.write(path, "abc")
            f = File.open(path, "r")
            begin
              f.pread(1, 100)
            ensure
              f.close
              File.unlink(path) rescue nil
            end
            "#,
    );
    // Negative maxlen ⇒ ArgumentError.
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_pread_neg_#{Process.pid}_#{rand(100000)}"
            File.write(path, "abc")
            f = File.open(path, "r")
            begin
              f.pread(-1, 0)
            ensure
              f.close
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_set_encoding_by_bom_basic() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_bom_#{Process.pid}_#{rand(100000)}"
            begin
              File.binwrite(path, "\xEF\xBB\xBFabc")
              f = File.open(path, "rb")
              res = []
              res << f.set_encoding_by_bom.name      # "UTF-8"
              res << f.external_encoding.name        # "UTF-8"
              res << f.read                          # "abc" (BOM consumed)
              f.close
              # No BOM ⇒ nil, bytes preserved.
              File.binwrite(path, "plain")
              g = File.open(path, "rb")
              res << g.set_encoding_by_bom.inspect   # "nil"
              res << g.read(5)                       # "plain"
              g.close
              res
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_set_encoding_by_bom_guards() {
    // Not in binmode ⇒ ArgumentError.
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_bomg_#{Process.pid}_#{rand(100000)}"
            begin
              File.binwrite(path, "\xEF\xBB\xBF")
              f = File.open(path, "r")          # text mode
              begin; f.set_encoding_by_bom; ensure; f.close; end
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
    // External encoding already set ⇒ ArgumentError.
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_bomg2_#{Process.pid}_#{rand(100000)}"
            begin
              File.binwrite(path, "\xEF\xBB\xBF")
              f = File.open(path, "rb")
              f.set_encoding("utf-8")
              begin; f.set_encoding_by_bom; ensure; f.close; end
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
    // Not readable ⇒ nil (write-only).
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_bomg3_#{Process.pid}_#{rand(100000)}"
            begin
              f = File.open(path, "wb")
              r = f.set_encoding_by_bom
              f.close
              r.inspect
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_readpartial_basic() {
    run_test_no_result_check(
        r#"
            r, w = IO.pipe
            w.write("foobar")
            # reads at most maxlen, returning available data.
            raise "1" unless r.read(1) == "f"
            raise "2" unless r.readpartial(1) == "o"
            # ungetc pushback combines with buffered data.
            c = r.getc
            r.ungetc(c)
            raise "3" unless r.readpartial(3) == "oba"
            raise "4" unless r.readpartial(3) == "r"
            # maxlen 0 clears + returns the buffer.
            buf = +"existing"
            raise "5" unless r.readpartial(0, buf).equal?(buf) && buf.empty?
            # into a buffer, then EOF raises (clearing the buffer).
            w.write("hi"); w.close
            out = +""
            raise "6" unless r.readpartial(10, out).equal?(out) && out == "hi"
            begin
              r.readpartial(5, out)
              raise "no eof"
            rescue EOFError
              raise "7" unless out.empty?
            end
            r.close
            "#,
    );
    // negative length ⇒ ArgumentError; closed ⇒ IOError.
    run_test_error(
        r#"
            r, w = IO.pipe
            begin; r.readpartial(-1); ensure; r.close; w.close; end
            "#,
    );
    run_test_error(
        r#"
            r, w = IO.pipe
            r.close; w.close
            r.readpartial(1)
            "#,
    );
    // not opened for reading ⇒ IOError.
    run_test_error(r#"$stdout.readpartial(1)"#);
}

#[test]
fn sys_calls_refuse_a_buffered_stream() {
    // `rb_io_sysread` / `rb_io_sysseek` refuse to work past bytes the
    // buffered path already took from the fd (or that `ungetc` pushed
    // back); `syswrite` only warns about a pending buffered write.
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_sysbuf_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "hello world\nsecond line\nthird\n")
              f = File.open(path)
              f.readline
              begin; f.sysread(5); raise "no sysread error"
              rescue IOError => e
                raise "sysread msg #{e.message}" unless e.message == "sysread for buffered IO"
              end
              begin; f.sysseek(-5, IO::SEEK_CUR); raise "no sysseek error"
              rescue IOError => e
                raise "sysseek msg #{e.message}" unless e.message == "sysseek for buffered IO"
              end
              f.close
              # An exact `IO#read(n)` consumes the fd without reading
              # ahead, so `sysread` right after it is fine.
              g = File.open(path)
              g.read(15)
              raise "sysread after read" unless g.sysread(5) == "ond l"
              g.close
              # `ungetc` alone is enough to make the stream buffered.
              h = File.open(path)
              h.ungetc("a")
              begin; h.sysread(1); raise "no ungetc error"
              rescue IOError
              end
              h.close
              :ok
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn seek_drops_the_pushback() {
    // `rb_io_seek` unreads first: a byte pushed back by `ungetc`
    // belongs to the old position and must not survive the move.
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_seekpb_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "hello")
              io = File.open(path)
              io.ungetc("a")
              io.seek(1, IO::SEEK_SET)
              raise "getc #{io.getc.inspect}" unless io.getc == "e"
              io.close
              :ok
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn each_without_a_block_builds_the_enumerator_first() {
    // CRuby builds the Enumerator before it looks at the stream, so
    // a closed IO answers `each_char` with one and only iterating it
    // raises. The zero limit of `each_line` is checked there too.
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_enum_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "hi\nthere\n")
              io = File.open(path)
              io.close
              %i[each_char each_byte each_codepoint each_line].each do |m|
                raise "#{m} class" unless io.send(m).is_a?(Enumerator)
              end
              begin; io.each_char.to_a; raise "no error"
              rescue IOError => e
                raise "msg" unless e.message == "closed stream"
              end
              begin; io.each_line { |l| }; raise "no block error"
              rescue IOError
              end
              open = File.open(path)
              raise "limit enum" unless open.each_line(0).is_a?(Enumerator)
              begin; open.each_line(0).to_a; raise "no limit error"
              rescue ArgumentError => e
                raise "limit msg #{e.message}" unless e.message == "invalid limit: 0 for each_line"
              end
              begin; open.each_line(0) { |l| }; raise "no limit block error"
              rescue ArgumentError
              end
              open.rewind
              raise "lines" unless open.each_line.to_a == ["hi\n", "there\n"]
              open.rewind
              raise "chars" unless open.each_char.first(2) == ["h", "i"]
              open.close
              :ok
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn set_encoding_takes_the_default_internal() {
    // `rb_io_ext_int_to_encs` with no internal encoding given takes
    // `Encoding.default_internal`; a BINARY `default_external` drops
    // it and leaves the stream tracking `default_external`.
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_enc_#{Process.pid}_#{rand(100000)}"
            de, di = Encoding.default_external, Encoding.default_internal
            begin
              File.write(path, "abc")
              Encoding.default_external = Encoding::ISO_8859_1
              Encoding.default_internal = Encoding::UTF_16BE
              io = File.open(path)
              io.set_encoding(Encoding::UTF_8)
              raise "1arg" unless io.internal_encoding == Encoding::UTF_16BE
              io.set_encoding(Encoding::UTF_8, nil)
              raise "2arg nil" unless io.internal_encoding == Encoding::UTF_16BE
              io.set_encoding(Encoding::UTF_8, Encoding::EUC_JP)
              raise "2arg" unless io.internal_encoding == Encoding::EUC_JP
              # A BINARY external drops the internal entirely.
              io.set_encoding(Encoding::ASCII_8BIT)
              raise "binary" unless io.internal_encoding.nil?
              io.close
              # `set_encoding nil, nil` under a BINARY default_external
              # keeps following it.
              Encoding.default_external = Encoding::ASCII_8BIT
              Encoding.default_internal = Encoding::ISO_8859_2
              t = File.open(path)
              t.set_encoding nil, nil
              raise "nil,nil int" unless t.internal_encoding.nil?
              Encoding.default_external = Encoding::IBM437
              raise "nil,nil ext #{t.external_encoding}" unless t.external_encoding == Encoding::IBM437
              t.close
              :ok
            ensure
              Encoding.default_external = de
              Encoding.default_internal = di
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn an_encoding_name_may_not_contain_a_nul() {
    // CRuby resolves every encoding name through `StringValueCStr`,
    // so an embedded NUL is its own error, not an unknown name.
    run_tests(&[
        r#"("x".dup.force_encoding("null byte") rescue [$!.class, $!.message])"#,
        r#"(Encoding.find("a b") rescue [$!.class, $!.message])"#,
        r#"($stdout.set_encoding("UTF-8", "null byte") rescue [$!.class, $!.message])"#,
        r#"($stdout.set_encoding("null byte", "UTF-8") rescue [$!.class, $!.message])"#,
    ]);
}

#[test]
fn io_read_names_the_negative_offset() {
    run_tests(&[
        r#"(IO.read("/dev/null", nil, -1) rescue [$!.class, $!.message])"#,
        r#"(IO.read("/dev/null", -1) rescue [$!.class, $!.message])"#,
        r#"(File.read("/dev/null", 2, -3) rescue [$!.class, $!.message])"#,
    ]);
}

#[test]
fn ungetc_pushes_bytes_not_escapes() {
    // The pushback is raw bytes: rendering a non-UTF-8 String through
    // `coerce_to_string` would push its `\xHH` *escapes* back. An
    // Integer is built in the stream's external encoding, so
    // `ungetc(130)` on IBM437 is the single byte 130.
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_ungetc_#{Process.pid}_#{rand(100000)}"
            begin
              File.binwrite(path, "\xA4\xA2rest")
              io = File.open(path, "r:euc-jp")
              c = io.getc
              raise "getc #{c.bytes.inspect}" unless c.bytes == [164, 162]
              io.ungetc(c)
              r = io.read(2)
              raise "read #{r.bytes.inspect}" unless r.bytes == [164, 162]
              io.close

              File.write(path, "abcdef")
              u = File.open(path)
              u.set_encoding(Encoding::UTF_8)
              u.ungetc(233)
              c2 = u.getc
              raise "utf8 #{c2.bytes.inspect}" unless c2.bytes == [195, 169]
              u.set_encoding(Encoding::IBM437)
              u.ungetc(130)
              c3 = u.getc
              raise "ibm437 #{c3.bytes.inspect}" unless c3.bytes == [130]
              raise "ibm437 enc" unless c3.encoding == Encoding::IBM437
              u.close

              b = File.open(path)
              b.ungetbyte("xy")
              raise "ungetbyte #{b.read(4).inspect}" unless b.read(4) == "xyab"
              b.close
              :ok
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn read_nonblock_serves_buffered_data_first() {
    // `read_buffered_data`: a non-blocking read serves the pushback
    // and whatever the reader already took from the fd before it
    // would ever report EAGAIN. A zero length clears the buffer.
    run_test_no_result_check(
        r##"
            r, w = IO.pipe
            w.write("foobar")
            c = r.getc          # fills the read buffer with "oobar"
            r.ungetc(c)
            raise "first" unless r.read_nonblock(3) == "foo"
            raise "second" unless r.read_nonblock(3) == "bar"
            r.close; w.close

            r2, w2 = IO.pipe
            w2.write("existing")
            buf = +"existing content"
            res = r2.read_nonblock(0, buf)
            raise "buffer identity" unless res.equal?(buf)
            raise "buffer cleared #{buf.inspect}" unless buf == ""
            raise "rest" unless r2.read_nonblock(8) == "existing"
            r2.close; w2.close
            :ok
            "##,
    );
}

#[test]
fn writability_is_checked_only_with_bytes_to_write() {
    // `io_write` reaches `rb_io_check_writable` only once it has
    // bytes, so a zero-length write to a read-only stream is a no-op;
    // `rb_io_syswrite` checks up front, whatever the length.
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_wr_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "abc")
              ro = File.open(path, "r")
              raise "zero write" unless ro.write("") == 0
              begin; ro.write("x"); raise "no error"
              rescue IOError => e
                raise "write msg" unless e.message == "not opened for writing"
              end
              [->{ ro.syswrite("") }, ->{ ro.syswrite("x") }].each do |t|
                begin; t.call; raise "no syswrite error"
                rescue IOError => e
                  raise "syswrite msg #{e.message}" unless e.message == "not opened for writing"
                end
              end
              ro.close
              :ok
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn binmode_option_and_encoding_specified_twice() {
    // `binmode: true` is the option spelling of the mode string's
    // `b`; an encoding in *both* the mode string and `encoding:` is
    // CRuby's "encoding specified twice".
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_bm_#{Process.pid}_#{rand(100000)}"
            begin
              File.open(path, "w", encoding: Encoding::UTF_32LE, binmode: true) do |f|
                raise "binmode?" unless f.binmode?
                raise "write" unless f.write("hi") == 8
              end
              raise "bytes" unless File.binread(path).bytes == [104, 0, 0, 0, 105, 0, 0, 0]
              File.open(path, "wb", encoding: Encoding::UTF_32LE) do |f|
                raise "binmode? 2" unless f.binmode?
              end
              [
                -> { IO.write(path, "hi", mode: "w:UTF-16LE:UTF-16BE", encoding: Encoding::UTF_32LE) },
                -> { IO.write(path, "hi", mode: "w:UTF-16BE", encoding: Encoding::UTF_32LE) },
              ].each do |t|
                begin; t.call; raise "no twice error"
                rescue ArgumentError => e
                  raise "twice msg #{e.message}" unless e.message == "encoding specified twice"
                end
              end
              # One or the other alone is still fine.
              IO.write(path, "hi", mode: "w:UTF-16BE")
              IO.write(path, "hi", encoding: Encoding::UTF_16BE)
              :ok
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn set_encoding_dash_suppresses_the_internal_encoding() {
    // CRuby's `"-"` internal name means *no* conversion, which is not
    // the same as leaving it out (that takes default_internal).
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_dash_#{Process.pid}_#{rand(100000)}"
            di = Encoding.default_internal
            begin
              File.write(path, "abc")
              Encoding.default_internal = Encoding::UTF_16BE
              io = File.open(path)
              io.set_encoding(Encoding::UTF_8, "-")
              raise "2arg dash #{io.internal_encoding.inspect}" unless io.internal_encoding.nil?
              raise "2arg ext" unless io.external_encoding == Encoding::UTF_8
              io.set_encoding("UTF-8:-")
              raise "colon dash" unless io.internal_encoding.nil?
              io.close
              :ok
            ensure
              Encoding.default_internal = di
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn puts_offers_to_ary_through_the_conversion_protocol() {
    // `rb_check_funcall`, not a method-table probe: an object that
    // implements only `method_missing` still sees the `#to_ary` call
    // before `#to_s` is used.
    run_test_once(
        r##"
            r, w = IO.pipe
            o = Object.new
            def o.method_missing(n, *a); n == :to_ary ? nil : super; end
            def o.respond_to_missing?(n, p = false); n == :to_ary; end
            def o.to_s; "<obj>"; end
            w.puts(o)
            n = Object.new
            def n.to_ary; nil; end
            def n.to_s; "N"; end
            w.puts(n)
            w.close
            res = r.read
            r.close
            res
            "##,
    );
}

#[test]
fn io_sysread_basic() {
    run_test_once(
        r#"
            path = "/tmp/monoruby_io_sysread_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "012345678901234567890123456789\nabcdef")
              f = File.open(path, "r+")
              res = []
              res << f.sysread(15)            # "012345678901234"
              res << f.sysread(5)             # "56789" (position advanced)
              buf = +"ABCDE"
              res << f.sysread(6, buf).equal?(buf)  # true
              res << buf                      # bytes 20..25
              res << f.sysread(0)             # "" immediately
              f.close
              res
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_sysread_eof_and_pipe() {
    // Smaller string from a pipe when fewer bytes are available.
    run_test_once(
        r#"
            r, w = IO.pipe
            w.write("ab")
            out = r.sysread(3)
            r.close; w.close
            out
            "#,
    );
    // EOFError past end of file.
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_sysread_eof_#{Process.pid}_#{rand(100000)}"
            File.write(path, "abc")
            f = File.open(path, "r")
            begin
              f.seek(0, IO::SEEK_END)
              f.sysread(1)
            ensure
              f.close
              File.unlink(path) rescue nil
            end
            "#,
    );
    // Negative length ⇒ ArgumentError.
    run_test_error(
        r#"
            r, w = IO.pipe
            begin
              r.sysread(-1)
            ensure
              r.close; w.close
            end
            "#,
    );
}

#[test]
fn io_sysread_popen_pushback_and_errors() {
    // Popen reader arm: read from a child's stdout (monoruby-only;
    // the popen harness output isn't comparable via run_test). The
    // Ruby code asserts the result itself.
    run_test_no_result_check(
        r#"
            io = IO.popen("printf hello")
            out = io.sysread(5)
            io.close
            raise "popen sysread: #{out.inspect}" unless out == "hello"
            "#,
    );
    // `ungetc` makes the stream buffered, and `sysread` refuses a
    // buffered stream (CRuby's `READ_DATA_BUFFERED` check).
    run_test_no_result_check(
        r##"
            path = "/tmp/monoruby_io_sysread_pb_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "abcdef")
              f = File.open(path, "r")
              c = f.getc          # "a"
              f.ungetc(c)         # push "a" back
              begin
                f.sysread(3)
                raise "no error"
              rescue IOError => e
                raise "pushback sysread: #{e.message}" unless e.message == "sysread for buffered IO"
              end
              f.close
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
    // sysread on a write-only stream ⇒ IOError (not opened for reading).
    run_test_error(
        r#"
            path = "/tmp/monoruby_io_sysread_wo_#{Process.pid}_#{rand(100000)}"
            begin
              f = File.open(path, "w")
              begin
                f.sysread(1)
              ensure
                f.close
              end
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
    // sysread on $stdout ⇒ IOError (not opened for reading).
    run_test_error(r#"$stdout.sysread(1)"#);
    // sysread on a closed stream ⇒ IOError.
    run_test_error(
        r#"
            r, w = IO.pipe
            r.close; w.close
            r.sysread(1)
            "#,
    );
}

#[test]
fn io_read_write_nonblock() {
    run_test_no_result_check(
        r#"
            r, w = IO.pipe
            res = []
            # No data: exception: false ⇒ :wait_readable.
            res << r.read_nonblock(5, exception: false)
            # No data: default ⇒ IO::WaitReadable (is_a? Errno::EAGAIN).
            begin
              r.read_nonblock(5)
            rescue IO::WaitReadable => e
              res << [:rescued, e.is_a?(Errno::EAGAIN)]
            end
            # write_nonblock returns bytes written; read sees them.
            res << w.write_nonblock("hello")
            res << r.read_nonblock(4)          # "hell"
            res << r.read_nonblock(10)         # "o"
            res << r.read_nonblock(0)          # "" immediately
            w.close
            begin
              r.read_nonblock(10)
            rescue EOFError
              res << :eof
            end
            r.close
            raise "unexpected: #{res.inspect}" unless res == [:wait_readable, [:rescued, true], 5, "hell", "o", "", :eof]
            "#,
    );
}

#[test]
fn io_read_write_nonblock_buffer_pushback_full() {
    // read_nonblock with an output buffer (data + maxlen 0 + EOF arms),
    // ungetc pushback, write_nonblock to_s coercion, and the
    // would-block paths on a saturated pipe.
    run_test_no_result_check(
        r#"
            r, w = IO.pipe
            w.write("foobar")
            buf = +"xxxx"
            r.read_nonblock(3, buf)                 # fills buf with "foo"
            raise "buf #{buf.inspect}" unless buf == "foo" && r.read_nonblock(3, buf).equal?(buf) && buf == "bar"
            # maxlen 0 with buffer returns the buffer untouched.
            raise "zero" unless r.read_nonblock(0, buf).equal?(buf)
            # ungetc pushback drained by read_nonblock.
            w.write("Z")
            c = r.read_nonblock(1)                   # "Z"
            r.ungetc(c)
            raise "pushback" unless r.read_nonblock(5) == "Z"
            w.close
            # EOF with a buffer clears it then returns nil (exception: false).
            raise "eofbuf" unless r.read_nonblock(5, buf, exception: false).nil? && buf.empty?
            r.close
            "#,
    );
    // write_nonblock #to_s-coerces a non-String, and the saturated
    // pipe yields :wait_writable / IO::WaitWritable.
    run_test_no_result_check(
        r#"
            r, w = IO.pipe
            n = w.write_nonblock(12345)             # to_s ⇒ "12345"
            raise "to_s #{n}" unless n == 5
            blocked = false
            10000.times do
              break (blocked = true) if w.write_nonblock("a" * 10000, exception: false) == :wait_writable
            end
            raise "no block" unless blocked
            ok = false
            begin
              loop { w.write_nonblock("a" * 10000) }
            rescue IO::WaitWritable => e
              ok = e.is_a?(Errno::EAGAIN)
            end
            raise "no wait-writable raise" unless ok
            r.close; w.close
            "#,
    );
    // read_nonblock on a regular File exercises the seek-sync path.
    run_test_no_result_check(
        r#"
            path = "/tmp/monoruby_io_rnb_file_#{Process.pid}_#{rand(100000)}"
            begin
              File.write(path, "abcdef")
              f = File.open(path, "r")
              f.read(2)                              # buffered read
              raise "file rnb" unless f.read_nonblock(2) == "cd"
              f.close
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
    // write_nonblock / read_nonblock on closed streams ⇒ IOError.
    run_test_error(
        r#"
            r, w = IO.pipe
            r.close; w.close
            w.write_nonblock("x")
            "#,
    );
}

#[test]
fn io_nonblock_error_arms() {
    // read_nonblock on a closed stream ⇒ IOError.
    run_test_error(
        r#"
            r, w = IO.pipe
            r.close; w.close
            r.read_nonblock(1)
            "#,
    );
    // read_nonblock on a non-readable stream ($stdout) ⇒ IOError.
    run_test_error(r#"$stdout.read_nonblock(1)"#);
    // write_nonblock on a non-writable stream (pipe read end) ⇒ IOError.
    run_test_error(
        r#"
            r, w = IO.pipe
            begin
              r.write_nonblock("x")
            ensure
              r.close; w.close
            end
            "#,
    );
    // write_nonblock to a pipe whose read end is closed ⇒ Errno::EPIPE
    // (the hard-error arm; SIGPIPE is ignored by the runtime).
    run_test_error(
        r#"
            r, w = IO.pipe
            r.close
            begin
              w.write_nonblock("x")
            ensure
              w.close
            end
            "#,
    );
}

#[test]
fn io_read_nonblock_negative_and_eof() {
    // Negative length ⇒ ArgumentError.
    run_test_error(
        r#"
            r, w = IO.pipe
            begin
              r.read_nonblock(-1)
            ensure
              r.close; w.close
            end
            "#,
    );
    // EOF with exception: false ⇒ nil.
    run_test_no_result_check(
        r#"
            r, w = IO.pipe
            w.write("ab"); w.close
            r.read_nonblock(5)                 # "ab"
            v = r.read_nonblock(5, exception: false)
            r.close
            raise "expected nil, got #{v.inspect}" unless v.nil?
            "#,
    );
}

#[test]
fn io_nonblock_exception_kw_validation() {
    // `exception:` accepts only literal true/false — validated before
    // any IO, so it wins over EOF/closed-stream conditions.
    run_test_error(r#"r, w = IO.pipe; r.read_nonblock(4, exception: 0)"#);
    run_test_error(r#"r, w = IO.pipe; r.read_nonblock(4, exception: nil)"#);
    run_test_error(r#"r, w = IO.pipe; w.write_nonblock("x", exception: "false")"#);
}

#[test]
fn io_pipe_close_on_exec_default() {
    // CRuby marks pipe fds CLOEXEC; `close_on_exec=` can clear it.
    run_test_once(
        r#"
            r, w = IO.pipe
            a = [r.close_on_exec?, w.close_on_exec?]
            w.close_on_exec = false
            a << w.close_on_exec?
            r.close; w.close
            a
            "#,
    );
}

#[test]
fn io_close_is_idempotent() {
    // CRuby: closing an already-closed stream is a no-op (no IOError).
    run_test_once(
        r#"
            r, w = IO.pipe
            w.close
            w.close
            r.close
            r.close
            "ok"
            "#,
    );
}

#[test]
fn io_select_reports_buffered_read_data() {
    // CRuby: an IO whose userspace read buffer holds unread bytes is
    // immediately ready in IO.select, even when the kernel fd is
    // drained (rb_io_read_pending). The expect library's
    // select-then-getc loop hangs forever without this — getc
    // buffers the whole pipe payload on the first call, and every
    // later select waits on an empty fd.
    run_test_once(
        r#"
            require "expect"
            res = []
            r, w = IO.pipe
            w << "prompt> hello"
            r.getc                       # slurps the payload into the buffer
            sel = IO.select([r], nil, nil, 0)
            res << sel.class.to_s
            res << (sel && sel[0][0].equal?(r))
            # the actual ruby/spec expect scenario, end to end
            r2, w2 = IO.pipe
            w2 << "prompt> hello"
            res << r2.expect(/[pf]rompt>/)
            # threaded variant exercises the scheduler wait path
            r3, w3 = IO.pipe
            w3 << "prompt> hello"
            t = Thread.new { sleep }
            res << r3.expect("prompt>")
            t.kill; t.join
            [r, w, r2, w2, r3, w3].each(&:close)
            res
            "#,
    );
}

#[test]
fn io_select_immediate_timeout_pipe() {
    // A freshly-created pipe with no data buffered should report no
    // ready descriptors when polled with a zero-second timeout.
    run_test_once(
        r#"
            r, w = IO.pipe
            begin
              IO.select([r], nil, nil, 0)
            ensure
              r.close
              w.close
            end
            "#,
    );
}

#[test]
fn io_select_returns_writable_pipe() {
    // The write end of a freshly-created pipe is always immediately
    // writable.
    run_test_once(
        r#"
            r, w = IO.pipe
            begin
              writers = IO.select(nil, [w], nil, 0)
              writers && writers[1].include?(w)
            ensure
              r.close
              w.close
            end
            "#,
    );
}

#[test]
fn io_set_encoding_returns_self() {
    run_test(
        r#"
            f = File.open("Cargo.toml")
            begin
              [f.set_encoding("ASCII-8BIT").equal?(f),
               f.set_encoding("UTF-8", "UTF-8").equal?(f)]
            ensure
              f.close
            end
            "#,
    );
}

// ----- error patterns --------------------------------------------------

#[test]
fn io_try_convert_to_io_returns_non_io_raises() {
    // If the object responds to #to_io but the call yields a non-IO,
    // CRuby raises TypeError. monoruby matches.
    run_test_error(
        r#"
            klass = Class.new do
              def to_io; "not an IO"; end
            end
            IO.try_convert(klass.new)
            "#,
    );
}

#[test]
fn io_class_read_missing_path_raises() {
    run_test_error(r#"IO.read("monoruby_no_such_file_xyz_qq")"#);
}

#[test]
fn io_class_binread_negative_length_raises() {
    run_test_error(r#"IO.binread("Cargo.toml", -1)"#);
}

#[test]
fn io_class_read_length_offset_encoding() {
    run_test(
        r#"
            File.write("/tmp/mr_cr.txt", "1234567890")
            r = []
            r << IO.read("/tmp/mr_cr.txt")
            r << IO.read("/tmp/mr_cr.txt", 5)
            r << IO.read("/tmp/mr_cr.txt", 5, 3)
            r << IO.read("/tmp/mr_cr.txt", 5).encoding.name
            r << IO.read("/tmp/mr_cr.txt", 0)
            r << IO.read("/tmp/mr_cr.txt", 0).encoding.name
            r << IO.read("/tmp/mr_cr.txt", 1, 100)
            r << IO.read("/tmp/mr_cr.txt", nil, 5)
            r << IO.read("/tmp/mr_cr.txt", mode: "r")
            r << IO.read("/tmp/mr_cr.txt", encoding: Encoding::ISO_8859_1).encoding.name
            r << IO.read("/tmp/mr_cr.txt", external_encoding: "EUC-JP").encoding.name
            r << IO.read("/tmp/mr_cr.txt", nil, 0,
                         open_args: [{ encoding: Encoding::US_ASCII }]).encoding.name
            r << IO.read("/tmp/mr_cr.txt", mode: "w",
                         open_args: ["r", encoding: "UTF-8"]).encoding.name
            File.unlink("/tmp/mr_cr.txt")
            r
            "#,
    );
    run_test_error(r#"File.write("/tmp/mr_cr2.txt","x"); IO.read("/tmp/mr_cr2.txt", mode: "w")"#);
    run_test_error(
        r#"File.write("/tmp/mr_cr3.txt","x"); IO.read("/tmp/mr_cr3.txt", 1, 0, mode: "a")"#,
    );
    run_test_error(r#"IO.read("Cargo.toml", -1)"#);
    run_test_error(r#"IO.read("Cargo.toml", 0, -1)"#);
    run_test_error(r#"IO.read(nil)"#);
}

#[test]
fn io_class_read_mode_and_transcode_paths() {
    run_test(
        r#"
            File.write("/tmp/mr_cr4.txt", "abcdef")
            r = []
            # :mode string carrying an encoding suffix
            s = IO.read("/tmp/mr_cr4.txt", mode: "r:iso-8859-1")
            r << [s, s.encoding.name]
            # explicit external + internal via options -> transcoded
            t = IO.read("/tmp/mr_cr4.txt", external_encoding: "utf-8",
                        internal_encoding: "utf-16le")
            r << [t.encoding.name, t.bytes]
            # mode encoding suffix with both ext:int
            u = IO.read("/tmp/mr_cr4.txt", mode: "r:utf-8:utf-16le")
            r << [u.encoding.name, u.bytes]
            # :open_args hash carrying a mode that itself has a suffix
            v = IO.read("/tmp/mr_cr4.txt", open_args: [{ mode: "r:euc-jp" }])
            r << v.encoding.name
            # offset past data with no length -> empty string
            w = IO.read("/tmp/mr_cr4.txt", nil, 100)
            r << w
            File.unlink("/tmp/mr_cr4.txt")
            r
            "#,
    );
    // ENOENT path (open failure map_err).
    run_test_error(r#"IO.read("/tmp/mr_no_such_dir_zzz/missing.txt", 4)"#);
}

#[test]
fn io_class_read_misc_arg_forms() {
    run_test(
        r#"
            File.write("/tmp/mr_cr5.txt", "abcdef")
            r = []
            # integer :mode (File::RDONLY) -> not a String, mode stays "r"
            r << IO.read("/tmp/mr_cr5.txt", mode: File::RDONLY)
            # options Hash at the 3rd positional slot (length nil, no offset)
            r << IO.read("/tmp/mr_cr5.txt", nil, mode: "r")
            # empty options Hash with a length
            r << IO.read("/tmp/mr_cr5.txt", 3, **{})
            # internal == external -> no transcode, tagged that encoding
            s = IO.read("/tmp/mr_cr5.txt", mode: "r:utf-8:utf-8")
            r << [s, s.encoding.name]
            # path object that responds to #to_path
            klass = Class.new { def initialize(p); @p = p; end; def to_path; @p; end }
            r << IO.read(klass.new("/tmp/mr_cr5.txt"))
            File.unlink("/tmp/mr_cr5.txt")
            r
            "#,
    );
}

#[test]
fn io_open_invalid_fd_raises() {
    run_test_error(r#"IO.open(-1)"#);
    run_test_error(r#"IO.open(99999)"#);
}

#[test]
fn io_advise_with_non_symbol_raises() {
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            begin
              f.advise("normal")
            ensure
              f.close
            end
            "#,
    );
}

#[test]
fn io_select_read_array_must_contain_io() {
    run_test_error(r#"IO.select(["not an io"], nil, nil, 0)"#);
}

#[test]
fn io_pos_on_closed_raises() {
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            f.close
            f.pos
            "#,
    );
}

#[test]
fn io_syswrite_on_closed_raises() {
    run_test_error(
        r#"
            f = File.open("/tmp/monoruby_syswr_closed_#{Process.pid}", "w")
            path = "/tmp/monoruby_syswr_closed_#{Process.pid}"
            f.close
            begin
              f.syswrite("hello")
            ensure
              File.unlink(path) rescue nil
            end
            "#,
    );
}

#[test]
fn io_gets_on_closed_raises() {
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            f.close
            f.gets
            "#,
    );
}

#[test]
fn io_path_to_path() {
    run_test(r#"File.open("Cargo.toml") { |f| f.path }"#);
    run_test(r#"File.open("Cargo.toml") { |f| f.to_path }"#);
    run_test(r#"$stdin.path"#);
    run_test(r#"$stdout.path"#);
    run_test(r#"$stderr.path"#);
    run_test(r#"r, w = IO.pipe; v = [r.path, w.path]; r.close; w.close; v"#);
    run_test(
        r#"File.open("Cargo.toml") { |f| IO.new(f.fileno, path: "X", autoclose: false).path }"#,
    );
    run_test(r#"File.open("Cargo.toml") { |f| IO.new(f.fileno, autoclose: false).path }"#);
}

#[test]
fn io_fsync_fdatasync() {
    run_test_once(
        r#"
            path = "/tmp/mr_fsync_test.txt"
            r = File.open(path, "w") { |f| f.write("payload"); [f.fsync, f.fdatasync] }
            File.unlink(path)
            r
            "#,
    );
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            f.close
            f.fsync
            "#,
    );
}

#[test]
fn io_close_on_exec() {
    run_test(
        r#"
            File.open("Cargo.toml") do |f|
              before = f.close_on_exec?
              f.close_on_exec = false
              a = f.close_on_exec?
              f.close_on_exec = true
              b = f.close_on_exec?
              f.close_on_exec = nil
              [before, a, b, f.close_on_exec?]
            end
            "#,
    );
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            f.close
            f.close_on_exec?
            "#,
    );
}

#[test]
/// On a file of its own, not `Cargo.toml`: CRuby's pushback has to fit
/// in the room its 8 KiB read buffer has left, and once the manifest
/// outgrew the buffer, pushing three bytes back after one read was
/// "ungetbyte failed" there.
fn io_ungetbyte() {
    run_test(
        r#"
            require "tempfile"
            t = Tempfile.new("mrb_ungetbyte")
            File.write(t.path, "package\n")
            File.open(t.path) do |f|
              f.getbyte
              r = f.ungetbyte("cat")
              [r, f.getbyte, f.getbyte, f.getbyte, f.getbyte]
            end
            "#,
    );
    run_test(
        r#"
            require "tempfile"
            t = Tempfile.new("mrb_ungetbyte")
            File.write(t.path, "package\n")
            File.open(t.path) do |f|
              [f.ungetbyte(nil), f.ungetbyte(4095), f.getbyte,
               f.ungetbyte(0x4f7574206f6620636861722072616e67ff), f.getbyte]
            end
            "#,
    );
}

#[test]
fn io_ungetc() {
    run_test(
        r#"
            File.open("Cargo.toml") do |f|
              c = f.getc
              r = f.ungetc(c)
              p = f.pos
              [r, p, f.getc, f.eof?]
            end
            "#,
    );
    run_test(
        r#"
            File.open("Cargo.toml") do |f|
              f.read
              f.ungetc(100)
              [f.eof?, f.getc]
            end
            "#,
    );
    run_test(r#"File.open("Cargo.toml") { |f| f.ungetc(100) }"#);
}

#[test]
fn io_ungetc_errors() {
    run_test_error(r#"$stdout.ungetc(100)"#);
    run_test_error(r#"$stdout.ungetbyte(42)"#);
    run_test_error(r#"File.open("Cargo.toml") { |f| f.getc; f.ungetc(nil) }"#);
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            f.close
            f.ungetc(100)
            "#,
    );
}

#[test]
fn io_lineno_autoincrement() {
    run_test(
        r#"
            File.open("Cargo.toml") do |f|
              a = f.lineno
              f.gets; f.gets
              b = f.lineno
              line = f.gets
              [a, b, f.lineno, $. , $_ == line, f.readline ? f.lineno : nil]
            end
            "#,
    );
    run_test(
        r#"
            File.open("Cargo.toml") do |f|
              f.gets; f.gets
              n = f.lineno
              f.rewind
              [n, f.lineno, f.gets.nil?]
            end
            "#,
    );
    run_test_error(r#"File.open("Cargo.toml") { |f| f.lineno = 4294967296 }"#);
}

#[test]
fn io_directional_mode_errors() {
    // Read ops on a write-only stream raise IOError.
    run_test_error(r#"File.open("/tmp/mr_mode_w.txt", "w") { |f| f.read }"#);
    run_test_error(r#"File.open("/tmp/mr_mode_w.txt", "w") { |f| f.gets }"#);
    run_test_error(r#"File.open("/tmp/mr_mode_w.txt", "w") { |f| f.lineno }"#);
    run_test_error(r#"File.open("/tmp/mr_mode_w.txt", "w") { |f| f.lineno = 1 }"#);
    run_test_error(r#"File.open("/tmp/mr_mode_w.txt", "w") { |f| f.ungetc(65) }"#);
    // Write op on a read-only stream raises IOError.
    run_test_error(r#"File.open("Cargo.toml", "r") { |f| f.write("x") }"#);
    // Read/write modes still work both ways.
    run_test(
        r#"
            path = "/tmp/mr_mode_rw.txt"
            r = File.open(path, "w+") { |f| f.write("hello"); f.rewind; f.read }
            File.unlink(path)
            r
            "#,
    );
}

#[test]
fn io_directional_mode_errors_streams() {
    // ensure_readable: closed stream -> "closed stream".
    run_test_error(
        r#"
            f = File.open("Cargo.toml")
            f.close
            f.lineno
            "#,
    );
    // is_readable Stdout arm + ensure_readable "not opened for reading".
    run_test_error(r#"$stdout.lineno"#);
    run_test_error(r#"$stderr.lineno"#);
    // ensure_writable Stdin arm -> "not opened for writing".
    run_test_error(r#"$stdin.write("x")"#);
    // fd_rw_mode through IO.pipe: read end is RO, write end is WO.
    run_test_error(r#"r, w = IO.pipe; begin; w.gets; ensure; r.close; w.close; end"#);
    run_test_error(r#"r, w = IO.pipe; begin; r.write("x"); ensure; r.close; w.close; end"#);
    // is_readable / is_writable Popen arms.
    run_test_error(r#"IO.popen("cat", "w") { |p| p.gets }"#);
    run_test_error(r#"IO.popen("cat", "r") { |p| p.write("x") }"#);
}

#[test]
fn io_posix_open_constants() {
    // POSIX open(2) flags resolve and are integers — File/IO mode
    // forms (and StringIO#reopen) depend on these being defined.
    run_test(
        r##"
            [IO::RDONLY, IO::WRONLY, IO::RDWR,
             IO::APPEND, IO::CREAT, IO::EXCL, IO::TRUNC,
             IO::NOCTTY, IO::NONBLOCK, IO::SYNC].map { |c| c.is_a?(Integer) }.uniq
            "##,
    );
}

#[test]
fn stringio_open_class_method() {
    run_test_with_prelude(
        r##"
            res = []
            ret = StringIO.open("hello") { |io| io.read }
            res << ret
            # Block-less form: returns a StringIO; caller must close.
            io = StringIO.open("world", "r")
            res << io.read
            io.close
            # Ensure-close even on raise.
            begin
              StringIO.open("x") { |io| raise "stop" }
            rescue
            end
            res
            "##,
        r##"require "stringio""##,
    );
}

#[test]
fn stringio_reopen() {
    run_test_with_prelude(
        r##"
            res = []
            a = StringIO.new("orig")
            a.read(2)
            # String form resets the backing string + position.
            a.reopen("fresh")
            res << [a.pos, a.read]
            # StringIO form copies content from another StringIO.
            b = StringIO.new("other")
            a.reopen(b)
            res << [a.pos, a.read]
            res
            "##,
        r##"require "stringio""##,
    );
}

#[test]
fn stringio_sysread_and_nonblock() {
    run_test_with_prelude(
        r##"
            res = []
            io = StringIO.new("abcdef")
            res << io.sysread(3)
            res << io.read_nonblock(2)
            res << io.write_nonblock("X")
            # write_nonblock returns the byte count (CRuby).
            # negative length must raise ArgumentError on both.
            begin; io.sysread(-1); rescue ArgumentError => e; res << :sys_neg_arg; end
            begin; io.read_nonblock(-1); rescue ArgumentError => e; res << :rnb_neg_arg; end
            # EOFError when reading past end of file.
            r = StringIO.new("")
            begin; r.sysread(1); rescue EOFError; res << :sys_eof; end
            begin; r.read_nonblock(1); rescue EOFError; res << :rnb_eof; end
            # exception: false at EOF -> nil instead of raising.
            res << r.read_nonblock(1, exception: false)
            res
            "##,
        r##"require "stringio""##,
    );
}

#[test]
fn stringio_external_internal_encoding() {
    run_test_with_prelude(
        r##"
            io = StringIO.new("hi")
            [io.external_encoding == io.string.encoding, io.internal_encoding]
            "##,
        r##"require "stringio""##,
    );
}

#[test]
fn io_wait_readable_writable() {
    run_test_once(
        r#"
            require "io/wait"
            r, w = IO.pipe
            res = []
            res << r.wait_readable(0)          # no data yet -> nil
            w.write "x"
            res << (r.wait_readable(1) == r)
            res << (w.wait_writable(1) == w)
            res << (r.wait(1, :read) == r)
            res << (r.read(0))                 # length 0 never blocks
            res << (r.read(1))
            r.close
            w.close
            res
            "#,
    );
}

/// In a non-blocking fiber with a scheduler installed, `IO#wait*`
/// asks the scheduler's `io_wait(io, events, timeout)` instead of
/// polling (the fiber scheduler protocol); a blocking fiber polls.
#[test]
fn io_wait_asks_the_fiber_scheduler() {
    run_test_once(
        r#"
            require "io/wait"
            class Sched
              attr_reader :events
              def initialize = @events = []
              def block(*) = Fiber.yield
              def unblock(*) = nil
              def kernel_sleep(*) = Fiber.yield
              def close = nil
              def io_wait(io, events, timeout)
                @events << [events, timeout]
                Fiber.yield
                @answer
              end
              attr_writer :answer
            end
            r, w = IO.pipe
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            fibers = []
            fibers << Fiber.new(blocking: false) { res << r.wait_readable.equal?(r) }
            fibers << Fiber.new(blocking: false) { res << w.wait_writable(1).equal?(w) }
            fibers << Fiber.new(blocking: false) { res << r.wait(:read, 2).equal?(r) }
            fibers << Fiber.new(blocking: false) { res << r.wait(IO::READABLE | IO::WRITABLE, 3).inspect }
            fibers << Fiber.new(blocking: true) { res << r.wait_readable(0).inspect }
            fibers << Fiber.new(blocking: false) { res << r.wait_priority(4).inspect }
            fibers << Fiber.new(blocking: false) { res << r.wait.equal?(r) }
            fibers.each(&:resume)
            sched.answer = IO::READABLE
            fibers.each { |f| f.resume while f.alive? }
            # A truthy answer that is not a mask is RB_NUM2INT's TypeError.
            sched.answer = true
            g = Fiber.new(blocking: false) { res << (begin; w.wait_writable; rescue TypeError => e; e.message; end) }
            g.resume
            g.resume while g.alive?
            # A falsy answer is a timeout: nil.
            sched.answer = nil
            h = Fiber.new(blocking: false) { res << r.wait_readable.inspect << r.wait(:read).inspect }
            h.resume
            h.resume while h.alive?
            Fiber.set_scheduler(nil)
            r.close
            w.close
            [sched.events, res]
            "#,
    );
}

/// A write that would block in a non-blocking fiber waits through the
/// scheduler's `io_wait` (IO::WRITABLE, no timeout) and completes
/// once resumed; a scheduler answering false is IO::TimeoutError.
#[test]
fn io_write_waits_through_the_fiber_scheduler() {
    run_test_once(
        r#"
            require "io/nonblock"
            class Sched
              attr_reader :events
              attr_accessor :answer
              def initialize = (@events = []; @answer = true)
              def block(*) = Fiber.yield
              def unblock(*) = nil
              def kernel_sleep(*) = Fiber.yield
              def close = nil
              def io_wait(io, events, timeout)
                @events << [io.fileno == $w.fileno, events, timeout]
                Fiber.yield
                @answer
              end
            end
            r, $w = IO.pipe
            $w.nonblock = true
            nil until $w.write_nonblock("x" * 65536, exception: false) == :wait_writable
            sched = Sched.new
            Fiber.set_scheduler(sched)
            res = []
            f = Fiber.new(blocking: false) { res << $w.write("y") }
            f.resume
            res << sched.events.dup << f.alive?
            nil until r.read_nonblock(65536, exception: false) == :wait_readable
            f.resume while f.alive?
            nil until $w.write_nonblock("x" * 65536, exception: false) == :wait_writable
            sched.answer = false
            g = Fiber.new(blocking: false) { $w.write("z") }
            g.resume
            res << (begin; g.resume; rescue IO::TimeoutError => e; e.class; end)
            Fiber.set_scheduler(nil)
            r.close
            $w.close
            res
            "#,
    );
}

#[test]
fn io_puts_to_ary_protocol() {
    // A non-String object is offered #to_ary first; an empty Array
    // writes nothing (only the argument-less call writes "\n").
    run_test_once(
        r##"
            r, w = IO.pipe
            w.puts([])
            w.puts
            o = Object.new
            def o.to_ary; ["x", [1, [2]]]; end
            w.puts(o)
            n = Object.new
            def n.to_s; "S"; end
            w.puts(n)
            w.close
            r.read
            "##,
    );
}

#[test]
fn io_print_field_and_record_separators() {
    run_test_once(
        r##"
            r, w = IO.pipe
            begin
              $, = "-"
              $\ = "!"
              w.print("a", "b")
              $, = nil
              $\ = nil
              o = Object.new
              def o.to_s; "OBJ"; end
              w.print(o)
            ensure
              $, = nil
              $\ = nil
            end
            w.close
            r.read
            "##,
    );
}

#[test]
fn io_class_write_options() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_iowrite_#{Process.pid}_#{rand(100000)}"
            r = []
            begin
              r << IO.write(path, "hello")
              # An offset suppresses truncation.
              r << IO.write(path, "AB", 1)
              r << File.read(path)
              r << IO.binwrite(path, "zz", 3)
              r << File.read(path)
              r << (begin; IO.write(path, "hi", mode: "r"); rescue IOError => e; e.message; end)
              r << IO.write(path, "hi", 2, mode: "r", open_args: ["w"])
              r << File.read(path).bytes
              r << (begin; IO.write(path, "hi", open_args: [{binmode: true}]); rescue IOError => e; e.message; end)
              r << IO.write(path, "x", flags: File::CREAT | File::WRONLY | File::TRUNC)
              r << IO.write(path, 123, mode: "a")
              r << File.read(path)
            ensure
              File.unlink(path) rescue nil
            end
            r
            "##,
    );
}

#[test]
fn io_write_closed_pipe_epipe() {
    // SIGPIPE is ignored at startup; a write to a closed pipe
    // surfaces Errno::EPIPE instead of killing the process.
    run_test_once(
        r##"
            r, w = IO.pipe
            r.close
            begin
              w.write("x")
              :no_error
            rescue Errno::EPIPE => e
              e.class.to_s
            end
            "##,
    );
}

#[test]
fn io_fcntl_and_nonblock_stub() {
    run_test_once(
        r##"
            require 'fcntl'
            require 'io/nonblock'
            res = []
            File.open("/tmp") { |f| res << (f.fcntl(Fcntl::F_GETFD) >= 0) }
            r, w = IO.pipe
            r.nonblock = false
            res << r.nonblock?
            r.nonblock(true) { res << r.nonblock? }
            res << r.nonblock?
            f = File.open("/tmp"); f.close
            res << (begin; f.fcntl(Fcntl::F_GETFL); rescue IOError => e; e.message; end)
            res
            "##,
    );
}

#[test]
fn io_puts_to_ary_edge_cases() {
    // #to_ary returning a non-Array non-nil is the conversion
    // TypeError; nil falls back to #to_s; a self-referencing Array
    // renders as "[...]".
    run_test_once(
        r##"
            r, w = IO.pipe
            bad = Object.new
            def bad.to_ary; 42; end
            a = begin; w.puts(bad); rescue TypeError => e; e.message; end
            nilly = Object.new
            def nilly.to_ary; nil; end
            def nilly.to_s; "N"; end
            w.puts(nilly)
            circ = ["a"]; circ << circ
            w.puts(circ)
            w.close
            [a, r.read]
            "##,
    );
}

#[test]
fn io_fcntl_error_paths() {
    // An invalid fcntl command surfaces the OS Errno; an explicit
    // nil arg is treated as 0.
    run_test_once(
        r##"
            require 'fcntl'
            File.open("/tmp") do |f|
              a = begin; f.fcntl(-1); rescue SystemCallError => e; e.class.to_s; end
              [a, f.fcntl(Fcntl::F_GETFD, nil) >= 0]
            end
            "##,
    );
}

#[test]
fn io_print_writes_nil_lastline_with_rs() {
    // Argument-less print with a nil $_ still writes $\ (via
    // Kernel#print delegating the explicit lastline down).
    run_test_once(
        r##"
            r, w = IO.pipe
            begin
              $\ = "!"
              w.print
            ensure
              $\ = nil
            end
            w.close
            r.read
            "##,
    );
}

#[test]
fn io_encoding_plumbing() {
    // set_encoding #to_str coercion + 3-arg rejection; read-write
    // modes report a nil external encoding until one is set.
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_ioenc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "abc")
            r = []
            File.open(path) do |f|
              o = Object.new
              def o.to_str; "utf-8"; end
              i = Object.new
              def i.to_str; "iso-8859-1"; end
              f.set_encoding(o, i)
              r << [f.external_encoding.name, f.internal_encoding.name]
              r << (begin; f.set_encoding("a", "b", "c"); rescue ArgumentError => e; e.message; end)
            end
            File.open(path, "r+") { |f| r << [f.external_encoding, f.internal_encoding] }
            File.open(path, "w+") { |f| r << f.external_encoding }
            File.open(path, "a+") { |f| r << f.external_encoding }
            File.open(path, "r+") { |f| f.set_encoding(nil, nil); r << f.external_encoding }
            File.unlink(path)
            r
            "##,
    );
}

#[test]
fn io_read_bom_modes() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_iobom_#{Process.pid}_#{rand(100000)}"
            r = []
            File.binwrite(path, "\xEF\xBB\xBFdata")
            r << IO.read(path, mode: "rb:BOM|utf-8")
            File.binwrite(path, "\xFF\xFEd\x00")
            r << IO.read(path, mode: "rb:BOM|utf-16le").bytes
            File.binwrite(path, "\xFE\xFF\x00d")
            r << IO.read(path, mode: "rb:BOM|utf-16be").bytes
            File.binwrite(path, "\xFF\xFE\x00\x00d\x00\x00\x00")
            r << IO.read(path, mode: "rb:BOM|utf-32le").bytes
            File.binwrite(path, "\x00\x00\xFE\xFF\x00\x00\x00d")
            r << IO.read(path, mode: "rb:BOM|utf-32be").bytes
            File.binwrite(path, "plain")
            r << IO.read(path, mode: "rb:BOM|utf-8")
            # File.open form consumes the BOM through the stream.
            File.binwrite(path, "\xEF\xBB\xBFxy")
            File.open(path, "rb:BOM|utf-8") { |f| r << f.read }
            File.binwrite(path, "\xFF\xFEd\x00")
            File.open(path, "rb:BOM|utf-16le") { |f| r << f.read.bytes }
            File.binwrite(path, "\xFE\xFF\x00d")
            File.open(path, "rb:BOM|utf-16be") { |f| r << f.read.bytes }
            File.binwrite(path, "\xFF\xFE\x00\x00d\x00\x00\x00")
            File.open(path, "rb:BOM|utf-32le") { |f| r << f.read.bytes }
            File.binwrite(path, "\x00\x00\xFE\xFF\x00\x00\x00d")
            File.open(path, "rb:BOM|utf-32be") { |f| r << f.read.bytes }
            File.binwrite(path, "nobom")
            File.open(path, "rb:BOM|utf-8") { |f| r << f.read }
            File.unlink(path)
            r
            "##,
    );
}

#[test]
fn io_write_external_encoding_transcode() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_iowt_#{Process.pid}_#{rand(100000)}"
            r = []
            File.open(path, "w", external_encoding: Encoding::UTF_16BE) { |f| r << f.write("hi") }
            r << File.binread(path).bytes
            File.open(path, "w:iso-8859-1") { |f| f.write("h\u00e9") }
            r << File.binread(path).bytes
            File.open(path, "w", external_encoding: Encoding::UTF_16BE) do |f|
              r << (begin; f.write("\xC3\xA9".b); rescue Encoding::UndefinedConversionError => e; e.class.to_s; end)
            end
            File.unlink(path)
            r
            "##,
    );
}

#[test]
fn io_readlines_default_internal() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_iodi_#{Process.pid}_#{rand(100000)}"
            File.write(path, "line\n")
            was = Encoding.default_internal
            begin
              Encoding.default_internal = Encoding::ISO_8859_1
              r = IO.readlines(path).first.encoding.name
            ensure
              Encoding.default_internal = was
            end
            File.unlink(path)
            r
            "##,
    );
}

/// monoruby buffers IO itself (see `value/rvalue/io/buf.rs`), so the
/// points at which bytes actually reach the fd are observable. Each
/// case is compared against CRuby by the harness.
#[test]
fn io_write_buffering_points() {
    // A buffered write is invisible until the buffer is flushed,
    // and `#flush` / `#close` both push it out.
    run_test_once(
        r##"
            path = "/tmp/mr_buf_points.txt"
            res = []
            f = File.open(path, "w")
            f.write("abc")
            res << File.size?(path)     # nil: still buffered
            f.flush
            res << File.size?(path)     # 3
            f.write("de")
            f.close
            res << File.size?(path)     # 5: close flushes
            res << File.read(path)
            File.unlink(path)
            res
            "##,
    );
    // `sync = true` writes through; `#sync` round-trips.
    run_test_once(
        r##"
            path = "/tmp/mr_buf_sync.txt"
            res = []
            f = File.open(path, "w")
            res << f.sync
            f.sync = true
            res << f.sync
            f.write("xyz")
            res << File.size?(path)     # 3: written through
            f.sync = false
            res << f.sync
            f.write("pq")
            res << File.size?(path)     # still 3
            f.close
            res << File.size?(path)
            File.unlink(path)
            res
            "##,
    );
    // A read through the same descriptor sees the pending write, and
    // so does a positional read; seeking flushes first too.
    run_test_once(
        r##"
            path = "/tmp/mr_buf_rw.txt"
            res = []
            f = File.open(path, "w+")
            f.write("hello")
            f.rewind
            res << f.read              # "hello"
            f.write("world")
            res << f.pread(10, 0)      # "helloworld"
            f.seek(0)
            res << f.read
            f.close
            File.unlink(path)
            res
            "##,
    );
    // A write bigger than the 8KiB buffer goes straight out, and the
    // content still comes back in order.
    run_test_once(
        r##"
            path = "/tmp/mr_buf_big.txt"
            f = File.open(path, "w")
            f.write("head")
            f.write("z" * 20000)
            f.write("tail")
            f.close
            s = File.read(path)
            res = [s.size, s[0, 4], s[-4, 4], s.count("z")]
            File.unlink(path)
            res
            "##,
    );
}

/// `#sync` defaults follow CRuby: only the process's stderr, a pipe's
/// write end, a socket and a popen stream start synchronized.
#[test]
fn io_sync_defaults() {
    run_test_once(
        r##"
            r, w = IO.pipe
            res = [$stdout.sync, $stderr.sync, $stdin.sync, r.sync, w.sync]
            r.close
            w.close
            res
            "##,
    );
    // A pipe's write end is synchronized, so the reader in the same
    // process sees the bytes without an explicit flush.
    run_test_once(
        r##"
            r, w = IO.pipe
            w.write("through")
            res = r.read(7)
            r.close
            w.close
            res
            "##,
    );
    run_test_once(
        r##"
            io = IO.popen("cat", "r+")
            res = [io.sync]
            io.close
            res
            "##,
    );
    // `#sync` / `#sync=` on a closed stream raise IOError.
    run_test_error(r##"f = File.open("/tmp/mr_sync_closed.txt", "w"); f.close; f.sync"##);
    run_test_error(r##"f = File.open("/tmp/mr_sync_closed2.txt", "w"); f.close; f.sync = true"##);
}

/// `Kernel#p` / `#print` and `$stdout.write` share one buffer, so
/// their output cannot be reordered against each other.
#[test]
fn stdout_writers_share_one_buffer() {
    run_test_once(
        r##"
            $stdout.write("a")
            print "b"
            $stdout.write("c")
            $stdout.flush
            nil
            "##,
    );
}

/// `IO.new` given a block warns and ignores it (the block form is
/// `IO.open`), returning the fresh IO. The IO is only reachable from a
/// Rust local while `io_init_from_fd` and the `warn` dispatch re-enter
/// Ruby, which is what the rooting guards.
#[test]
fn io_read_options_are_keywords_only() {
    run_test_once(
        r##"
            path = "/tmp/mono_cov_read_kw_#{Process.pid}"
            begin
              File.write(path, "12345678901234567890")
              r = []
              r << IO.read(path, 3, 0, mode: "r+")
              begin
                IO.read(path, 3, 0, {mode: "r+"})
                r << :ok
              rescue ArgumentError => e
                r << e.message.include?("wrong number of arguments")
              end
              r << IO.read(path, 3)
              r << File.read(path, 3, 1)
              r << File.read(path, encoding: "ASCII-8BIT").encoding.to_s
              r
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn io_copy_stream_zero_length_still_creates_the_destination() {
    run_test_once(
        r##"
            src = "/tmp/mono_cov_cs_src_#{Process.pid}"
            dst = "/tmp/mono_cov_cs_dst_#{Process.pid}"
            begin
              File.write(src, "Line one\nLine two\n")
              File.unlink(dst) rescue nil
              r = []
              r << IO.copy_stream(src, dst, 0)
              r << File.read(dst)
              r << IO.copy_stream(src, dst, 8)
              r << File.read(dst)
              r
            ensure
              File.unlink(src) rescue nil
              File.unlink(dst) rescue nil
            end
            "##,
    );
}

#[test]
fn io_sysopen_converts_its_path_and_accepts_nil_mode() {
    run_test_once(
        r##"
            path = "/tmp/mono_cov_sysopen_#{Process.pid}"
            begin
              o = Object.new
              o.define_singleton_method(:to_path) { "/tmp/mono_cov_sysopen_#{Process.pid}" }
              r = []
              fd = IO.sysopen(o, "w")
              r << fd.is_a?(Integer)
              IO.for_fd(fd).close
              fd = IO.sysopen(path, nil, nil)
              r << fd.is_a?(Integer)
              IO.for_fd(fd).close
              r
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn io_newline_write_decorator() {
    run_test_once(
        r##"
            path = "/tmp/mono_cov_newline_#{Process.pid}"
            begin
              r = []
              [:crlf, :cr, :lf, :universal].each do |nl|
                File.open(path, "wt", newline: nl) { |f| f.puts }
                r << File.binread(path)
              end
              # The decorator applies whatever the encodings are, and
              # counts the written (converted) bytes.
              File.open(path, "w", newline: :crlf) do |f|
                r << f.write("H\xEBll\xF6\n".dup.force_encoding("ISO-8859-1"))
              end
              r << File.binread(path)
              File.open(path, "w:ascii-8bit", newline: :crlf) do |f|
                f.write("a\nb\n")
              end
              r << File.binread(path)
              # No decorator: bytes pass through.
              File.open(path, "w") { |f| f.puts "plain" }
              r << File.binread(path)
              r
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn io_popen_argv0_form_and_option_validation() {
    run_test_once(
        r##"
            r = []
            # [cmdname, argv0]: the child runs `cmdname` but sees `argv0`
            # as its $0.
            IO.popen([{"PV" => "pv"}, ["/bin/sh", "myname"], "-c", "echo $0 $PV"]) do |io|
              r << io.read
            end
            [-> { IO.popen(["true", unsetenv_others: 1]) },
             -> { IO.popen(["true", unsetenv_others: "true"]) },
             -> { IO.popen(["true", close_others: 1]) },
             -> { IO.popen(["true", close_others: nil]) }].each do |l|
              begin
                io = l.call
                io.close
                r << :ok
              rescue => e
                r << [e.class.to_s, e.message]
              end
            end
            r
            "##,
    );
}

#[test]
fn io_set_encoding_validates_its_arguments() {
    run_test_once(
        r##"
            path = "/tmp/mono_cov_set_enc_#{Process.pid}"
            begin
              File.write(path, "hello")
              r = []
              w = File.open(path, "w")
              [-> { w.set_encoding(nil, Encoding::UTF_8) },
               -> { w.set_encoding("utf-8", newline: :invalid) },
               -> { w.set_encoding("utf-8", newline: "invalid") },
               -> { w.set_encoding("utf-8", newline: :lf) }].each do |l|
                begin
                  l.call
                  r << :ok
                rescue => e
                  r << [e.class.to_s, e.message]
                end
              end
              w.binmode
              begin
                w.set_encoding("utf-8", newline: :lf)
                r << :ok
              rescue => e
                r << [e.class.to_s, e.message]
              end
              w.close
              f = File.open(path, "r")
              begin
                f.set_encoding(Encoding::UTF_16BE)
                r << :ok
              rescue => e
                r << [e.class.to_s, e.message]
              end
              # A conversion to an internal encoding makes it legal.
              f.set_encoding(Encoding::UTF_16BE, Encoding::UTF_16LE)
              r << [f.external_encoding.to_s, f.internal_encoding.to_s]
              f.close
              r
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn io_inspect_names_the_receivers_class() {
    run_test_once(
        r##"
            path = "/tmp/mono_cov_io_inspect_#{Process.pid}"
            begin
              File.write(path, "hello\n")
              f = File.open(path, "r")
              opened = f.inspect
              same = f.to_s.start_with?("#<File:0x")
              f.close
              closed = f.inspect
              [opened == "#<File:#{path}>", same, closed == "#<File:#{path} (closed)>",
               STDOUT.inspect, STDIN.inspect, STDERR.inspect]
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn io_read_negative_length_message() {
    run_test_once(
        r##"
            begin
              STDIN.read(-3)
            rescue ArgumentError => e
              e.message
            end
            "##,
    );
}

#[test]
fn io_new_with_block_warns_and_returns_io() {
    run_test_once(
        r##"
            path = "/tmp/mono_cov_io_new_#{Process.pid}"
            begin
              File.write(path, "hello\n")
              fd = IO.sysopen(path, "r")
              io = IO.new(fd, "r") { |x| :never_called }
              res = [io.class, io.read]
              io.close
              res
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

/// `IO#puts` writes the line's own bytes. Going through a Rust
/// `String` put replacement characters in place of anything that
/// was not UTF-8, and asked whether the line ended with a newline
/// *byte* where CRuby asks for a newline *character* — which in
/// UTF-16 is two of them (#1516).
#[test]
fn puts_writes_the_lines_own_bytes() {
    run_test_once(
        r##"
            path = "/tmp/mono_puts_bytes_#{Process.pid}"
            begin
              File.open(path, "wb") do |f|
                f.puts("\xa4\xa2".dup.force_encoding("EUC-JP"))
                f.puts("\xa4\xa2\n".dup.force_encoding("EUC-JP"))
                f.puts("\xff".dup.force_encoding("ASCII-8BIT"))
                f.puts("a".encode("UTF-16LE"))
                f.puts("b\n".encode("UTF-16LE"))
                f.puts("plain")
              end
              File.binread(path).bytes
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

/// `IO#puts` stringifies each decomposed element: `nil` writes an empty
/// line, and an object whose `to_s` returns a non-String falls back to
/// the Rust-side formatter (CRuby's `rb_any_to_s`). Both write through
/// the rooted collector Array.
#[test]
fn puts_stringifies_nil_and_bad_to_s() {
    run_test_once(
        r##"
            path = "/tmp/mono_cov_puts_#{Process.pid}"
            begin
              class BadToS
                def to_s; 42; end
              end
              File.open(path, "w") do |f|
                f.puts nil
                f.puts [nil, nil]
                f.puts "plain"
                f.puts BadToS.new
              end
              lines = File.readlines(path)
              # The BadToS line renders as an address-bearing default
              # `to_s`, so compare only its shape.
              [lines.size, lines[0, 4], lines[4].start_with?("#<BadToS")]
            ensure
              File.unlink(path) rescue nil
            end
            "##,
    );
}

#[test]
fn io_pread_ioctl_write_nonblock() {
    run_test_once(
        r##"
            r = []
            path = "/tmp/monoruby_pread_eof_#{$$}"
            File.write(path, "abc")
            File.open(path) do |f|
              buf = +"existing"
              r << (f.pread(1, 10, buf) rescue $!.class) << buf
              buf = +""
              r << f.ioctl(RUBY_PLATFORM.include?("darwin") ? 0x4004667f : 0x541B, buf) << buf.bytesize << buf.unpack1("I")
            end
            File.delete(path)
            rd, wr = IO.pipe
            rd.close
            r << (wr.write_nonblock("x") rescue [$!.class, $!.message])
            wr.close
            io = File.open(path, "w")
            io.binmode
            r << (io.set_encoding("utf-8", universal_newline: true) rescue $!.message)
            r << (io.set_encoding("utf-8", crlf_newline: true) rescue $!.message)
            io.close
            File.delete(path)
            r
            "##,
    );
}

/// `IO#readlines` keeps the lines it has read rooted while it waits for
/// the next one: another thread collects each time this one parks. A
/// reader that stops showing as parked fails the test after a deadline
/// rather than hanging it.
#[test]
fn io_readlines_lines_survive_gc_while_parked() {
    run_test_once(
        r##"
            def wait_parked(th)
              deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + 30
              until th.status == "sleep"
                raise "the reader never parked" if Process.clock_gettime(Process::CLOCK_MONOTONIC) > deadline
                Thread.pass
              end
            end
            r, w = IO.pipe
            main = Thread.current
            t = Thread.new do
              20.times do |i|
                w.puts "line #{i} " + "x" * 50
                wait_parked(main)
                GC.start
                $junk = Array.new(2_000) { [_1] }
              end
            ensure
              w.close
            end
            lines = r.readlines
            t.join
            r.close
            [lines.size, lines.map(&:size).sum, lines.all?(String)]
            "##,
    );
}

/// `IO#read`, `#readpartial` and `#sysread` fill and return the String
/// a non-String buffer's `to_str` made; it must survive a collection
/// another thread runs while the read is parked. A reader that stops
/// showing as parked fails the test after a deadline rather than
/// hanging it.
#[test]
fn io_read_outbuf_survives_gc_while_parked() {
    run_test_once(
        r##"
            class Buf
              def to_str = String.new("original buffer contents, long enough")
            end
            def wait_parked(th)
              deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + 30
              until th.status == "sleep"
                raise "the reader never parked" if Process.clock_gettime(Process::CLOCK_MONOTONIC) > deadline
                Thread.pass
              end
            end
            def read_while_collected(meth)
              r, w = IO.pipe
              main = Thread.current
              t = Thread.new do
                wait_parked(main)
                GC.start
                $junk = Array.new(2_000) { [_1] }
                w.write("hello")
              ensure
                w.close
              end
              s = r.send(meth, 5, Buf.new)
              t.join
              r.close
              [s, s.class]
            end
            [:read, :readpartial, :sysread].map { |m| 3.times.map { read_while_collected(m) }.uniq }
            "##,
    );
}

/// `IO#read`'s buffer, when `to_str` returns a chilled literal, is
/// warned about through `$stderr.write`; a collection there must not
/// free it.
#[test]
fn io_read_chilled_outbuf_survives_gc_in_warning() {
    run_test_once(
        r##"
            class GCErr
              attr_reader :n
              def initialize = @n = 0
              def write(*a)
                @n += 1
                GC.start
                $junk = Array.new(2_000) { [_1] }
                a.sum(&:size)
              end
            end
            class Buf
              def to_str = "chilled literal buffer contents, long enough"
            end
            err = GCErr.new
            deprecated = Warning[:deprecated]
            Warning[:deprecated] = true
            $stderr = err
            begin
              res = 3.times.map do
                r, w = IO.pipe
                w.write("hello")
                w.close
                s = r.read(5, Buf.new)
                r.close
                [s, s.class]
              end
            ensure
              $stderr = STDERR
              Warning[:deprecated] = deprecated
            end
            [res.uniq, err.n > 0]
            "##,
    );
}

/// `IO.popen` keeps rooted the command String and the exec-options
/// Hash it makes (a `chdir:` `to_path` collects while they are
/// parsed), the IO it yields (across a collecting `to_proc`, and a
/// block that drops its parameter), and the exception the block
/// raised (across a collecting `Process::Status#initialize`, which
/// CRuby never calls).
#[test]
fn io_popen_roots_command_options_and_io() {
    run_test_once(
        r##"
            class GCPath
              def initialize(s) = @s = s
              def to_path
                GC.start
                $junk = Array.new(2_000) { [_1] }
                @s
              end
            end
            class GCToProc
              def to_proc
                GC.start
                $junk = Array.new(2_000) { [_1] }
                $keep = proc { |io| io.read }
              end
            end
            class Process::Status
              alias __gc_test_orig_initialize initialize
              def initialize(*a)
                GC.start
                $junk = Array.new(2_000) { [_1] }
                __gc_test_orig_initialize(*a)
              end
            end
            class MyErr < StandardError; end
            dir = "/tmp/monoruby_test_popen_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            File.write("#{dir}/marker.txt", "marker contents\n")
            begin
              r = []
              r << 3.times.map { IO.popen("cat marker.txt", chdir: GCPath.new(dir)) { |io| io.read } }.uniq
              r << 3.times.map { IO.popen("echo hi", &GCToProc.new) }.uniq
              r << 3.times.map { IO.popen("echo hi") { |io| io = nil; GC.start; $junk = Array.new(2_000) { [_1] }; 1 } }.uniq
              r << 3.times.map { begin; IO.popen("echo hi") { raise MyErr, "boom" + "!" * 30 }; rescue MyErr => e; [e.class, e.message.size]; end }.uniq
              r
            ensure
              File.unlink("#{dir}/marker.txt")
              Dir.rmdir(dir)
            end
            "##,
    );
}

/// `IO.popen` keeps rooted the option values and command words it took
/// out of the caller's Hash and Array, when Ruby that runs before they
/// are read deletes them there and collects: the mode's `to_str`
/// (`chdir:`), `chdir:`'s `to_path` (`encoding:`), and a redirect key's
/// own `#hash` while the options are sorted (`encoding:`) or merged with
/// the Array form's (the command words). CRuby never calls that `#hash`
/// during the call, so `$armed` is cleared after each one: no trap is
/// left for CRuby to spring later.
#[test]
fn io_popen_roots_option_values() {
    run_test_once(
        r##"
            class GCMode
              def initialize(h) = @h = h
              def to_str
                @h.delete(:chdir)
                GC.start
                $junk = Array.new(2_000) { [_1] }
                "r"
              end
            end
            class GCDir
              def initialize(h) = @h = h
              def to_path
                @h.delete(:encoding)
                GC.start
                $junk = Array.new(2_000) { [_1] }
                "/"
              end
            end
            null = File.open(File::NULL, "w")
            def null.hash
              if (f = $armed)
                $armed = nil
                f.call
                GC.start
                $junk = Array.new(2_000) { [_1] }
              end
              super
            end
            r = []
            r << 3.times.map {
              h = {}
              h[:chdir] = "/" * 40
              h[:mode] = GCMode.new(h)
              IO.popen("pwd", h) { |io| io.read }
            }.uniq
            r << 3.times.map {
              h = {}
              h[:encoding] = "ISO-8859-1" + ""
              h[:chdir] = GCDir.new(h)
              IO.popen("pwd", h) { |io| [io.external_encoding.name, io.read] }
            }.uniq
            r << 3.times.map {
              h = {}
              h[:encoding] = "ISO-8859-1" + ""
              h[:chdir] = "/"
              h[null] = null
              $armed = -> { h.delete(:encoding) }
              res = IO.popen("pwd", h) { |io| [io.external_encoding.name, io.read] }
              $armed = nil
              res
            }.uniq
            r << 3.times.map {
              cmd = ["echo" + "", "hello" + " world" * 5, {null => null}]
              $armed = -> { cmd.clear }
              res = IO.popen(cmd, chdir: "/") { |io| io.read }
              $armed = nil
              res
            }.uniq
            null.close
            r
            "##,
    );
}

/// `IO.copy_stream` keeps rooted the fresh IO a source's `to_io` made,
/// while the destination's `#write` collects.
#[test]
fn io_copy_stream_roots_to_io_endpoint() {
    run_test_once(
        r##"
            path = "/tmp/monoruby_test_copy_stream_gc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "abcdefghij" * 5000)
            class ToIOSrc
              def initialize(p) = @p = p
              def to_io = File.open(@p)
              def to_path = @p
            end
            class GCDst
              attr_reader :n
              def initialize = @n = 0
              def write(s)
                GC.start
                $junk = Array.new(2_000) { [_1] }
                @n += s.bytesize
                s.bytesize
              end
            end
            begin
              3.times.map { d = GCDst.new; IO.copy_stream(ToIOSrc.new(path), d); d.n }
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// #2209 for `io_encoding_set`: `IO#set_encoding` and `IO.pipe` warn
/// about an unknown name and go on with what is left — the internal
/// encoding as the external one, or a conversion to
/// `default_external` — and take the default internal encoding only
/// for a lone external name.
#[test]
fn set_encoding_and_pipe_unknown_encoding_names() {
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
            path = "/tmp/mr_set_enc_unknown_#{Process.pid}.txt"
            File.binwrite(path, "abc\n")
            ee = ->(f) { [f.external_encoding.to_s, f.internal_encoding.to_s] }
            se = ->(*a, mode: "r") { File.open(path, mode) { |f| f.set_encoding(*a); ee.(f) } }
            pe = ->(*a) { r, w = IO.pipe(*a); v = ee.(r); r.close; w.close; v }
            res = []
            [nil, Encoding::EUC_JP].each do |di|
              Encoding.default_internal = di
              res << [
                t { se.("nosuch") },
                t { se.("utf-8:nosuch") },
                t { se.("nosuch:utf-8") },
                t { se.("BOM|nosuch") },
                t { se.("euc-jp:utf-8:sjis") },
                t { se.("utf-8", "nosuch") },
                t { se.("nosuch", "utf-8") },
                t { se.("nosuch", "nosuch2") },
                t { se.("nosuch", "utf-8", mode: "r+") },
                t { se.("euc-jp", "utf-8:sjis") },
                t { se.("utf-8", "-") },
                t { se.("utf-8", "utf-8") },
                t { se.("utf-8", "sjis") },
                t { se.("utf-8") },
                t { se.("utf-8:-") },
                t { se.(Encoding::UTF_8, Encoding::Shift_JIS) },
                t { se.(:nosuch) },
                t { se.(nil, "utf-8") },
                t { pe.("nosuch") },
                t { pe.("utf-8", "nosuch") },
                t { pe.("utf-8:nosuch") },
                t { pe.("nosuch:utf-8") },
                t { pe.("nosuch", "utf-8") },
                t { pe.("utf-8", "-") },
                t { pe.("utf-8", "sjis") },
                t { pe.("utf-8") },
                t { pe.(nil, "sjis") },
                t { pe.("utf-8", nil) },
                # Not `IO.pipe`'s options: only the conversion ones are.
                t { r, w = IO.pipe(external_encoding: "nosuch"); v = ee.(r); r.close; w.close; v },
              ]
            end
            Encoding.default_internal = nil
            Encoding.default_external = de
            File.delete(path)
            res
            "##,
    );
}

/// #2208: an IO made over descriptor 0, 1 or 2 leaves it open when
/// it is closed or collected (`fptr_finalize_flush`'s `fd <= 2`),
/// and each such IO reports `autoclose?` as it was asked.
#[test]
fn standard_descriptors_survive_close() {
    run_test_once(
        r##"
            r = []
            # Opening the descriptor again fails with EBADF once it is closed.
            alive = ->(fd) { IO.new(fd, "w", autoclose: false).fileno }
            [1, 2].each do |fd|
              f = IO.new(fd, "w")
              r << [f.autoclose?, f.close, f.closed?, alive.(fd)]
              IO.open(fd, "w") { }
              r << alive.(fd)
              File.open(fd, "w") { |g| r << g.autoclose? }
              r << alive.(fd)
              g = File.new(fd, "w"); g.close
              r << alive.(fd)
              a = IO.new(fd, "w"); b = IO.new(fd, "w")
              r << [a.autoclose?, b.autoclose?]
              b.autoclose = false; b.autoclose = true
              a.close; b.close
              r << alive.(fd)
              h = IO.for_fd(fd, "w"); h.close_write
              r << [h.closed?, alive.(fd)]
            end
            200.times { IO.new(1, "w") }
            GC.start
            r << alive.(1)
            r
            "##,
    );
}

// #2196: `IO.select` kept its descriptors in a `libc::fd_set`, whose
// `FD_SET` indexes past the end for one above 1023 and aborted the
// process. Both ways of waiting are asked: select(2) on a lone thread,
// the scheduler's poll with another thread alive.
#[test]
fn io_select_descriptor_above_fd_setsize() {
    run_test_once(
        r##"
            t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
            cur, max = Process.getrlimit(Process::RLIMIT_NOFILE)
            Process.setrlimit(Process::RLIMIT_NOFILE, [4096, max].min, max) if cur < 4096
            ios = []
            ios << File.open("/dev/null", "r+") until ios.last && ios.last.fileno > 1100
            big = ios.last
            r, w = IO.pipe
            res = []
            both = ->(&b) { res << b.call; bg = Thread.new { sleep }; res << b.call; bg.kill; bg.join }
            both.() { IO.select([big], nil, nil, 0).map(&:size) }
            # (Not in the error list: what a device has to say there is the
            # system's business — nothing on Linux, "ready" on macOS.)
            both.() { IO.select([big, r], [w, big], [r], 0).map(&:size) }
            both.() { IO.select([r], nil, [w], 0) }
            w.write "x"
            both.() { IO.select([r, ios[0], big], [w], nil, 1).map(&:size) }
            # A descriptor that is not open is select(2)'s EBADF either way.
            # The lower ones are closed first, so that whatever else this
            # process opens meanwhile does not get its number.
            gone = IO.for_fd(big.fileno, autoclose: false)
            ios[0, 20].each(&:close)
            big.close
            both.() { t.() { IO.select([gone], nil, nil, 0) } }
            both.() { t.() { IO.select(nil, [gone], nil, 0) } }
            both.() { t.() { IO.select(nil, nil, [gone], 0) } }
            ios.each { |io| io.close unless io.closed? }
            r.close; w.close
            res
            "##,
    );
}

// #2154: the three lists were copied into Rust `Vec`s before `#to_io`
// ran on their entries. An entry only its list holds is freed once an
// earlier entry's `#to_io` empties the list and a collection runs.
// CRuby reads a list again at every step, and again for the answer.
#[test]
fn io_select_reads_its_lists_as_it_goes() {
    run_test_once(
        r##"
            class SelClears
              def initialize(io, list) = (@io, @list = io, list)
              def to_io
                @list&.clear
                GC.start
                $junk = Array.new(3000) { |i| "junk#{i}" }
                @io
              end
            end
            r, w = IO.pipe
            w.write "x"
            res = []
            both = ->(&b) { res << b.call; bg = Thread.new { sleep }; res << b.call; bg.kill; bg.join }
            both.() do
              5.times.map do
                list = []
                list << SelClears.new(r, list) << SelClears.new(r, nil) << SelClears.new(r, nil)
                [IO.select(list, nil, nil, 1), list.size]
              end.uniq
            end
            both.() do
              5.times.map do
                rl = [SelClears.new(r, nil)]
                wl = []; wl << SelClears.new(w, wl) << SelClears.new(w, nil)
                el = []; el << SelClears.new(r, el)
                IO.select(rl, wl, el, 1).map(&:size)
              end.uniq
            end
            # The answer is made in a second walk, which converts again: an
            # entry leaving its list there has to live until it is pushed.
            class SelLeavesLater
              def initialize(io, list) = (@io, @list, @n = io, list, 0)
              def to_io
                if (@n += 1) == 2
                  @list.clear
                  GC.start
                  $junk = Array.new(3000) { |i| "junk#{i}" }
                end
                @io
              end
            end
            both.() do
              5.times.map do
                list = []
                list << SelLeavesLater.new(r, list) << SelLeavesLater.new(r, list)
                got = IO.select(list, nil, nil, 1)
                [got.map(&:size), got[0][0].class, list.size]
              end.uniq
            end
            # A list that grows while it is walked.
            class SelGrows
              def initialize(io, list) = (@io, @list = io, list)
              def to_io = (@list << @io if @list.size < 4; @io)
            end
            both.() { l = []; l << SelGrows.new(r, l); [IO.select(l, nil, nil, 1)[0].size, l.size] }
            res
            "##,
    );
}

#[test]
fn io_select_converts_entries_like_cruby() {
    run_test_once(
        r##"
            t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
            $sel_log = []
            class SelBox
              def initialize(io, tag) = (@io, @tag = io, tag)
              def to_io = ($sel_log << @tag; @io)
            end
            r, w = IO.pipe
            w.write "x"
            b1 = SelBox.new(r, :r); b2 = SelBox.new(w, :w); b3 = SelBox.new(r, :e)
            got = IO.select([b1], [b2], [b3], 0)
            res = [got.map { |a| a.map(&:class) }, $sel_log, got[0][0].equal?(b1), got[1][0].equal?(b2)]
            res << t.() { IO.select(1) }
            res << t.() { IO.select(nil, :a) }
            res << t.() { IO.select(nil, nil, "x") }
            res << t.() { IO.select([1]) }
            res << t.() { IO.select([nil]) }
            o = Object.new; def o.to_io = 5
            res << t.() { IO.select([o]) }
            o2 = Object.new; def o2.to_io = nil
            res << t.() { IO.select([o2]) }
            r2, w2 = IO.pipe; r2.close
            res << t.() { IO.select([r2], nil, nil, 0) }
            res << t.() { IO.select(nil, [r2], nil, 0) }
            res << t.() { IO.select(nil, nil, [r2], 0) }
            res << t.() { IO.select([IO.allocate], nil, nil, 0) }
            # Float::INFINITY is no timeout (Ruby 4.0); the Integer and
            # Rational spellings of "forever" are not.
            res << IO.select([r], nil, nil, Float::INFINITY).map(&:size)
            res << t.() { IO.select([r], nil, nil, -Float::INFINITY) }
            th = Thread.new { IO.select(nil, nil, nil, Float::INFINITY) }
            Thread.pass until th.status == "sleep"
            res << th.status
            th.kill; th.join
            # In the order of the arguments, after the timeout.
            res << t.() { IO.select([nil], 1, 2, 0) }
            res << t.() { IO.select([], 1, 2, 0) }
            res << t.() { IO.select([], [], 2, "x") }
            res
            "##,
    );
}

#[test]
fn io_select_buffered_data_and_two_sided_ios() {
    run_test_once(
        r##"
            res = []
            both = ->(&b) { res << b.call; bg = Thread.new { sleep }; res << b.call; bg.kill; bg.join }
            # Data the IO has read ahead is ready, though the descriptor is not.
            r, w = IO.pipe; w.write "ab\ncd\n"; r.gets
            both.() { IO.select([r], nil, nil, 0)[0].size }
            both.() { IO.select([r], [w], [r], 5).map(&:size) }
            r.gets
            both.() { IO.select([r], nil, nil, 0) }
            # The write side of a two-way pipe is its own descriptor.
            io = IO.popen("cat", "r+")
            both.() { IO.select(nil, [io], nil, 5).map(&:size) }
            both.() { IO.select([io], [io], [io], 0.05).map(&:size) }
            io.write "hi"; io.flush
            both.() { IO.select([io], nil, nil, 5).map(&:size) }
            both.() { IO.select([io], [io], [io], 5).map(&:size) }
            io.close_write
            both.() { IO.select([io], nil, nil, 5).map(&:size) }
            io.close
            res
            "##,
    );
}

// With another thread alive the thread sleeps on poll(2), which
// reports a hangup whatever was asked; select(2) has its own idea of
// which lists a hangup makes ready, and that idea is the system's
// (the read end of a finished pipe is writable on macOS and not on
// Linux). Answering from poll(2) made a closed pipe "exceptional" at
// once. Compared with a live CRuby, since the answers are per system.
#[test]
fn io_select_answers_a_hangup_as_select_does() {
    run_test_once_live(
        r##"
            res = []
            both = ->(&b) { res << b.call; bg = Thread.new { sleep }; res << b.call; bg.kill; bg.join }
            sizes = ->(a) { a && a.map(&:size) }
            r, w = IO.pipe
            hup, hw = IO.pipe; hw.close
            both.() { sizes.(IO.select(nil, nil, [hup], 0.05)) }
            both.() { sizes.(IO.select([r], nil, [hup], 0.05)) }
            both.() { sizes.(IO.select([hup], nil, [hup], 5)) }
            both.() { sizes.(IO.select([hup], [hup], [hup], 5)) }
            # The read side of a two-way pipe whose child is gone.
            io = IO.popen("cat", "r+")
            io.close_write
            io.read
            both.() { sizes.(IO.select(nil, [io], nil, 0.05)) }
            both.() { sizes.(IO.select([io], [io], [io], 5)) }
            io.close
            # A write end whose reader is gone.
            pr, pw = IO.pipe; pr.close
            both.() { sizes.(IO.select(nil, [pw], [pw], 5)) }
            # Nothing that could become ready: it does not return.
            th = Thread.new { IO.select(nil, nil, [hup]) }
            res << (th.join(0.3) ? :returned : :waiting)
            th.kill; th.join
            # Woken by another list while a hung-up entry sits in one.
            th = Thread.new { sizes.(IO.select([r], nil, [hup])) }
            Thread.pass until th.stop?
            w.write "y"
            res << th.value
            res
            "##,
    );
}

#[test]
fn pipe_read_with_another_thread_alive() {
    // With another thread alive a pipe is read non-blocking, and a read to
    // EOF or of a large size waits each time the pipe runs dry; what it
    // has read so far is handed back and forth across those waits without
    // being copied each time (#2517), and must come out whole and in order.
    run_test_once(
        r##"
        r, w = IO.pipe
        t = Thread.new { 20.times { |i| w.write((i % 10).to_s * 70_000); sleep 0.002 }; w.close }
        r.ungetc("<")
        s = r.read
        t.join
        r2, w2 = IO.pipe
        t2 = Thread.new { 10.times { |i| w2.write((i % 10).to_s * 50_000); sleep 0.002 }; w2.close }
        a = r2.read(320_000)
        b = r2.read
        t2.join
        [s.bytesize, s[0, 2], s[-1], s.count("5"), s.index("19"),
         a.bytesize, b.bytesize, a[-1], b[0], (a + b).count("3")]
        "##,
    );
}

/// The conversion options of a stream (`invalid:` / `undef:` /
/// `replace:`) are its write converter's too, however they were given
/// (#2940).
#[test]
fn write_converts_with_the_stream_options() {
    run_test_once(
        r##"
            require "tempfile"
            err = ->(&b) { b.call rescue [$!.class, $!.message] }
            texts = ["a\u3042b", "a\u00e9b", "a\xFFb", "a\u3042b".encode("UTF-16LE"), "a\xFFb".b, "\xA4\xA2\xFF".dup.force_encoding("EUC-JP")]
            opts = [{}, { undef: :replace }, { invalid: :replace }, { undef: :replace, replace: "!!" },
                    { replace: "\u3044" }, { invalid: :replace, undef: :replace, replace: "?!" }]
            Tempfile.create("x") do |f|
              path = f.path
              read = -> { File.binread(path) }
              %w[ISO-8859-1 US-ASCII Shift_JIS UTF-8 UTF-16LE ISO-2022-JP CP50221].map { |e|
                opts.map { |o|
                  texts.map { |t|
                    [
                      err.() { File.open(path, "w") { |g| g.set_encoding(e, **o); g.write(t) }; read.() },
                      err.() { File.open(path, "w:#{e}", **o) { |g| g << t }; read.() },
                      err.() { File.open(path, "w", encoding: e, **o) { |g| g.puts(t) }; read.() },
                      err.() { File.write(path, t, encoding: e, **o); read.() },
                    ]
                  }
                }
              } << [
                err.() { io = IO.new(IO.sysopen(path, "w"), "w:US-ASCII", undef: :replace); io.write(texts[0]); io.close; read.() },
                err.() { File.open(path, "w:US-ASCII", undef: :replace) { |g| h = g.dup; h.write(texts[0]); h.close }; read.() },
                err.() { File.open(path, "w:US-ASCII", undef: :replace, crlf_newline: true) { |g| g.write("\u3042\n") }; read.() },
                # Setting the encoding again without options.
                err.() { File.open(path, "w:US-ASCII", undef: :replace) { |g| g.set_encoding("US-ASCII"); g.write(texts[0]) }; read.() },
              ]
            end
            "##,
    );
}

/// The write half of a `popen("r+")` is an IO of its own in CRuby, which
/// is given neither the encodings nor the newline decorator.
#[test]
fn popen_duplex_writes_unconverted() {
    run_test_once(
        r##"
            [{}, { external_encoding: "US-ASCII" }, { external_encoding: "US-ASCII", undef: :replace }, { crlf_newline: true }].map { |o|
              IO.popen(["cat"], "r+", **o) { |io| io.write("a\u3042\n"); io.close_write; io.read.b }
            } << IO.popen(["cat"], "r+") { |io| io.set_encoding("US-ASCII"); io.write("\u3042"); io.close_write; io.read.b }
            "##,
    );
}

/// A stream has one converter for all its writes (#2953): the escape
/// sequence of an ISO-2022-JP text stays open from one write to the next,
/// the BOM of UTF-16 is written once, CP50220 waits for the voicing mark
/// behind a half-width kana, and closing writes what is left.
#[test]
fn writes_are_one_conversion() {
    run_test_once(
        r##"
            require "tempfile"
            a, i, ka, dakuten = "\u3042", "\u3044", "\uff76", "\uff9e"
            Tempfile.create("x") do |tmp|
              path = tmp.path
              w = ->(mode, **kw, &b) {
                log = []
                File.open(path, mode, **kw) { |f| b.(f, log) } rescue log << $!.class << $!.message
                [File.binread(path), log]
              }
              %w[ISO-2022-JP CP50220 CP50221 UTF-16 UTF-32 UTF-16LE Shift_JIS UTF-7].map { |e|
                [
                  w.("w:#{e}") { |f, log| log << f.write(a) << f.write(i); f << a; f.print("x", i); f.puts(a); f.putc(i); f.printf("%s", a) },
                  w.("w:#{e}") { |f, log| f.write(a); f.write(""); f.flush; log << File.binread(path) << f.pos; f.write(i) },
                  w.("w:#{e}") { |f, _| f.write(a, "b", i) },
                  w.("w:#{e}") { |f, _| f.write("ab"); f.write("c") },
                  w.("w:#{e}") { |f, _| f.write(ka); f.write(dakuten); f.write(ka); f.write("a"); f.write(ka) },
                  w.("w:#{e}") { |f, log| f.write(a); (f.write("b\u{1f600}") rescue log << $!.class); f.write(i) },
                ]
              } << [
                w.("w:ISO-2022-JP", undef: :replace) { |f, _| f.write(a); f.write("\u00e9#{a}"); f.write(i) },
                w.("w:ISO-2022-JP", crlf_newline: true) { |f, _| f.puts(a); f.puts(i) },
                w.("w") { |f, _| f.set_encoding("ISO-2022-JP"); f.write(a); f.write(i) },
                w.("w+:ISO-2022-JP:UTF-8") { |f, log| f.write(a); f.write(i); f.rewind; log << f.read },
                begin; File.write(path, a + i, encoding: "ISO-2022-JP"); File.binread(path); end,
                begin; r, wr = IO.pipe; wr.set_encoding("ISO-2022-JP"); wr.write(a); wr.write(i); wr.close; r.read.b; end,
                begin
                  IO.popen(["cat", "-v"], "w", out: path) { |io| io.set_encoding("ISO-2022-JP"); io.write(a); io.write(i) }
                  File.binread(path)
                end,
              ]
            end
            "##,
    );
}

/// `xml:` and `fallback:` given to a stream convert what it writes
/// (#2965). `xml: :attr` quotes the whole output, not each write.
#[test]
fn write_xml_and_fallback() {
    run_test_once(
        r##"
            require "tempfile"
            a = "\u3042"
            Tempfile.create("x") do |tmp|
              path = tmp.path
              w = ->(mode, **kw, &b) {
                log = []
                begin
                  File.open(path, mode, **kw) { |f| b.(f, log) }
                rescue => e
                  log << e.class << e.message
                end
                [File.binread(path).unpack1("H*"), log]
              }
              %i[text attr].map { |x|
                %w[w w:UTF-8 w:US-ASCII w:ISO-2022-JP w:UTF-16LE wb].map { |m|
                  [
                    w.(m, xml: x) { |f, log| log << f.write("<a>&\"'"); f.write(a); f.write("\u{1f600}<") },
                    w.(m, xml: x) { |f, _| f.puts("<"); f.print(a) },
                    w.(m, xml: x) { |f, _| },
                    w.(m, xml: x) { |f, _| f.write("") },
                    w.(m, xml: x, crlf_newline: true) { |f, _| f.write("<\n") },
                    # (CRuby loses the opening quote of a UTF-16LE text here.)
                    m == "w:UTF-16LE" || w.(m, xml: x) { |f, log| (f.write("<\xFF") rescue log << $!.class << $!.message); f.write("b") },
                    w.(m, xml: x, invalid: :replace) { |f, _| f.write("<\xFF") },
                    w.(m, xml: x, undef: :replace, replace: "?") { |f, _| f.write("<\u3042") },
                  ]
                }
              } << [
                { a => "x" }, ->(c) { "<#{c.encoding}>" }, "x".method(:+), { a => 1 }, {}, nil,
              ].map { |fb|
                [
                  w.("w:US-ASCII", fallback: fb) { |f, _| f.write("a"); f.write(a); f.write("b") },
                  w.("w", external_encoding: "ISO-8859-1", fallback: fb, crlf_newline: true) { |f, _| f.puts(a) },
                ]
              } << [
                w.("w") { |f, _| f.set_encoding("US-ASCII", fallback: { a => "x" }); f.write(a) },
                w.("w") { |f, log| f.set_encoding("US-ASCII", xml: :text); f.write(a); f.set_encoding("US-ASCII"); f.write("<"); (f.write(a) rescue log << $!.class) },
                w.("w:UTF-8", xml: :attr) { |f, log| f.write("a"); f.flush; log << File.binread(path).size << f.pos << f.write("<") },
                begin; File.write(path, "a<#{a}", encoding: "US-ASCII", xml: :attr); File.binread(path); end,
                w.("wt") { |f, _| f.write("<a".encode("UTF-16LE")) },
                w.("w", crlf_newline: true) { |f, _| f.write("a\n".encode("UTF-16LE")) },
              ]
            end
            "##,
    );
}

/// The standard output ends its conversion when the process exits.
#[test]
fn stdout_conversion_ends_at_exit() {
    run_test_once(
        r##"
            1.times.map {
              r, w = IO.pipe
              pid = fork {
                $stdout.reopen(w)
                r.close
                $stdout.set_encoding("ISO-2022-JP")
                print "\u3042"
                $stdout.write "\u3044"
              }
              w.close
              s = r.read.b
              Process.wait(pid)
              s
            }
            "##,
    );
}

/// `xml:` on a stream that is read converts what the read converter lets
/// through (#2965).
#[test]
fn read_xml() {
    run_test_once(
        r##"
            require "tempfile"
            Tempfile.create("x") do |tmp|
              path = tmp.path
              File.binwrite(path, "a<b\n\"\xE3\x81\x82&\r\nlast>")
              err = ->(&b) { b.call rescue [$!.class, $!.message] }
              %i[text attr].map { |x|
                [["r:UTF-8:EUC-JP", {}], ["r:UTF-8:US-ASCII", {}], ["r:UTF-8", {}], ["r", { universal_newline: true }], ["r:UTF-8:UTF-16LE", {}], ["rb", {}]].map { |m, o|
                  open = ->(&b) { err.() { File.open(path, m, xml: x, **o, &b) } }
                  [
                    open.() { |f| s = f.read; [s.encoding.name, s.b] },
                    open.() { |f| f.gets.b },
                    open.() { |f| [f.getc.b, f.getc.b, f.getc.b, f.pos] },
                    open.() { |f| [f.read(3), f.pos] },
                    open.() { |f| [f.readchar.b, f.gets("&").b, f.getc.b] },
                    open.() { |f| [f.gets(";", chomp: true).b, f.gets("t;").b, f.gets("<")&.b] },
                    err.() { File.read(path, mode: m, xml: x, **o).b },
                  ]
                }
              }
            end
            "##,
    );
}

/// A file that nobody closed keeps what was written to it (#2977).
#[test]
fn unclosed_file_is_flushed_when_collected() {
    run_test_once(
        r##"
            require "tmpdir"
            Dir.mktmpdir do |dir|
              make = ->(i) { File.open("#{dir}/#{i}", "w:ISO-2022-JP").write("a\u3042"); nil }
              20.times { |i| make.(i) }
              fill = ->(n) { n == 0 ? nil : [fill.(n - 1)] }
              fill.(50)
              GC.start
              100.times { "x" * 100 }
              GC.start
              20.times.count { |i| File.binread("#{dir}/#{i}") == "a\e$B$\"\e(B".b } >= 15
            end
            "##,
    );
}

/// `IO#dup` continues where the original is: what it has written goes
/// first and what it has read ahead is still to be read (#2979).
#[test]
fn dup_of_a_buffered_stream() {
    run_test_once(
        r##"
            require "tempfile"
            Tempfile.create("x") do |tmp|
              path = tmp.path
              t = ->(mode, &b) { File.binwrite(path, "ab\ncd\nef\n"); r = File.open(path, mode, &b); [r, File.binread(path)] }
              [
                t.("r") { |f| f.gets; g = f.dup; [g.pos, g.gets, f.pos, f.gets, g.gets, g.close] },
                t.("r") { |f| f.gets; f.ungetc("Z"); g = f.clone; [g.gets, g.close, f.gets] },
                t.("r") { |f| f.getbyte; f.ungetbyte(65); g = f.dup; [g.read, g.close, f.read] },
                t.("w") { |f| f.write("a"); g = f.dup; g.write("b"); g.close; f.write("c") },
                t.("r+") { |f| f.gets; g = f.dup; g.write("X"); g.close; f.write("Y") },
                t.("a+") { |f| f.write("X"); g = f.clone; [g.pos, g.close, f.pos] },
              ]
            end
            "##,
    );
}

/// A write behind a read goes where the program has read to, not behind
/// what the stream has read ahead (#2980).
#[test]
fn write_behind_a_read() {
    run_test_once(
        r##"
            require "tempfile"
            Tempfile.create("x") do |tmp|
              path = tmp.path
              t = ->(mode = "r+", &b) { File.binwrite(path, "ab\ncd\nef\n"); r = File.open(path, mode, &b); [r, File.binread(path)] }
              [
                t.() { |f| f.gets; f.write("X"); f.pos },
                t.() { |f| f.gets; f << "X"; f.gets },
                t.() { |f| f.gets; f.print("X"); f.puts("Y") },
                t.() { |f| f.gets; f.putc("X") },
                t.() { |f| f.gets; f.printf("X") },
                t.() { |f| f.getc; f.write_nonblock("X") },
                t.() { |f| f.getc; f.syswrite("X") },
                t.() { |f| f.getc; f.ungetc("Q"); f.write("X"); f.pos },
                t.() { |f| f.getbyte; f.ungetbyte(65); f.ungetbyte(66); f.write("X"); f.pos },
                t.() { |f| f.read(2); f.write("X"); f.read },
                t.() { |f| f.gets; f.sync = true; f.write("X") },
                t.() { |f| f.eof?; f.write("X") },
                t.() { |f| f.gets; f.write(""); f.pos },
                t.("a+") { |f| f.gets; f.write("X"); f.pos },
                t.() { |f| f.gets; f.truncate(4); f.write("X") },
                t.() { |f| f.write("12345"); f.truncate(3) },
                t.() { |f| f.gets; f.flush; f.sysseek(0, 1) },
                t.() { |f| f.gets; f.pwrite("X", 1); f.pos },
                t.() { |f| f.write("12345"); f.flock(File::LOCK_UN); File.binread(path) },
                t.() { |f| f.gets; f.flock(File::LOCK_SH); f.sysseek(0, 1) },
                t.() { |f| f.each_line { |l| f.write("Z") if l == "ab\n" }; nil },
              ]
            end
            "##,
    );
    // A socket cannot seek: what it has read ahead stays.
    run_test_once(
        r##"
            require "socket"
            a, b = UNIXSocket.pair
            b.write("l1\nl2\nl3\n")
            r = [a.gets, a.write("X\n"), a.gets, b.gets]
            b.close
            r << a.read
            "##,
    );
}

#[test]
fn line_reads_after_ungetc_on_a_converting_stream() {
    // What `ungetc` pushed back is converted text: a separator is found
    // in it, and across its end, where a character starts (#2999).
    run_test_once(
        r##"
        require "tempfile"
        res = []
        Tempfile.create("ungetc_lines") do |t|
          File.binwrite(t.path, "Rabc\r\n\n\ndef\u3042Q\n")
          %w[UTF-16LE UTF-16BE UTF-32BE EUC-JP Shift_JIS].each do |e|
            [["Z\n"], ["Z\nR"], ["\n\nx"], ["\u8868\\Q"], [""], ["x\r"]].each do |(push)|
              [[], ["Q"], ["\u3042Q"], [""], [nil], [3], [1], [0], ["b", 6], [nil, 4], ["", 3]].each do |args|
                # An odd limit that ends in the last character of "\n":
                # CRuby counts the line in UTF-16BE, not in UTF-16LE.
                next if e == "UTF-16LE" && args.last.is_a?(Integer) && args.last.odd?
                File.open(t.path, "r:UTF-8:#{e}") do |f|
                  f.ungetc(push.encode(e))
                  args = args.map { |a| a.is_a?(String) ? a.encode(e) : a }
                  res << Array.new(3) { [f.gets(*args)&.unpack1("H*"), f.lineno] }
                end
              end
            end
          end
          File.binwrite(t.path, "Rabc\n\n\ndef\n")
          %w[UTF-16LE EUC-JP].each do |e|
            [["\n", true], ["b", true], ["", true]].each do |sep, chomp|
              File.open(t.path, "r:UTF-8:#{e}") do |f|
                f.ungetc("Z\nQ".encode(e))
                res << f.each_line(sep.encode(e), chomp: chomp).map { |l| [l.encoding.name, l.unpack1("H*")] }
              end
            end
          end
        end
        res
        "##,
    );
}

#[test]
fn newline_options_refuse_utf16_text() {
    // Every newline option gives the stream a write decorator, which text
    // in an ASCII-incompatible encoding cannot go through (#3000).
    run_test_once(
        r##"
        require "tempfile"
        res = []
        opts = [{}, {newline: :lf}, {newline: :universal}, {newline: :crlf}, {newline: :cr},
                {lf_newline: true}, {lf_newline: false}, {universal_newline: true},
                {crlf_newline: true}, {cr_newline: true}, {newline: nil}]
        Tempfile.create("newline_options") do |t|
          text = "a\n".encode("UTF-16LE")
          opts.each do |o|
            [text, "a\n"].each do |str|
              ["w", "r+", "w:BINARY"].each do |mode|
                File.write(t.path, "")
                res << begin
                  File.open(t.path, mode, **o) { |f| f.write(str) }
                  File.binread(t.path).unpack1("H*")
                rescue => e
                  [e.class.name, e.message]
                end
              end
              File.write(t.path, "")
              res << begin
                f = IO.new(IO.sysopen(t.path, "w"), "w", **o)
                f.write(str)
                f.close
                File.binread(t.path).unpack1("H*")
              rescue => e
                [e.class.name, e.message]
              end
            end
            # `binmode` takes the decorator off again.
            File.open(t.path, "w", **o) { |f| f.binmode; f.write(text, "b\n") }
            res << File.binread(t.path).unpack1("H*")
          end
        end
        res
        "##,
    );
}

#[test]
fn text_and_binary_mode_given_twice() {
    run_test_once(
        r##"
        require "tempfile"
        res = []
        Tempfile.create("text_mode") do |t|
          ["r", "rt", "rb"].each do |mode|
            [{}, {textmode: true}, {textmode: false}, {binmode: true}, {binmode: false},
             {binmode: true, textmode: true}, {binmode: false, textmode: true}].each do |o|
              [-> { File.open(t.path, mode, **o) }, -> { IO.popen("true", mode, **o) }].each do |l|
                res << begin
                  f = l.call
                  b = f.binmode?
                  f.close
                  b
                rescue => e
                  [e.class.name, e.message]
                end
              end
            end
          end
          IO.popen(["cat"], "w", textmode: true, out: t.path) { |f| f.write("a".encode("UTF-16LE")) }
          res << File.binread(t.path)
        end
        res
        "##,
    );
}

#[test]
fn line_reads_after_ungetc_on_a_wide_stream() {
    // The file itself is UTF-16; what `ungetc` pushes back is UTF-8 (#2999).
    run_test_once(
        r##"
        require "tempfile"
        res = []
        Tempfile.create("ungetc_wide") do |t|
          File.binwrite(t.path, "Rab\n\n\ncd\n\n\n".encode("UTF-16LE"))
          [[], ["b"], [""], ["", 4], [nil], [nil, 2], [nil, 100], [4]].each do |args|
            File.open(t.path, "rb:UTF-16LE:UTF-8") do |f|
              f.ungetc("Z\nQ")
              res << Array.new(4) { [f.gets(*args), f.lineno] }
              f.ungetc("\n\n")
              res << [f.gets(""), f.gets(nil), f.gets(nil), f.eof?]
            end
          end
          File.binwrite(t.path, "")
          File.open(t.path, "rb:UTF-16LE:UTF-8") do |f|
            [[nil], [nil, 5], [], [""]].each { |args| f.ungetc("xy"); res << f.gets(*args) }
          end
        end
        r, w = IO.pipe("UTF-16LE:UTF-8")
        r.ungetc("pend")
        th = Thread.new { begin; r.gets(nil); rescue => e; e.message; end }
        Thread.pass until th.stop?
        th.raise("stop")
        res << th.value
        w.write("ab".encode("UTF-16LE").b)
        w.close
        # The interrupted read keeps "pend" (CRuby loses it).
        res << r.read.end_with?("ab")
        res
        "##,
    );
}

/// `replace:` on a stream is a String by `to_str`, and one that cannot
/// be converted is refused where the converter is opened: by the first
/// read or write that needs it (#2892).
#[test]
fn stream_replacement_conversion() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_test_stream_replacement_#{Process.pid}"
        out = path + ".out"
        File.binwrite(path, "a\xFFb")
        $calls = 0
        o = Object.new
        def o.to_str = ($calls += 1; GC.start; "<" + "\u3042".encode("EUC-JP").b.bytesize.to_s + ">")
        bad = Object.new
        def bad.to_str = 1
        rd = {external_encoding: "UTF-8", internal_encoding: "EUC-JP", invalid: :replace}
        wr = {external_encoding: "EUC-JP", undef: :replace}
        reps = [o, bad, 1, :a, nil, "\xFF".b, "\u3042", "\xE3", "a".dup.force_encoding("EMACS-MULE")]
        res = reps.flat_map do |r|
          [-> { File.open(path, "rb", **rd, replace: r) { |io| GC.start; io.read } },
           -> { File.new(path, "rb", **rd, replace: r).gets },
           -> { File.read(path, mode: "rb", **rd, replace: r) },
           -> { File.readlines(path, mode: "rb", **rd, replace: r)[0] },
           -> { l = nil; File.foreach(path, mode: "rb", **rd, replace: r) { |x| l = x }; l },
           -> { IO.popen(["cat", path], "rb", **rd, replace: r) { |io| io.read } },
           -> { a, b = IO.pipe("UTF-8", "EUC-JP", invalid: :replace, replace: r); b << "\xFF"; b.close; a.read },
           -> { File.open(path, "rb") { |io| io.set_encoding("UTF-8", "EUC-JP", invalid: :replace, replace: r); io.read } },
           -> { File.open(path) { |io| io.reopen(path, "rb", **rd, replace: r); io.read } },
           -> { File.open(path) { |io| IO.new(io.fileno, "rb", autoclose: false, **rd, replace: r).read } },
           -> { File.open(out, "wb", **wr, replace: r) { |io| io << "x\u{1F600}" }; File.binread(out) },
           -> { File.write(out, "x\u{1F600}", mode: "wb", **wr, replace: r); File.binread(out) },
          ].map do |f|
            f.().b
          rescue => e
            [e.class, e.message]
          end
        end
        # What the stream keeps is a copy, taken when it is opened.
        rep = +"!"
        res << File.open(path, "rb", **rd, replace: rep) { |io| rep << "?"; io.read }
        File.delete(path, out)
        res << $calls
        "##,
    );
}

/// Characters are read whole in every encoding, malformed bytes one by
/// one, and with an internal encoding as the read converter reads them:
/// an error leaves the bytes that broke the sequence to be read again
/// (#3033).
#[test]
fn getc_of_multibyte_encodings() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_test_getc_encodings_#{Process.pid}"
        texts = {
          "GBK" => "a\u4e2d\u6587\nb", "GB18030" => "a\u4e2d\u3402\u{20000}\nb", "Big5" => "a\u4e2d\u6587\nb",
          "EUC-KR" => "a\ud55c\uae00\nb", "EUC-JP" => "a\u3042\u00e9\uff71\nb", "Shift_JIS" => "a\u3042\uff71\nb",
          "UTF-16LE" => "a\u3042\u{1F600}\nb", "UTF-16BE" => "a\u3042\u{1F600}\nb", "UTF-32BE" => "a\u3042\nb",
          "UTF-8" => "a\u3042\u{1F600}\nb",
        }
        res = []
        texts.each do |enc, s|
          b = s.encode(enc).b
          [b, b[0..-2], b.dup.insert(b.size / 2, "\xFE\x20".b), "\x81\xA1\xE3\xF0a".b, b[1..]].each do |bytes|
            File.binwrite(path, bytes)
            [enc, "#{enc}:UTF-16BE", "#{enc}:UTF-8"].uniq.each do |mode|
              [{}, {invalid: :replace, undef: :replace, replace: "?"}].each do |opts|
                next if !opts.empty? && !mode.include?(":")
                next if mode == "UTF-8:UTF-8"
                open = ->(&f) { File.open(path, "rb:#{mode}", **opts, &f) }
                r = []
                open.() do |io|
                  20.times do
                    c = begin; io.getc; rescue => e; e.message; end
                    break if c.nil?
                    r << c.b
                  end
                end
                r << begin
                  open.() { |io| c = io.getc; d = io.readchar; io.ungetc(d); io.ungetc(c); [io.getc.b, io.gets&.b, io.eof?, io.each_char.map(&:b)] }
                rescue => e
                  e.message
                end
                res << [enc, mode, r]
              end
            end
          end
        end
        File.delete(path)
        res
        "##,
    );
}

/// A stream in an encoding with a state (escape sequences, the byte order
/// of a BOM, a character that may still be composed) is read through one
/// converter from start to end, whatever reads it (#3033).
#[test]
fn reads_through_one_converter() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_test_read_steps_#{Process.pid}"
        text = "\u3042\u3044\n\u3046\u3048\r\n\n\u304a"
        res = []
        {
          "UTF-16" => [text.encode("UTF-16"), "\xFF\xFE".b + text.encode("UTF-16LE").b, "\xFE\xFF\x00a\xDE\x00\x00\x0A\x00b\x00".b],
          "UTF-32" => [text.encode("UTF-32")],
          "ISO-2022-JP" => [text.encode("ISO-2022-JP"), "\e$B$\"$$\n$&\e(Bab\n$&".b, "\e$B$\"\xFF$$$&\e(Bab".b],
          "CP50221" => ["\e(I1\n2\e$B$\"\n\"$\n".b],
          "UTF8-MAC" => ["\u304b\u3099\u304b\ne\u0301e\n", "\u1112\u1161\u11ab\u304b\u3099\u0302x"],
        }.each do |enc, inputs|
          inputs.each do |bytes|
            File.binwrite(path, bytes)
            {
              lines: ->(io) { io.each_line.map(&:b) },
              chomp: ->(io) { io.each_line(chomp: true).map(&:b) },
              limit: ->(io) { r = []; while x = io.gets(3); r << x.b; end; r },
              rest: ->(io) { r = []; while x = io.gets(nil, 4); r << x.b; end; r },
              paragraph: ->(io) { [io.gets("")&.b, io.gets("")&.b] },
              mixed: ->(io) { [io.getc&.b, io.gets&.b, io.getc&.b, io.read.b, io.read, io.eof?] },
              bytes: ->(io) { [io.getc&.b, io.getbyte, io.getbyte, io.eof?] },
              chars: ->(io) { io.each_char.map(&:b) },
              eof: ->(io) { n = 0; until io.eof?; io.getc; n += 1; end; n },
              rewind: ->(io) { io.getc; io.getc; io.rewind; io.gets.b },
              unget: ->(io) { c = io.getc; io.ungetc(c); io.ungetc("\u3042".encode(c.encoding)); [io.gets.b, io.lineno] },
              errors: ->(io) { r = []; 20.times { x = begin; io.gets; rescue => e; e.message; end; break if !x; r << x.b }; r },
            }.each do |name, f|
              [":UTF-8", ":EUC-JP"].each do |int|
                [{}, {invalid: :replace, undef: :replace, replace: "?"}, {universal_newline: true}, {xml: :text}].each do |opts|
                  mode = "#{opts[:universal_newline] ? "r" : "rb"}:#{enc}#{int}"
                  r = begin; File.open(path, mode, **opts, &f); rescue => e; e.message; end
                  res << [name, mode, r]
                end
              end
            end
            res << File.foreach(path, encoding: "#{enc}:UTF-8", invalid: :replace).map(&:b)
            res << File.readlines(path, 5, encoding: "#{enc}:UTF-8", invalid: :replace).map(&:b)
            res << IO.popen(["cat", path], "r:#{enc}:UTF-8", invalid: :replace) { |io| [io.getc.b, io.gets&.b, io.read.b] }
          end
        end
        File.delete(path)
        res
        "##,
    );
}

/// A limit in bytes is rounded up to a whole character of any encoding
/// (#3041).
#[test]
fn gets_limit_keeps_characters_whole() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_test_gets_limit_#{Process.pid}"
        res = {
          "EUC-JP" => "a\u3042\u3044\uff71\n\u3046", "Shift_JIS" => "a\u3042\u3044\uff71\n\u3046",
          "GB18030" => "a\u3402\u{20000}\n\u4e2d", "Big5" => "a\u4e2d\u6587\n\u4e2d", "EUC-KR" => "a\ud55c\uae00\n",
          "UTF-8" => "a\u3042\u{1F600}\n", "UTF-16LE" => "a\u3042\u{1F600}\n", "UTF-32BE" => "a\u3042\n",
          "ISO-8859-1" => "ab\u00e9\n",
        }.map do |enc, s|
          b = s.encode(enc).b
          [b, b[0..-3], b[2..], "\x81\xFE\x82\x30\xA4".b + b].map do |bytes|
            File.binwrite(path, bytes)
            (1..5).map do |n|
              File.open(path, "rb:#{enc}") do |io|
                a = []
                while l = io.gets(n); a << l.b; end
                io.rewind
                while l = io.gets(nil, n); a << l.b; end
                a.concat File.foreach(path, n, mode: "rb:#{enc}").map(&:b)
              end
            end
          end
        end
        File.delete(path)
        res
        "##,
    );
}

/// A line that arrives in several pieces while another thread is alive:
/// each time the read has to wait, what it has read so far is kept
/// (#3042).
#[test]
fn gets_from_a_slow_pipe() {
    run_test_once(
        r##"
        text = "\u3042<b>&\r\n\u3046\"\u3048\n\u304a"
        res = []
        [["UTF-8", nil], ["EUC-JP", nil], ["EUC-JP", "UTF-8"], ["UTF-16LE", "UTF-8"], ["UTF-16", "UTF-8"], ["ISO-2022-JP", "UTF-8"]].each do |ext, int|
          {
            gets: ->(r) { a = []; while x = r.gets; a << x.b; end; a },
            limit: ->(r) { a = []; while x = r.gets(4); a << x.b; end; a },
            mixed: ->(r) { a = [r.getc.b]; while x = r.gets; a << x.b; end; a },
            getc: ->(r) { a = []; while x = r.getc; a << x.b; end; a },
          }.each do |name, f|
            r, w = IO.pipe
            w.binmode
            r.set_encoding(*[ext, int].compact)
            th = Thread.new { text.encode(ext).b.each_char { |c| w.write c; w.flush; sleep 0.0005 }; w.close }
            res << [name, ext, int, f.(r)]
            th.join
            r.close
          end
        end
        res
        "##,
    );
}

/// Lines read with a separator, a limit or in paragraph mode come off the
/// read buffer in bulk: a separator, a character and a `"\r\n"` that lie
/// across the end of the 8 KiB buffer are still one (#3045).
#[test]
fn gets_across_the_read_buffer() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_gets_bulk_#{$$}"
        text = "a!\r\n\u3042!!x\n\n\n\u3044\r\r\nb!\n!\n\u3046\r\n\r\nc"
        res = []
        ["UTF-8", "EUC-JP", "UTF-16LE", "UTF-16BE", "GB18030"].each do |ext|
          unit = ext.start_with?("UTF-16") ? 2 : 1
          (0..24).step(3) do |k|
            File.binwrite(path, ("z" * ((8192 - k) / unit) + text).encode(ext))
            modes = ["rb:#{ext}:#{ext == "UTF-8" ? "UTF-16BE" : "UTF-8"}"]
            modes << "rb:#{ext}" << "rt:#{ext}" if unit == 1
            modes.each do |mode|
              enc = mode[/[^:]+\z/]
              ["!\r\n", "!!", "\n!", "\u3042", "\r", "", nil].each do |sep|
                sep = sep.encode(enc) unless sep.nil? || sep.empty?
                [nil, 5, 8192].each do |limit|
                  sum = 0
                  File.open(path, mode) do |f|
                    n = 0
                    while line = f.gets(*[sep, limit].first(limit ? 2 : 1))
                      n += 1
                      line.b.each_byte { |b| sum = (sum * 31 + b + n) % 1_000_003 } if line.bytesize < 100
                      sum = (sum * 31 + line.bytesize) % 1_000_003
                    end
                    sum = (sum * 31 + f.lineno) % 1_000_003
                  end
                  res << sum
                end
              end
            end
          end
        end
        File.delete(path)
        res
        "##,
    );
}

/// As [`gets_from_a_slow_pipe`], for a separator, a limit and paragraph
/// mode, with the newline conversion and characters `ungetc` left (#3045).
#[test]
fn gets_with_arguments_from_a_slow_pipe() {
    run_test_once(
        r##"
        text = "\n\nab\u3042\r\n\r\n\n\n\u3044!!c\r"
        res = []
        [["UTF-8"], ["EUC-JP"], ["EUC-JP", "UTF-8"], ["UTF-8", { universal_newline: true }], ["UTF-16LE", "UTF-8"]].each do |encs|
          read = encs.grep(String).last
          [["!!"], ["\u3042\r\n"], [""], ["!!", 3], ["", 4], [nil, 5]].each do |sep, *limit|
            sep = sep.encode(read) unless sep.nil? || sep.empty?
            [false, true].each do |unget|
              r, w = IO.pipe
              w.binmode
              r.binmode if encs[0] == "UTF-16LE"
              opts = encs.grep(Hash).first || {}
              r.set_encoding(*encs.grep(String), **opts)
              r.ungetc("\r!\r".encode(read)) if unget
              data = text.encode(encs[0]).b
              th = Thread.new { data.each_char { |c| w.write c; w.flush; sleep 0.0003 }; w.close }
              a = []
              while line = r.gets(sep, *limit)
                a << line.b
              end
              res << [encs.size, sep.to_s.b, limit, unget, a]
              th.join
              r.close
            end
          end
        end
        res
        "##,
    );
}

/// Text mode over an external encoding whose newlines are not the bytes
/// `"\r"` and `"\n"`: they are converted once the text is (#3049).
#[test]
fn text_mode_of_wide_encodings() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_wide_text_mode_#{Process.pid}"
        text = "a\r\nb\rc\n\r\n\r\r\u3042\u0A0D\u0D0A\r"
        res = []
        try = ->(&b) do
          r = b.call
          res << (r.is_a?(Array) ? r.map { |s| s.is_a?(String) ? s.b : s } : r.is_a?(String) ? r.b : r)
        rescue EncodingError => e
          res << [e.class, e.message]
        end
        %w[UTF-16LE:UTF-8 UTF-16BE:UTF-8 UTF-32LE:UTF-8 UTF-16LE:UTF-16BE UTF-16:UTF-8 IBM037:UTF-8].each do |encs|
          ext, int = encs.split(":")
          src = ext == "IBM037" ? text.tr("\u3042\u0A0D\u0D0A", "\u00E9") : text
          [src, "", "\r", "\n\n\nx\r\n\r\ny"].each do |t|
            t = t.encode(ext).b
            [t, t[0..-2]].uniq.each do |data|
              File.binwrite(path, data)
              (data == t ? ["rt:#{encs}"] : ["r+t:#{encs}"]).each do |mode|
                try.() { File.read(path, mode: mode) }
                try.() { File.read(path, mode: mode, xml: :text) }
                try.() { File.read(path, mode: mode, xml: :attr) }
                try.() { File.readlines(path, mode: mode) }
                try.() { File.open(path, mode) { |f| [f.read, f.read, f.gets, f.eof?] } }
                try.() { File.open(path, mode) { |f| f.each_char.to_a } }
                try.() { File.open(path, mode) { |f| [f.getc, f.getc, f.gets, f.getc, f.read] } }
                try.() { File.open(path, mode) { |f| [f.gets, f.pos] } }
                [[], [""], ["b"], [nil], [3], ["", 3], ["\r"]].each do |args|
                  args = args.map { |a| a.is_a?(String) && !a.empty? ? a.encode(int) : a }
                  try.() { File.foreach(path, *args, mode: mode).to_a }
                  try.() { File.open(path, mode) { |f| f.each_line(*args, chomp: true).to_a << f.lineno } }
                  try.() do
                    File.open(path, mode) do |f|
                      f.ungetc("z\r".encode(int))
                      [f.gets(*args), f.gets(*args), f.read]
                    end
                  end
                end
              end
            end
          end
        end
        File.binwrite(path, text.encode("UTF-16BE"))
        [{ universal_newline: true }, { newline: :universal }].each do |opts|
          try.() { File.read(path, mode: "r:UTF-16BE:UTF-8", **opts) }
          try.() { File.read(path, nil, 2, mode: "r:UTF-16BE:UTF-8", **opts) }
          try.() { File.open(path, "r:UTF-16BE:UTF-8", **opts) { |f| f.readlines } }
        end
        r, w = IO.pipe
        r.set_encoding("UTF-16LE:UTF-8", universal_newline: true)
        w.binmode
        data = "a\r\nb\rc\r".encode("UTF-16LE").b
        th = Thread.new { data.each_char { |c| w.write c; w.flush; sleep 0.0005 }; w.close }
        res << r.readlines
        th.join
        r.close
        File.delete(path)
        res
        "##,
    );
}

/// A paragraph the limit cut is followed by the same skip over line feeds
/// as one read to its end, on a stream read a character at a time too.
#[test]
fn gets_paragraph_with_a_limit() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_paragraph_limit_#{Process.pid}"
        res = []
        %w[ISO-2022-JP UTF-8 EUC-JP UTF-16LE].each do |ext|
          File.binwrite(path, "abc\n\n\nb\n\n\ncd\n\n\n\ne\n\n\n\n".encode(ext))
          mode = "rb:#{ext}:UTF-8"
          res << File.foreach(path, "", mode: mode).to_a
          (1..6).each do |limit|
            [false, true].each do |unget|
              File.open(path, mode) do |f|
                f.ungetc("xy\n") if unget
                a = []
                while line = f.gets("", limit)
                  a << line << f.eof?
                end
                res << a << f.lineno
              end
            end
          end
        end
        File.delete(path)
        res
        "##,
    );
}

/// Data that merely waits to be read is no priority data. macOS's poll(2)
/// says it is, for a pipe (#3324).
#[test]
fn a_priority_wait_does_not_take_ordinary_data() {
    run_test_once(
        r##"
            def clock(id) = Process.clock_gettime(id)
            r, w = IO.pipe
            w.syswrite("x")
            res = [r.wait_priority(0), r.wait(IO::PRIORITY, 0)]
            res << r.wait(IO::PRIORITY | IO::READABLE, 0)
            res << w.wait(IO::PRIORITY | IO::WRITABLE, 0)
            # The whole time is waited, and without spinning.
            wall = clock(Process::CLOCK_MONOTONIC)
            cpu = clock(Process::CLOCK_THREAD_CPUTIME_ID)
            res << r.wait_priority(0.3)
            res << (clock(Process::CLOCK_MONOTONIC) - wall >= 0.29)
            res << (clock(Process::CLOCK_THREAD_CPUTIME_ID) - cpu < 0.2)
            # A close ends a wait with no end.
            t = Thread.new do
              r.wait_priority
            rescue IOError => e
              e.message
            end
            sleep 0.15
            res << t.alive?
            r.close
            res << t.value
            res
            "##,
    );
}

/// The wait macOS uses for `IO::PRIORITY`, on every system: here the
/// hangup of a pipe is what poll(2) reports and select(2) does not count.
#[test]
fn single_fd_wait_by_select() {
    let mut globals = Globals::new_test();
    let ios = globals
        .run(
            r#"r, w = IO.pipe
               w.syswrite("x")
               eof, w2 = IO.pipe
               w2.close
               closed, _ = IO.pipe
               closed.close
               late, w3 = IO.pipe
               $wait_by_select_keep = [r, w, eof, closed, late, w3]"#,
            std::path::Path::new("."),
        )
        .unwrap();
    let ios: Vec<Value> = ios.as_array_inner().iter().copied().collect();
    let mut vm = Executor::init(&mut globals, "single_fd_wait_by_select").unwrap();
    let mut wait = |io: usize, events: i32, timeout_ms: Option<u64>| {
        let timeout = timeout_ms.map(std::time::Duration::from_millis);
        wait_io_events_by_select(&mut vm, &mut globals, ios[io], events, timeout)
            .map_err(|err| err.message().to_string())
    };
    let (input, priority, output) = (1, 2, 4);
    // Data, and room for some.
    assert_eq!(wait(0, input | priority, None), Ok(input));
    assert_eq!(wait(0, priority, Some(0)), Ok(0));
    assert_eq!(wait(1, output | priority, None), Ok(output));
    // The hangup is readable, and no reason to spin.
    assert_eq!(wait(2, input | priority, Some(0)), Ok(input));
    let start = std::time::Instant::now();
    assert_eq!(wait(2, priority, Some(250)), Ok(0));
    assert!(start.elapsed() >= std::time::Duration::from_millis(250));
    assert_eq!(
        wait(3, priority, Some(0)),
        Err("closed stream".to_string())
    );
    // What comes during the wait ends it, at once: the descriptor is waited
    // for in two lists, of which macOS's poll(2) knows only the last.
    let fd = ios[5].as_io_inner().fileno().unwrap();
    let start = std::time::Instant::now();
    let writer = std::thread::spawn(move || {
        std::thread::sleep(std::time::Duration::from_millis(50));
        // SAFETY: one byte from a valid buffer, to a descriptor that
        // stays open until this thread is joined.
        unsafe { libc::write(fd, b"y".as_ptr().cast(), 1) }
    });
    assert_eq!(wait(4, input | priority, Some(20_000)), Ok(input));
    assert!(start.elapsed() < std::time::Duration::from_secs(10));
    assert_eq!(writer.join().unwrap(), 1);
}

/// `IO.select` with one stream on more than one list ends when the data
/// comes (on macOS it waited for the whole timeout).
#[test]
fn select_with_a_stream_on_two_lists() {
    run_test_once(
        r##"
            r, w = IO.pipe
            t = Thread.new { sleep 0.05; w.syswrite("x") }
            start = Process.clock_gettime(Process::CLOCK_MONOTONIC)
            res = IO.select([r], nil, [r], 20)
            t.join
            [res == [[r], [], []], Process.clock_gettime(Process::CLOCK_MONOTONIC) - start < 10]
            "##,
    );
}

/// The end of a pipe, a broken one, and what `IO#wait` and its relatives
/// answer when something else than what was asked for is ready (#3330).
/// poll(2) judges on Linux and select(2) on macOS, so the answers are the
/// ones of the CRuby at hand.
#[test]
fn wait_at_the_end_of_a_pipe() {
    run_test_once_live(
        r##"
            def all(io)
              one = ->(&b) { v = b.call; v.equal?(io) ? :io : v }
              res = [1, 2, 4, 3, 5, 6, 7].map { |m| one.() { io.wait(m, 0) } }
              res += %i[r w rw].map { |m| one.() { io.wait(m, 0) } }
              res << one.() { io.wait(0) }
              %i[wait_readable wait_writable wait_priority].each do |m|
                res << begin
                  one.() { io.__send__(m, 0) }
                rescue IOError => e
                  e.message
                end
              end
              res
            end
            res = []
            r, w = IO.pipe
            res << all(r) << all(w)
            w.syswrite("x")
            res << all(r)
            w.close
            res << all(r)
            r.read
            res << all(r)
            r, w = IO.pipe
            r.close
            res << all(w)
            r, w = IO.pipe
            w.write_nonblock("x" * 65536) until !w.wait_writable(0)
            res << all(w)
            io = IO.popen("exit")
            io.wait_readable
            res << all(io)
            # The end ends a wait with no end.
            r, w = IO.pipe
            t = Thread.new { sleep 0.05; w.close }
            res << r.wait(IO::READABLE, nil) << r.wait_readable.equal?(r)
            t.join
            res
            "##,
    );
}

/// A two-way `popen` has two descriptors, and a wait for both events looks
/// at both. (CRuby looks at the reading side only.)
#[test]
fn wait_on_both_sides_of_a_popen() {
    run_test_no_result_check(
        r##"
            io = IO.popen("cat", "r+")
            raise unless io.wait(IO::WRITABLE, 0) == IO::WRITABLE
            raise unless io.wait(IO::READABLE | IO::WRITABLE, 0) == IO::WRITABLE
            io.write "x"
            io.flush
            raise unless io.wait(IO::READABLE, 10) == IO::READABLE
            raise unless io.wait(IO::READABLE | IO::WRITABLE, 0) == IO::READABLE | IO::WRITABLE
            raise unless io.wait_writable(0).equal?(io)
            io.close
            "##,
    );
}

/// `IO#timeout` bounds the waits of reads and writes and of `IO#wait`
/// without a timeout (#3335).
#[test]
fn io_timeout_bounds_every_wait() {
    run_test_once(
        r##"
            def got
              v = yield
              IO === v ? :io : v
            rescue IOError => e
              [e.class, e.message]
            end
            res = []
            reads = [[:read], [:read, 3], [:gets], [:getc], [:getbyte], [:readline], [:readlines],
                     [:readchar], [:readbyte], [:eof?], [:each_line], [:each_char], [:each_byte],
                     [:wait], [:wait_readable], [:wait_priority], [:wait, 1, nil], [:wait, :r]]
            reads.each do |m, *args|
              [0, 0.01].each do |timeout|
                r, w = IO.pipe
                r.timeout = timeout
                res << [m, got { r.__send__(m, *args) {} }]
              end
            end
            # A read that got a part, and one whose parts come in time.
            r, w = IO.pipe
            r.timeout = 0.01
            w.syswrite("ab")
            res << got { r.read(3) }
            r, w = IO.pipe
            r.timeout = 5
            t = Thread.new { 3.times { sleep 0.01; w.syswrite("a") }; w.close }
            res << got { r.read }
            t.join
            big = "x" * 300_000
            [[:write, big], [:<<, big], [:print, big], [:puts, big], [:printf, "%s", big]].each do |m, *args|
              r, w = IO.pipe
              w.timeout = 0.01
              res << [m, got { w.__send__(m, *args) }]
              w.timeout = nil
              w.close
            end
            r, w = IO.pipe
            w.timeout = 0.01
            res << got { loop { w.syswrite(big) } }
            res << got { w.wait_writable }
            # The copy has the timeout; a stream reopened keeps its own.
            r, w = IO.pipe
            r.timeout = 0.01
            res << got { r.dup.gets }
            f = File.open("/dev/null")
            f.reopen(r)
            res << f.timeout << got { f.wait_readable(0) }
            r.reopen(IO.pipe[0])
            res << r.timeout << got { r.gets }
            r.timeout = nil
            res << got { r.wait_readable(0) }
            res
            "##,
    );
}

/// What a stream has buffered is written out by more operations than
/// `flush`: each waits for room in a full pipe (#3338), and no longer than
/// `IO#timeout` says.
#[test]
fn operations_that_flush_wait_for_room() {
    run_test_once(
        r##"
            ops = {
              flush: ->(w) { w.flush },
              fsync: ->(w) { w.fsync },
              fdatasync: ->(w) { w.fdatasync },
              seek: ->(w) { w.seek(0) },
              pos: ->(w) { w.pos },
              write_nonblock: ->(w) { w.write_nonblock("b") },
              reopen: ->(w) { w.reopen("/dev/null") },
              reopen_io: ->(w) { w.reopen(File.open("/dev/null", "w")) },
              reopened_to: ->(w) { File.open("/dev/null", "w").reopen(w) },
              copy_stream: ->(w) { IO.copy_stream(File.open("/dev/null"), w) },
              dup: ->(w) { w.dup },
              close: ->(w) { w.close },
            }
            ops.map do |name, op|
              [0.01, nil].map do |timeout|
                r, w = IO.pipe
                w.sync = false
                nil until w.write_nonblock("x" * 4096, exception: false) == :wait_writable
                w.write "tail"
                w.timeout = timeout
                reader = Thread.new { sleep 0.03; r.readpartial(100_000).size > 0 } unless timeout
                got = begin
                  op.(w)
                  :done
                rescue SystemCallError, IOError => e
                  # `fsync` of a pipe is EINVAL on Linux and ENOTSUP on macOS.
                  SystemCallError === e ? :syserr : [e.class, e.message]
                end
                [name, got, reader&.value]
              end
            end
            "##,
    );
}
