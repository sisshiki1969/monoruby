use crate::tests::*;

/// A fresh two-file walk for each expression: `f1` holds "A1\nA2\n",
/// `f2` holds "B1\nB2\n", and `a` is `ARGF.class.new(f1, f2)`.
fn with_two_files(body: &str) -> String {
    format!(
        r#"
            require 'tmpdir'
            f1 = File.join(Dir.tmpdir, "argf_t1_#{{Process.pid}}_#{{rand(100000)}}.txt")
            f2 = File.join(Dir.tmpdir, "argf_t2_#{{Process.pid}}_#{{rand(100000)}}.txt")
            File.write(f1, "A1\nA2\n"); File.write(f2, "B1\nB2\n")
            begin
              a = ARGF.class.new(f1, f2)
              {body}
            ensure
              File.unlink(f1, f2) rescue nil
            end
            "#
    )
}

#[test]
fn argf_gets_family() {
    run_test_once(&with_two_files(
        r#"
            r = []
            r << a.gets
            r << a.gets("2\n")
            r << a.gets(nil)
            r << a.gets
            b = ARGF.class.new(f1, f2)
            r << b.gets(3)
            r << b.gets("1", 1)
            r << b.gets(chomp: true)
            r << ARGF.class.new(f1).read(2).encoding.to_s
            c = ARGF.class.new(f1)
            r << c.readline
            c.read
            r << (begin; c.readline; rescue EOFError => e; e.message; end)
            r
            "#,
    ));
}

#[test]
fn argf_readlines_each_line() {
    run_test_once(&with_two_files(
        r#"
            r = []
            r << a.readlines
            b = ARGF.class.new(f1, f2)
            r << b.readlines("1\n", chomp: true)
            c = ARGF.class.new(f1, f2)
            acc = []
            ret = c.each_line { |l| acc << l }
            r << acc
            r << ret.equal?(c)
            d = ARGF.class.new(f1)
            e = d.each_line
            r << e.class.to_s
            r << e.to_a
            r << ARGF.class.new(f1).to_a
            r << ARGF.class.new(f1).each_line("1\n").to_a
            r
            "#,
    ));
}

#[test]
fn argf_read_partial_nonblock() {
    run_test_once(&with_two_files(
        r#"
            r = []
            r << a.read(2)
            r << a.read
            b = ARGF.class.new(f1, f2)
            r << b.read(7)          # spans the file boundary
            r << b.read
            r << b.read             # exhausted -> nil
            r << ARGF.class.new(f1).read(0)
            buf = +"zz"
            r << [ARGF.class.new(f1).read(3, buf), buf]
            r << (begin; ARGF.class.new(f1).read(-1); rescue ArgumentError => e; e.message; end)
            c = ARGF.class.new(f1, f2)
            r << c.readpartial(100)
            r << c.readpartial(100) # EOF of f1, more files -> ""
            r << c.readpartial(100)
            r << (begin; c.readpartial(100); rescue EOFError => e; e.message; end)
            d = ARGF.class.new(f1)
            r << d.read_nonblock(2)
            rbuf = +"ww"
            r << [d.read_nonblock(100, rbuf), rbuf]
            r << (begin; d.read_nonblock(4); rescue EOFError => e; e.message; end)
            r
            "#,
    ));
}

#[test]
fn argf_char_byte_readers() {
    run_test_once(&with_two_files(
        r#"
            r = []
            r << a.getc
            r << a.getbyte
            r << a.readchar
            r << a.readbyte
            b = ARGF.class.new(f1)
            b.read
            r << b.getc
            r << b.getbyte
            r << (begin; b.readchar; rescue EOFError => e; e.message; end)
            c = ARGF.class.new(f1, f2)
            bytes = []; c.each_byte { |x| bytes << x }
            r << bytes
            d = ARGF.class.new(f1)
            chars = []; d.each_char { |x| chars << x }
            r << chars
            e = ARGF.class.new(f1)
            cps = []; e.each_codepoint { |x| cps << x }
            r << cps
            r << ARGF.class.new(f1).each_byte.first(3)
            r << ARGF.class.new(f1).each_char.class.to_s
            r
            "#,
    ));
}

#[test]
fn argf_positioning() {
    run_test_once(&with_two_files(
        r#"
            r = []
            r << a.pos
            r << a.read(2)
            r << a.tell
            a.pos = 0
            r << a.gets
            a.seek(3)
            r << a.gets
            a.seek(0, IO::SEEK_END)
            r << a.gets           # rolls to f2
            a.rewind
            r << a.gets
            b = ARGF.class.new(f1)
            b.read
            r << (begin; b.pos; rescue ArgumentError => e; e.message; end)
            r << (begin; b.seek(0); rescue ArgumentError => e; e.message; end)
            r << (begin; b.rewind; rescue ArgumentError => e; e.message; end)
            r << (begin; b.fileno; rescue ArgumentError => e; e.message; end)
            r << (begin; b.eof?; rescue IOError => e; e.message; end)
            r
            "#,
    ));
}

#[test]
fn argf_lineno_rewind_and_state() {
    run_test_once(&with_two_files(
        r#"
            r = []
            a.gets
            r << a.lineno
            a.rewind
            r << a.lineno
            a.lineno = 7
            r << a.lineno
            a.gets
            r << a.lineno
            b = ARGF.class.new(f1, f2)
            r << b.eof?
            b.gets; b.gets
            r << b.eof?
            b.gets
            r << b.eof?
            c = ARGF.class.new(f1, f2)
            io = c.to_io
            r << io.class.to_s
            c.close
            r << io.closed?
            r << c.close.equal?(c)
            d = ARGF.class.new(f1, f2)
            r << d.getc
            d.skip
            r << d.getc
            r
            "#,
    ));
}

#[test]
fn argf_identity_and_filename() {
    run_test_once(&with_two_files(
        r#"
            r = []
            r << (a.filename == f1)
            r << (a.path == f1)
            r << (a.gets; a.filename == f1)
            2.times { a.gets }
            r << (a.filename == f2)
            r << a.argv
            r << a.to_s
            r << a.inspect
            r << (a.fileno.is_a?(Integer))
            r << (a.file.is_a?(File))
            r << ARGF.class.new(f1).to_i.is_a?(Integer)
            r
            "#,
    ));
}

#[test]
fn argf_encodings_and_modes() {
    run_test_once(&with_two_files(
        r#"
            r = []
            r << a.binmode?
            a.binmode
            r << a.binmode?
            r << a.gets.encoding.to_s
            b = ARGF.class.new(f1, f2)
            b.set_encoding("US-ASCII")
            r << b.gets.encoding.to_s
            b.gets; b.gets            # roll into f2
            r << b.gets.encoding.to_s # remembered across files
            c = ARGF.class.new(f1)
            r << (c.external_encoding == Encoding.default_external)
            r << (c.internal_encoding == Encoding.default_external)
            c.gets
            r << c.internal_encoding
            ie = ARGF.class.new(f1)
            ie.set_encoding("UTF-8", "UTF-16")
            r << ie.internal_encoding.to_s
            r << c.inplace_mode
            c.inplace_mode = ".bak"
            r << c.inplace_mode
            c.inplace_mode = nil
            r << c.inplace_mode
            r << (begin; c.inplace_mode = 1; rescue TypeError => e; e.message; end)
            r
            "#,
    ));
}

#[test]
fn file_read_and_readlines_args() {
    run_test_once(
        r#"
            require 'tmpdir'
            f = File.join(Dir.tmpdir, "file_read_args_#{Process.pid}.txt")
            File.write(f, "para1a\npara1b\n\npara2\n")
            begin
              r = []
              r << File.read(f)
              r << File.read(f, 4)
              r << File.read(f, 4).encoding.to_s
              r << File.read(f, 4, 2)
              r << File.read(f, nil, 7)
              r << File.read(f, 1000)
              r << File.read(f, 4, 1000)
              r << File.read(f, encoding: "US-ASCII").encoding.to_s
              r << File.readlines(f)
              r << File.readlines(f, "a\n")
              r << File.readlines(f, nil)
              r << File.readlines(f, chomp: true)
              r << File.readlines(f, "")            # paragraph mode
              r << File.readlines(f, "1", 2)
              r
            ensure
              File.unlink(f) rescue nil
            end
            "#,
    );
}
/// `$stdin` reassigned to something that is not an IO: ARGF forwards
/// the read to it, through its public `gets` / `readline` /
/// `readlines` / `each_line` with the arguments as given (CRuby 4.0),
/// and `ARGF.class.new` with no arguments reads `$stdin` rather than
/// the process's ARGV.
#[test]
fn argf_forwards_to_a_non_io_stdin() {
    run_test_once(
        r#"
            require "stringio"
            class Stdin
              attr_reader :calls
              def initialize(s) = (@io = StringIO.new(s); @calls = [])
              def gets(*a, **kw) = (@calls << [:gets, a, kw]; @io.gets(*a, **kw))
              def readline(*a, **kw) = (@calls << [:readline, a, kw]; @io.readline(*a, **kw))
              def readlines(*a, **kw) = (@calls << [:readlines, a, kw]; @io.readlines(*a, **kw))
              def each_line(*a, **kw, &b) = (@calls << [:each_line, a, kw]; @io.each_line(*a, **kw, &b); self)
              private def secret = nil
            end
            saved = $stdin
            r = []
            begin
              $stdin = Stdin.new("a\nb\n")
              argf = ARGF.class.new
              r << argf.gets << argf.lineno << $. << argf.gets("\n", 1, chomp: true) << argf.gets << argf.gets << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              argf = ARGF.class.new
              r << argf.readline("\n", 1, chomp: true) << argf.readline << (begin; argf.readline; rescue EOFError => e; e.class; end) << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              r << ARGF.class.new.readlines("\n", 1, chomp: true) << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              lines = []
              ARGF.class.new.each_line("\n", 1, chomp: true) { |l| lines << l }
              r << lines << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              r << ARGF.class.new.each_line(chomp: true).to_a
              $stdin = Stdin.new("a\nb\n")
              r << ARGF.class.new.each_line("\n", 1, chomp: true).to_a << $stdin.calls
              $stdin = Stdin.new("k1\nk2\n")
              r << Kernel.gets << $_ << gets << gets << $stdin.calls
              only_gets = Object.new
              def only_gets.gets(*) = "line\n"
              $stdin = only_gets
              r << (begin; ARGF.class.new.readline; rescue NoMethodError => e; e.class; end)
              r << (begin; ARGF.class.new.readlines; rescue NoMethodError => e; e.class; end)
              $stdin = Object.new
              r << (begin; ARGF.class.new.gets; rescue NoMethodError => e; e.class; end)
            ensure
              $stdin = saved
            end
            r
            "#,
    );
}

/// `StringIO#gets` and friends take `chomp:`.
#[test]
fn stringio_chomp_keyword() {
    run_test_once(
        r#"
            require "stringio"
            s = StringIO.new("a\r\nbb\n\ncc")
            [s.gets(chomp: true), s.gets("", chomp: true), s.gets(chomp: true), s.gets(chomp: true),
             StringIO.new("a\nb\n").readlines(chomp: true), StringIO.new("abc\nde\n").readlines("\n", 2, chomp: true),
             StringIO.new("a\nb\n").each_line(chomp: true).to_a, StringIO.new("a\nb\n").readline(chomp: true),
             StringIO.new("a\nb").gets(nil, chomp: true)]
            "#,
    );
}

/// `ARGF.readlines` keeps the lines it has read rooted while a Ruby
/// `File#close` collects at each switch to the next file.
#[test]
fn argf_readlines_lines_survive_gc_in_close() {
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
            paths = 3.times.map { |i| "/tmp/monoruby_test_argf_readlines_gc_#{Process.pid}_#{rand(100000)}_#{i}" }
            paths.each_with_index { |pa, i| File.write(pa, "file #{i} line one with some length\nfile #{i} line two with some length\n") }
            begin
              3.times.map { ARGF.class.new(*paths).readlines }.uniq
            ensure
              paths.each { File.unlink(_1) }
            end
            "##,
    );
}

/// `ARGF#read` / `#readpartial` / `#read_nonblock` keep the String they
/// read rooted while the buffer's `to_str` collects.
#[test]
fn argf_read_outbuf_survives_gc_in_to_str() {
    run_test_once(
        r##"
            class GCBuf
              def to_str
                GC.start
                $junk = Array.new(2_000) { [_1] }
                String.new("buffer")
              end
            end
            path = "/tmp/monoruby_test_argf_outbuf_gc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "hello world, this is the content of the file which is long enough\n" * 3)
            begin
              [
                3.times.map { ARGF.class.new(path).read(nil, GCBuf.new) }.map(&:size).uniq,
                3.times.map { ARGF.class.new(path).read(20, GCBuf.new) }.uniq,
                3.times.map { ARGF.class.new(path).readpartial(30, GCBuf.new) }.uniq,
                3.times.map { ARGF.class.new(path).read_nonblock(30, GCBuf.new) }.uniq,
              ]
            ensure
              File.unlink(path)
            end
            "##,
    );
}

/// In-place editing moves on to the next file after closing the
/// previous output; the file name taken off the queue must survive a
/// collection in that `close`.
#[test]
fn argf_inplace_name_survives_gc_in_close() {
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
            dir = "/tmp/monoruby_test_argf_inplace_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            begin
              3.times.map do |k|
                paths = 2.times.map { |i| "#{dir}/file_with_a_long_enough_name_#{k}_#{i}.txt" }
                paths.each { File.write(_1, "content of #{File.basename(_1)}\n") }
                a = ARGF.class.new(*paths.map { _1.dup })
                a.inplace_mode = ".bak"
                names = []
                begin
                  while (line = a.gets)
                    names << File.basename(a.filename)
                    print line.upcase
                  end
                ensure
                  $stdout = STDOUT
                end
                [names, paths.map { File.read(_1) == File.read(_1 + ".bak").upcase }]
              end
            ensure
              Dir.children(dir).each { File.unlink(File.join(dir, _1)) }
              Dir.rmdir(dir)
            end
            "##,
    );
}

/// The file name the walk takes off the queue is held only by ARGF's
/// own code while `File.open` opens it, and becomes `ARGF.filename`
/// after that; a Ruby `File.open` that drops its parameter and
/// collects must not free it in between. CRuby opens the file without
/// calling `File.open`, so the wrapper only runs here.
#[test]
fn argf_filename_survives_gc_in_file_open() {
    run_test_once(
        r##"
            class << File
              alias __argf_gc_orig_open open
              def open(name, *rest, **kw, &blk)
                name = String.new(name)
                GC.start
                $junk = Array.new(2_000) { [_1] }
                __argf_gc_orig_open(name, *rest, **kw, &blk)
              end
            end
            dir = "/tmp/monoruby_test_argf_name_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            paths = 3.times.map { |i| "#{dir}/file_with_a_long_enough_name_#{i}.txt" }
            paths.each_with_index { |pa, i| File.write(pa, "line #{i}\n") }
            begin
              3.times.map do
                a = ARGF.class.new(*paths.map { _1 + "" })
                names = []
                while (line = a.gets)
                  names << [File.basename(a.filename), line]
                end
                names << File.basename(a.filename)
              end.uniq
            ensure
              Dir.children(dir).each { File.unlink(File.join(dir, _1)) }
              Dir.rmdir(dir)
            end
            "##,
    );
}

/// Moving to the next file of an in-place walk closes the previous
/// file's output, which is then referenced only by the walk; a
/// collection in a Ruby `close` must not free what the walk still
/// reads. At the end the last output stays `$stdout`, open (#2174).
#[test]
fn argf_inplace_output_close_survives_gc() {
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
            class Sink
              attr_reader :buf
              def initialize = @buf = +""
              def write(*a) = a.sum { |s| @buf << s.to_s; s.to_s.bytesize }
            end
            dir = "/tmp/monoruby_test_argf_inplace_stdout_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            begin
              paths = 3.times.map do |k|
                path = "#{dir}/file_with_a_long_enough_name_#{k}.txt"
                File.write(path, "line #{k}\n")
                path
              end
              sink = Sink.new
              $stdout = sink
              a = ARGF.class.new(*paths)
              a.inplace_mode = ".bak"
              while (line = a.gets)
                print line.upcase
              end
              last = $stdout
              print "after\n"
              $stdout = STDOUT
              r = [last.class, last.closed?, sink.buf]
              last.close
              r + paths.map { [File.read(_1), File.read(_1 + ".bak")] }
            ensure
              $stdout = STDOUT
              Dir.children(dir).each { File.unlink(File.join(dir, _1)) }
              Dir.rmdir(dir)
            end
            "##,
    );
}

/// `ARGF#readpartial` at the end of the last file closes the stream
/// and then raises the stream's EOFError again; one a Ruby
/// `readpartial` raised must survive a collection in that `close`.
/// Not compared with CRuby, whose ARGF calls its own `io_getpartial`
/// rather than a Ruby `readpartial`, and raises an EOFError of its own.
#[test]
fn argf_readpartial_eof_error_survives_gc_in_close() {
    let ok = run_test_no_result_check(
        r##"
            module RP
              def readpartial(*a)
                super
              rescue EOFError
                raise EOFError, "custom eof " + "!" * 30
              end
            end
            module CloseGC
              def close
                r = super
                GC.start
                $junk = Array.new(2_000) { [_1] }
                r
              end
            end
            File.prepend(RP)
            File.prepend(CloseGC)
            path = "/tmp/monoruby_test_argf_eof_gc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "abc")
            begin
              res = 3.times.map do
                a = ARGF.class.new(path)
                x = a.readpartial(100)
                y = begin; a.readpartial(100); rescue EOFError => e; [e.class, e.message]; end
                [x, y]
              end.uniq
              res == [["abc", [EOFError, "custom eof " + "!" * 30]]]
            ensure
              File.unlink(path)
            end
            "##,
    );
    assert_eq!(
        ok,
        crate::Value::bool(true),
        "either the EOFError a Ruby `File#readpartial` raised did not survive \
             the collection in `close`, or ARGF no longer calls a Ruby \
             `readpartial` and this test needs another way to raise one"
    );
}

/// ARGF reads its files with their encodings: `read` converts once, and
/// lines and characters come out as from the file itself (#3033, #3041).
#[test]
fn argf_reads_converted_files() {
    run_test_once(&with_two_files(
        r##"
              text = "\u3042\u3044\n\u3046\u3048\n\n\u304a"
              r = []
              %w[EUC-JP UTF-16LE UTF-16 ISO-2022-JP UTF-8].each do |ext|
                [f1, f2].each { |f| File.binwrite(f, text.encode(ext)) }
                [nil, "UTF-8", "EUC-JP"].each do |int|
                  next if ext.start_with?("UTF-16", "ISO") && !int
                  {
                    read: ->(a) { s = a.read; [s.b, s.encoding.to_s] },
                    gets: ->(a) { l = []; while x = a.gets; l << x.b << a.lineno << $.; end; l },
                    limit: ->(a) { l = []; while x = a.gets(3); l << x.b << a.lineno; end; l },
                    chomp: ->(a) { a.each_line(chomp: true).map(&:b) },
                    chars: ->(a) { a.each_char.map(&:b) },
                    mixed: ->(a) { [a.getc.b, a.gets.b, a.getc.b, a.gets.b, a.eof?] },
                  }.each do |name, f|
                    a = ARGF.class.new(f1, f2)
                    a.set_encoding([ext, int].compact.join(":"))
                    r << [name, ext, int, f.(a)]
                  end
                end
              end
              r
        "##,
    ));
}

/// `Kernel#gets`, `#readline` and `#readlines` take the arguments of
/// ARGF's and set the caller's `$_` (#3043).
#[test]
fn kernel_gets_arguments() {
    run_test_once(&with_two_files(
        r##"
              File.write(f1, "a\u3042b\n\ncd\nef\n\ngh\n")
              # Each block reads its files to the end: past it is $stdin.
              r = []
              run = ->(&b) { ARGV.replace([f1, f2]); b.() }
              r << run.() { [gets(2), $_, gets(nil), gets, readlines(nil)] }
              r << run.() { [gets(chomp: true), $_, readline(3), $_, readlines(2)] }
              r << run.() { [gets("b", chomp: true), readline("", chomp: true), $_, readline, readlines(chomp: true)] }
              r << run.() { readlines("b", 3) }
              r << run.() { [gets("", 100), gets(0), Kernel.gets, Kernel.readline(chomp: true), Kernel.readlines(chomp: true)] }
              r << run.() { [[1, 2, 3], ["a", "b"]].map { |a| begin; gets(*a); rescue => e; e.class; end } + readlines }
              def ARGF.gets(*a, **k) = [a, k]
              r << gets << gets(1, chomp: true)
              ARGF.singleton_class.remove_method(:gets)
              require "stringio"
              begin
                $stdin = StringIO.new("abc\ndef\nghi\n")
                ARGV.clear
                r << [gets(2), gets(chomp: true), readline(1), $_, readlines]
              ensure
                $stdin = STDIN
              end
              r
        "##,
    ));
}

/// #3044: without names, `$stdin` is looked at again by each read, and an
/// end of file does not end the walk. A name put into `ARGV` does.
#[test]
fn argf_follows_a_reassigned_stdin() {
    run_test_once(&with_two_files(
        r#"
            require "stringio"
            err = ->(&b) { begin; b.call; rescue StandardError => e; [e.class, e.message]; end }
            old = $stdin
            r = []
            begin
              $stdin = File.open(f1)
              a = ARGF.class.new
              r << a.gets << a.filename
              $stdin = StringIO.new("s1\ns2\n")
              r << a.gets << a.read(2) << a.getc << a.getbyte << a.eof?
              r << a.gets << a.gets << err.() { a.readline } << a.read << a.read(1) << a.eof? << a.closed?
              $stdin = File.open(f2)
              r << a.file.equal?($stdin) << a.gets << a.readpartial(9) << err.() { a.readpartial(9) }
              r << a.read_nonblock(1, exception: false) << a.gets << a.getc
              $stdin = StringIO.new("t1\n")
              r << a.read
              # On to the names of ARGV, and over after them.
              a.argv << f1
              r << a.filename.equal?(a.filename) << a.gets << a.readlines
              a.argv << f2
              r << a.read << a.read << a.read(0) << a.gets
              # What reads all there is ends the walk, unless it is left early.
              b = ARGF.class.new
              $stdin = StringIO.new("u1\nu2\nu3\n")
              b.each_line { |l| r << l; break }
              r << b.gets
              b.each_line { |l| r << l; $stdin = File.open(f1) }
              r << b.gets
              c = ARGF.class.new
              c.each_char { |x| r << x }
              r << c.gets << c.eof?
              $stdin = File.open(f2)
              r << c.gets << c.read
              d = ARGF.class.new
              r << d.readlines
              $stdin = StringIO.new("v\n")
              r << d.readlines << d.readlines
              $stdin = File.open(f1)
              r << d.gets
            ensure
              $stdin = old
            end
            r
            "#,
    ));
}

/// `ARGF.read` of a `$stdin` that is no IO, in the encoding it answers in.
#[test]
fn argf_read_of_a_non_io_stdin() {
    run_test_once(
        r#"
            require "stringio"
            old = $stdin
            r = []
            begin
              [nil, 3, 99, 0].each do |len|
                ["ab\ncd\n", "", "\u3044\n".encode("EUC-JP")].each do |text|
                  $stdin = StringIO.new(text)
                  a = ARGF.class.new
                  2.times { s = a.read(len); r << s&.bytes << s&.encoding.to_s }
                end
              end
              $stdin = StringIO.new("xyz")
              buf = +"old"
              r << ARGF.class.new.read(2, buf) << buf
            ensure
              $stdin = old
            end
            r
            "#,
    );
}

/// `close` closes the stream the next read would take, starts the line
/// count over and leaves `$stdin` alone; `read(0)` and `filename` look for
/// a stream too.
#[test]
fn argf_close_read0_and_filename_take_the_next_stream() {
    run_test_once(&with_two_files(
        r#"
            r = [a.close.equal?(a), a.gets, a.lineno, a.close.lineno, a.gets, a.read(0)]
            b = ARGF.class.new(f1, f2)
            r << (b.filename == f1) << b.argv.size << b.read(0) << b.read.size << b.read(0)
            c = ARGF.class.new(f1, f2)
            c.read(6)
            r << c.read_nonblock(9, exception: false).encoding.to_s << c.gets
            d = ARGF.class.new(f1)
            d.read(6)
            r << d.read_nonblock(9, exception: false) << d.gets
            r
            "#,
    ));
}
