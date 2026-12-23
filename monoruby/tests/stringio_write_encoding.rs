// StringIO#write of a string in another encoding than the buffer's
// (#2622). stringio.c calls `rb_str_modify` on the buffer before every
// write, which drops its code range, and `rb_str_buf_append` then has to
// settle the encodings without it: a 7-bit piece never asks for it.
use monoruby::tests::*;

#[test]
fn stringio_write_across_encodings() {
    run_test(
        r##"
        require "stringio"
        res = []
        pieces = ["abc", "\u3042", "\xff".b, "de".encode("US-ASCII"), "\xa4\xa2".dup.force_encoding("EUC-JP"), ""]
        ["US-ASCII", "UTF-8", "BINARY", "EUC-JP", "ISO-8859-1"].each do |enc|
          pieces.each do |first|
            pieces.each do |second|
              io = StringIO.new(String.new(encoding: enc))
              row = [enc, first.encoding.to_s, first.b, second.encoding.to_s, second.b]
              begin
                row << io.write(first)
                row << io.write("xyz")
                row << io.write(second)
                row << io.write("xyz")
                s = io.string
                row << s.b << s.encoding.to_s << s.valid_encoding? << s.ascii_only? << io.pos
              rescue => e
                row << e.class.to_s
              end
              res << row
            end
          end
        end
        res
        "##,
    );
}

#[test]
fn stringio_write_many_pieces_in_another_encoding() {
    run_test(
        r##"
        require "stringio"
        io = StringIO.new(String.new(encoding: "US-ASCII"))
        500.times { |i| io.write("abcde"); io << i; io.print("-"); io.puts("x") }
        s = io.string
        io2 = StringIO.new(String.new(encoding: "US-ASCII"))
        200.times { io2.write("abcde") }
        io2.write("\u3042")
        200.times { io2.write("abcde") }
        t = io2.string
        [s.bytesize, s.encoding.to_s, s.ascii_only?, s.sum, t.bytesize, t.encoding.to_s, t.valid_encoding?, t.ascii_only?, t.size]
        "##,
    );
}

#[test]
fn string_append_after_the_code_range_was_dropped() {
    run_test(
        r##"
        res = []
        ["abc", "\u3042", "\xff".b, ""].each do |piece|
          ["abc", "\xff", ""].each do |start|
            s = String.new(start, encoding: "US-ASCII")
            s.force_encoding("BINARY").force_encoding("US-ASCII")
            res << begin
              s << piece
              [s.b, s.encoding.to_s, s.valid_encoding?]
            rescue => e
              e.class.to_s
            end
            s = String.new(encoding: "UTF-8")
            s.append_as_bytes(start)
            res << begin
              s << piece.dup.force_encoding("ISO-8859-1")
              [s.b, s.encoding.to_s, s.valid_encoding?]
            rescue => e
              e.class.to_s
            end
          end
        end
        res
        "##,
    );
}

// The JIT's inline `String#<<` takes a 7-bit piece in another
// ASCII-compatible encoding whatever the receiver's cached range is:
// uncached (dropped by `force_encoding`), broken or valid.
#[test]
fn jit_string_shl_mixed_encoding_with_an_uncached_receiver() {
    run_test(
        r##"
        def app(s, piece)
          s << piece
        end
        def fill(start, enc, piece, n)
          s = String.new(start, capacity: 4096)
          s.force_encoding("BINARY").force_encoding(enc)
          i = 0
          while i < n
            app(s, piece)
            i += 1
          end
          [s.bytesize, s.encoding.to_s, s.valid_encoding?, s.ascii_only?, s.b[-7, 7]]
        end
        res = []
        [["abc", "US-ASCII"], ["\xff", "US-ASCII"], ["\xff", "UTF-8"], ["\u3042", "UTF-8"], ["\xff", "BINARY"], ["", "US-ASCII"]].each do |start, enc|
          ["de", "de".encode("US-ASCII"), "de".b].each do |piece|
            res << fill(start, enc, piece, 300)
          end
        end
        res
        "##,
    );
}

// The default record separator of a buffer that is not ASCII-compatible
// (#2601): stringio.c builds it with `rb_str_buf_cat_ascii`, which has to
// append "\n" as a character of the buffer's encoding, not as one byte.
#[test]
fn stringio_lines_of_a_wide_buffer() {
    run_test(
        r##"
        require "stringio"
        res = []
        ["UTF-16LE", "UTF-16BE", "UTF-32LE", "UTF-32BE"].each do |enc|
          src = "line1\nl\u0a0a2\n\nlast".encode(enc)
          io = StringIO.new(src)
          a = io.gets
          res << [enc, a.b, a.encoding.to_s, a.valid_encoding?, io.pos, io.lineno]
          res << io.gets.b << io.gets.b << io.gets.b << io.gets
          res << StringIO.new(src).each_line.map(&:b)
          res << StringIO.new(src).readlines.map(&:b)
          res << StringIO.new(src).each_line(chomp: true).map(&:b)
          res << StringIO.new(src).readlines(7).map(&:b)
          res << StringIO.new(src).gets(nil).b
          res << StringIO.new(src).gets("").b
          res << StringIO.new(src).gets("\n".encode(enc)).b
          res << (StringIO.new(src).gets("l") rescue [$!.class, $!.message])
        end
        res
        "##,
    );
}
