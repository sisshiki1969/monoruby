//! #3090: the message of an `Errno` error shows the path's own bytes, in
//! the path's encoding, and names the function CRuby names; the names of
//! converters that do not exist, and NUL bytes in mode strings.

use monoruby::tests::*;

/// `m` answers what a block raised: the class, the message's bytes, and
/// its encoding when the message is not ASCII (the encoding of an ASCII
/// one follows the locale).
const PRELUDE: &str = r##"
def m
  [:ok, yield.class]
rescue Exception => e
  s = e.message
  [e.class, s.b, (s.encoding.to_s unless s.ascii_only?)]
end
PATHS = ["Zあ".encode("EUC-JP"), "Zé".b, "Z\xff", "Z\xff".dup.force_encoding("US-ASCII"),
         "Zあ", "Zz", "Z\x83\x5c".dup.force_encoding("SJIS")]
"##;

fn check(body: &str) {
    run_test_with_prelude_rounds(body, PRELUDE, 3);
}

#[test]
fn files_that_are_not_there() {
    check(
        r##"
        PATHS.map { |p| [
          m{File.open(p)}, m{File.new(p, "r+")}, m{open(p)}, m{File.read(p)}, m{File.binread(p)},
          m{File.readlines(p)}, m{File.foreach(p){}}, m{File.write(p+"/q", "a")},
          m{File.write(p+"/q", "a", 0)}, m{File.binwrite(p+"/q", "a")}, m{File.read(p, 1, 2)},
          m{File.read(p, mode: "rb")}, m{IO.copy_stream(p, "/dev/null")},
          m{IO.copy_stream("/dev/null", p+"/q")}, m{IO.sysopen(p)},
          m{File.open("/dev/null").reopen(p)}] }
        "##,
    );
}

#[test]
fn questions_about_a_file() {
    check(
        r##"
        PATHS.map { |p| [
          m{File.stat(p)}, m{File::Stat.new(p)}, m{File.lstat(p)}, m{File.size(p)}, m{File.ftype(p)},
          m{File.atime(p)}, m{File.mtime(p)}, m{File.ctime(p)}, m{File.birthtime(p)},
          m{File.readlink(p)}, m{File.realpath(p)}, m{File.identical?(p, p)}] }
        "##,
    );
}

#[test]
fn changes_to_a_file() {
    check(
        r##"
        PATHS.map { |p| [
          m{File.unlink(p)}, m{File.delete(p, p)}, m{File.chmod(0644, p)}, m{File.chown(nil, nil, p)},
          m{File.lchown(nil, nil, p)}, m{File.utime(nil, nil, p)}, m{File.lutime(nil, nil, p)},
          m{File.truncate(p, 0)}, m{File.truncate(p, -1)}, m{File.symlink("q", p+"/q")},
          m{File.symlink(p, "/dev/null")}, m{File.link(p, "q")}, m{File.link("/dev/null", p+"/q")},
          m{File.rename(p, "q")}, m{File.rename("/dev/null", p+"/q")}, m{File.mkfifo(p+"/q")}] }
        "##,
    );
}

#[test]
fn directories() {
    check(
        r##"
        PATHS.map { |p| [
          m{Dir.mkdir(p+"/q")}, m{Dir.rmdir(p)}, m{Dir.unlink(p)}, m{Dir.open(p)}, m{Dir.new(p)},
          m{Dir.entries(p)}, m{Dir.children(p)}, m{Dir.foreach(p){}}, m{Dir.each_child(p){}},
          m{Dir.chdir(p)}, m{Dir.chdir(p){}}, m{Dir.empty?(p)}, m{Dir.glob("*", base: p)}] } +
        [Dir.empty?("/dev/null"), Dir.empty?("/dev")]
        "##,
    );
}

#[test]
fn commands() {
    check(
        r##"
        PATHS.map { |p| [
          m{spawn("./"+p, "a")}, m{system("./"+p, exception: true)}, m{IO.popen(["./"+p, "a"])},
          m{`./#{p}`}, m{exec("./"+p, "a")}, m{spawn("true", chdir: p)}, m{spawn("true", in: p)}] } +
        ["exit 3; Zあ".encode("EUC-JP"), "exit 3; Zé".b, "exit 3; Zz"].map { |c|
          m{system(c, exception: true)} }
        "##,
    );
}

/// The path an IO remembers keeps its encoding, through `dup` and
/// `reopen` too, and a read of a directory shows it. (APFS takes no name
/// that is not UTF-8.)
#[cfg(target_os = "linux")]
#[test]
fn an_open_file_keeps_its_path() {
    check(
        r##"
        dir = "/tmp/monoruby_errno_path_#{$$}"
        Dir.mkdir(dir)
        res = ["Zあ".encode("EUC-JP"), "Zé".b, "Zあ", "Zz"].map { |n|
          path = "#{dir}/".force_encoding(n.encoding) + n
          hide = ->(r) { r.map { |v| v.is_a?(String) ? v.sub(dir.b, "") : v } }
          File.write(path, "x")
          f = File.open(path)
          names = [f, f.dup, File.open("/dev/null").reopen(path), File.open("/dev/null").reopen(f)].map { |g|
            [g.path.encoding.to_s, g.path.b.sub(dir.b, "")] }
          read = [File.read(path), IO.readlines(path), IO.foreach(path).to_a, IO.copy_stream(path, "/dev/null")]
          not_open = hide.(m{f.write("a")})
          f.close
          File.unlink(path)
          Dir.mkdir(path)
          dirs = [m{File.open(path){_1.read}}, m{File.open(path){_1.sysread 1}},
                  m{File.open(path){_1.readpartial 1}}, m{File.read(path)}].map(&hide)
          Dir.rmdir(path)
          [names, read, not_open, dirs]
        }
        Dir.rmdir(dir)
        res
        "##,
    );
}

#[test]
fn names_of_converters() {
    check(
        r##"
        ["Zé".b, "Zé", "Z\xff", "Z\xff".b, "Zあ".encode("EUC-JP"), "nope", "Zé".encode("UTF-16LE"),
         "utf\0-8", "a\0é"].map { |n| [
          m{"a".encode(n)}, m{"a".encode("UTF-8", n)}, m{"é".encode(n)},
          m{"é".encode(n, crlf_newline: true)}, m{"é".encode!(n)},
          m{Encoding::Converter.new(n, "UTF-8")}, m{Encoding::Converter.new("UTF-8", n)},
          m{Encoding::Converter.new("UTF-8", n, universal_newline: true)},
          m{Encoding::Converter.new("", n)}, m{Encoding::Converter.new([[n, "UTF-8"]])},
          m{Encoding::Converter.new([["UTF-8", n]])}, m{Encoding::Converter.new([n])},
          m{Encoding::Converter.search_convpath(n, "UTF-8")},
          m{Encoding::Converter.asciicompat_encoding(n)}, m{Encoding.find(n)},
          m{"a".dup.force_encoding(n)}, m{File.open("/dev/null", external_encoding: n)}] } +
        [m{File.open("/dev/null").set_encoding("Z".encode("UTF-16LE"))}]
        "##,
    );
}

/// A mode string is a C string.
#[test]
fn a_nul_byte_in_a_mode() {
    check(
        r##"
        n = "/dev/null"
        ["r\0", "r\0b", "\0r", "r:utf-8\0", "r:a\0b:c"].map { |mode| [
          m{File.open(n, mode)}, m{File.new(n, mode)}, m{open(n, mode)}, m{File.open(n, mode: mode)},
          m{IO.read(n, mode: mode)}, m{IO.readlines(n, mode: mode)}, m{IO.popen("true", mode)},
          m{File.open(n).reopen(n, mode)}, m{IO.sysopen(n, mode)}] } +
        [m{File.open(n, encoding: "a\0")}, m{File.open(n, encoding: "a:\0")}]
        "##,
    );
}
