//! Paths reach the system as they were written: `..` after a symbolic link
//! is the parent of what the link points to (#3102), and the functions on
//! the text of a path (`split`, `dirname`) take nothing out of it either.

extern crate monoruby;
use monoruby::tests::*;

/// `ln` points to `real/deep`, so `ln/..` is `real`: `ln/../f` is `real/f`,
/// not `f`.
fn in_a_tree(code: &str) {
    run_test_once_live(&format!(
        r##"
        require "tmpdir"
        require "fileutils"
        Dir.mktmpdir do |dir|
          dir = File.realpath(dir)
          Dir.chdir(dir) do
            FileUtils.mkdir_p("real/deep")
            File.write("real/f", "real")
            File.write("f", "top!!")
            File.symlink("real/deep", "ln")
            File.symlink("none", "bad")
            t = ->(&b) do
              b.call
            rescue SystemCallError => e
              [e.class.to_s, e.message.gsub(dir, "D")]
            end
            {code}
          end
        end
        "##
    ));
}

#[test]
fn questions_about_a_file() {
    in_own_process(|| {
        in_a_tree(
            r##"
        File.utime(100, 100, "real/f")
        %w[ln/../f ln/.. ln/. ln/ ./ln f/ f/. f/.. none/../f real/../f bad bad/ ln/../nope ln/../deep].flat_map do |q|
          %i[exist? file? directory? symlink? size? zero? readable? executable? ftype
             readlink realpath realdirpath].map { |m|
            r = t.() { File.send(m, q) }
            r.is_a?(String) ? r.sub(dir, "D") : r
          } + [t.() { File.stat(q).ino == File.stat("real/f").ino },
               t.() { File.mtime(q) == File.mtime("real/f") },
               t.() { [File.atime(q), File.ctime(q)].size },
               t.() { File::Stat.new(q).ftype },
               File.identical?(q, "real/f")]
        end
        "##,
        )
    });
}

#[test]
fn changes_of_a_file() {
    in_own_process(|| {
        in_a_tree(
            r##"
        here = ->(n) { [File.exist?(n), File.exist?("real/#{n}")] }
        r = [t.() { File.binread("ln/../f") }, t.() { File.read("ln/../f") }]
        r << t.() { File.truncate("ln/../f", 2); [File.read("f"), File.read("real/f")] }
        r << t.() { File.utime(1, 2, "ln/../f"); [File.mtime("f").to_i > 2, File.mtime("real/f").to_i] }
        r << t.() { File.chmod(0600, "ln/../f"); [File.stat("f").mode == File.stat("real/f").mode] }
        r << t.() { File.chown(nil, nil, "ln/../f") }
        r << t.() { File.link("ln/../f", "ln/../hard"); here.("hard") }
        r << t.() { File.symlink("ln/../f", "ln/../soft"); here.("soft") + [File.readlink("real/soft")] }
        r << t.() { File.rename("ln/../hard", "ln/../hard2"); here.("hard2") }
        r << t.() { File.mkfifo("ln/../fifo"); here.("fifo") }
        r << t.() { Dir.mkdir("ln/../made//"); here.("made") }
        r << t.() { Dir.mkdir("ln/../made//") }
        r << t.() { Dir.rmdir("ln/../made//"); here.("made") }
        r << t.() { File.rename("ln/../gone", "x") }
        r << t.() { File.truncate("f/..//gone", 1) }
        r << t.() { File.unlink("ln/../f"); here.("f") }
        r
        "##,
        )
    });
}

#[test]
fn glob_through_a_link() {
    in_own_process(|| {
        in_a_tree(
            r##"
        ["ln/../*", "ln/..", "ln/../f", "ln/../deep/", "ln/./../f", "f/.", "f/..", "f/../*",
         "./f", "./ln/../f", "*/../f", "none/..", "bad", "bad/."].map { |q|
          [q, Dir.glob(q).sort, Dir.glob(q, base: "real").sort]
        } + ["/", "//", "///"].map { |q| [Dir.glob(q), Dir.glob(q + "tmp")] }
        "##,
        )
    });
}

/// `split` was made from a path with its `..` and `.` taken out.
#[test]
fn split_and_dirname() {
    run_test(
        r##"
        ["a/../b", "a/b/..", "a/..", "..", "../..", "/..", "/a/../b", "/", "//", "///a",
         "//a//b//", "a//b", "a/", "a", "", "./a", "./a/", "a/./b", "a/.", "./", "/a", "/a/b/",
         "a///b///c///", "/.", "/./", "//..", "a/b/../../c", "あ/い", "\xff/\xfe"].map do |s|
          [File.split(s), File.basename(s), *[0, 1, 2, 5].map { |n| File.dirname(s, n) }]
        end
        "##,
    );
    run_test(
        r##"
        e = ->(&b) { b.call rescue [$!.class, $!.message] }
        o = Object.new
        def o.to_path = "x/y/z"
        [File.dirname(o), File.split(o), File.dirname(o, 2), File.dirname("a/b/c", 1.9),
         e.() { File.dirname("a", -1) }, e.() { File.dirname(1, -1) }, e.() { File.dirname("a", nil) },
         e.() { File.dirname("a", "1") }, e.() { File.dirname("a", 2**40) }, e.() { File.dirname(nil) },
         e.() { File.dirname("a\0/b") }, e.() { [[1]].flatten(-2**40) }, e.() { 1.round(2**40) },
         File.dirname("a/b".b).encoding.to_s, File.dirname("あ/い".encode("EUC-JP")).encoding.to_s]
        "##,
    );
}

/// `absolute_path` is `expand_path` without the `~`.
#[test]
fn absolute_path() {
    run_test_once_live(
        r##"
        [["~"], ["~/a"], ["a", "~"], ["a", "~x"], ["../a", "/x/y/z"], ["a", "b/../c"], ["/a/../b"],
         ["//a//b/"], ["", ""], ["a", ""], [".", "/"], ["..", "/"], ["a", nil], ["./~", "/q"]].map do |a|
          File.absolute_path(*a)
        end + [File.absolute_path("a".encode("EUC-JP")).encoding.to_s]
        "##,
    );
}

/// Without a working directory there is nothing to put in front.
#[test]
fn absolute_path_in_a_removed_directory() {
    in_own_process(|| {
        in_a_tree(
            r##"
        Dir.mkdir("gone")
        Dir.chdir("gone") do
          Dir.rmdir("../gone")
          r = [t.() { File.absolute_path("a") }, t.() { File.expand_path("a") }]
          Dir.mkdir(dir + "/gone")
          r
        end
        "##,
        )
    });
}
