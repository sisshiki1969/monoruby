//! `Etc` is CRuby's `ext/etc` built on the C API layer
//! (`monoruby_capi/ext/etc`). What is left here pins what goes through the
//! layer (`rb_ensure` around a database walk) against the host CRuby on the
//! machine the test runs on: the user and group databases are the
//! environment's, so the comparison is against a live CRuby, never the
//! snapshot. Each answer is compared as its `inspect` (the harness re-reads
//! CRuby's output as Ruby source, which a Struct's is not).

extern crate monoruby;
use monoruby::tests::*;

/// Walking the databases: `Etc.passwd` / `Etc.group` with and without a
/// block, the `set` / `get` / `end` triple, `Enumerable` over the Structs,
/// leaving the walk by `break` and by an exception (`rb_ensure` closes
/// it), and the guard against a nested walk.
#[test]
fn etc_database_enumeration() {
    run_test_once_live(
        r#"
        require "etc"
        t = ->(&b) { b.call.inspect rescue [$!.class, $!.message].inspect }
        [
          t.() { a = []; Etc.passwd { |pw| a << [pw.name, pw.uid] }; a },
          t.() { Etc.endpwent; Etc.passwd.class },
          t.() { Etc.setpwent; a = []; while (pw = Etc.getpwent); a << pw.uid; end; Etc.endpwent; a },
          t.() { Etc.setpwent; x = Etc.getpwent.name; Etc.setpwent; [x, Etc.getpwent.name, Etc.endpwent] },
          t.() { Etc::Passwd.each.class },
          t.() { Etc::Passwd.map(&:name) },
          t.() { Etc::Passwd.count },
          t.() { Etc::Passwd.find { |pw| pw.uid == 1 }&.name },
          t.() { Etc::Passwd.each { |pw| break pw.name } },
          t.() { Etc.passwd { Etc.passwd { } } },
          t.() { Etc.passwd { Etc::Passwd.each { } } },
          t.() { Etc.passwd { raise "x" } },
          t.() { Etc.passwd { |pw| break pw.name } },
          t.() { Etc.getpwent.name },
          t.() { Etc.endpwent },
          t.() { a = []; Etc.group { |gr| a << [gr.name, gr.gid, gr.mem] }; a },
          t.() { Etc.endgrent; Etc.group.class },
          t.() { Etc.setgrent; a = []; while (gr = Etc.getgrent); a << gr.gid; end; Etc.endgrent; a },
          t.() { Etc::Group.map(&:name) },
          t.() { Etc::Group.each { |g| break g.gid } },
          t.() { Etc.group { Etc.group { } } },
          t.() { Etc.group { raise "x" } },
          t.() { Etc.getgrent.name },
          t.() { Etc.endgrent },
        ]
        "#,
    );
}
