extern crate monoruby;
use monoruby::tests::*;

// `String#delete!` / `#squeeze!` / `#tr!` / `#tr_s!` ask whether the
// receiver may be modified where CRuby's `str_modify_keep_cr` sits: after
// every set is converted, checked against the receiver's encoding and
// parsed, and before the walk that meets a broken receiver's invalid
// bytes (#2662). So a frozen receiver reports a bad argument first, and
// its FrozenError before its own invalid bytes.

const PRELUDE: &str = r##"
        def t
          yield
        rescue Exception => e
          "#{e.class}: #{e.message}"
        end
        euc = "\xA4\xA2".dup.force_encoding("EUC-JP")
        bad = "\xff".dup.force_encoding("UTF-8")
"##;

#[test]
fn frozen_receiver_reports_a_bad_argument_first() {
    run_test(&format!(
        r##"{PRELUDE}
        f = "aabb".dup.freeze
        [
          # The nine cases of the issue.
          t {{ "aa".dup.freeze.squeeze!("a", 1) }}, t {{ "aa".dup.freeze.squeeze!(1) }},
          t {{ "aa".dup.freeze.delete!(1) }}, t {{ "aa".dup.freeze.delete!("a", 1) }},
          t {{ "aa".dup.freeze.tr!(1, "a") }}, t {{ "aa".dup.freeze.tr_s!("a", 1) }},
          t {{ "aa".dup.freeze.delete! }}, t {{ "aa".dup.freeze.squeeze!("z-a") }},
          t {{ "aa".dup.freeze.delete!("z-a") }},
          # Arguments that are fine: the receiver is refused, changed or not.
          t {{ f.squeeze! }}, t {{ f.squeeze!("a") }}, t {{ f.squeeze!("z") }}, t {{ f.squeeze!("") }},
          t {{ f.delete!("a") }}, t {{ f.delete!("z") }}, t {{ f.delete!("a-b", "b") }},
          t {{ f.tr!("a", "b") }}, t {{ f.tr!("z", "b") }}, t {{ f.tr!("a", "") }}, t {{ f.tr!("^a", "b") }},
          t {{ f.tr_s!("a", "b") }}, t {{ f.tr_s!("z", "b") }}, t {{ f.tr_s!("a", "") }},
          # A set that is ASCII-only in another encoding is fine too.
          t {{ f.squeeze!("a".encode("EUC-JP")) }}, t {{ f.tr!("a".encode("EUC-JP"), "b") }},
          # Bad ones, of each kind.
          t {{ f.squeeze!(nil) }}, t {{ f.squeeze!(bad) }}, t {{ f.delete!(nil) }}, t {{ f.delete!(bad) }},
          t {{ f.tr!("z-a", "b") }}, t {{ f.tr!("a", "z-a") }}, t {{ f.tr!("z-a", "") }},
          t {{ f.tr!(bad, "b") }}, t {{ f.tr!("a", bad) }}, t {{ f.tr!("^a", "z-a") }},
          t {{ f.tr_s!("z-a", "b") }}, t {{ f.tr_s!("a", "z-a") }}, t {{ f.tr_s!(bad, "b") }},
          t {{ f.tr!("a") }}, t {{ f.tr_s!("a", "b", "c") }},
          f,
        ]
        "##
    ));
}

#[test]
fn frozen_multibyte_receivers() {
    run_test(&format!(
        r##"{PRELUDE}
        u = "\u3042\u3042b".dup.freeze
        s = "\x82\xa0\x82\xa0".dup.force_encoding("Shift_JIS").freeze
        [u, s].flat_map do |f|
          [
            t {{ f.squeeze! }}, t {{ f.squeeze!("b") }}, t {{ f.squeeze!(euc) }}, t {{ f.squeeze!(1) }},
            t {{ f.squeeze!("z-a") }}, t {{ f.squeeze!(euc, 1) }},
            t {{ f.delete!("b") }}, t {{ f.delete!(euc) }}, t {{ f.delete!(1) }}, t {{ f.delete!("z-a") }},
            t {{ f.delete!(f) }}, t {{ f.squeeze!(f) }},
            t {{ f.tr!("b", "c") }}, t {{ f.tr!(euc, "c") }}, t {{ f.tr!("b", euc) }}, t {{ f.tr!(1, "c") }},
            t {{ f.tr!("z-a", "c") }}, t {{ f.tr!(f, "c") }}, t {{ f.tr!("b", f) }},
            t {{ f.tr_s!("b", "c") }}, t {{ f.tr_s!(euc, "c") }}, t {{ f.tr_s!("b", 1) }},
            t {{ f.tr_s!("b", "z-a") }}, t {{ f.tr_s!(f, "c") }},
          ]
        end
        "##
    ));
}

// Each set is converted and parsed before the next one is looked at
// (`rb_str_delete_bang`'s loop), while `tr_trans` converts both sets
// before anything else.
#[test]
fn sets_are_read_in_order() {
    run_test(&format!(
        r##"{PRELUDE}
        f = "aabb".dup.freeze
        log = []
        mk = ->(s) {{ o = Object.new; o.define_singleton_method(:to_str) {{ log << s; s }}; o }}
        r = [f, "aabb".dup].flat_map do |s|
          [
            t {{ s.squeeze!("a", 1) }}, t {{ s.squeeze!(1, "z-a") }}, t {{ s.squeeze!("z-a", 1) }},
            t {{ s.delete!("a", 1) }}, t {{ s.delete!(1, "z-a") }}, t {{ s.delete!("z-a", 1) }},
            t {{ s.tr!("z-a", 1) }}, t {{ s.tr!(1, "z-a") }}, t {{ s.tr!(1, "") }},
            t {{ s.tr_s!("z-a", 1) }}, t {{ s.tr_s!(1, "z-a") }},
            t {{ s.dup.squeeze("z-a", 1) }}, t {{ s.dup.delete("z-a", 1) }}, t {{ s.dup.tr("z-a", 1) }},
          ]
        end
        r << t {{ f.squeeze!(mk.("a"), mk.("z-a"), mk.("b")) }} << log.dup
        log.clear
        r << t {{ f.delete!(mk.("a"), mk.("z-a"), mk.("b")) }} << log.dup
        log.clear
        r << t {{ f.tr!(mk.("z-a"), mk.("b")) }} << log.dup
        log.clear
        r << t {{ f.tr_s!(mk.("a"), mk.("b")) }} << log.dup
        log.clear
        r << t {{ "".dup.freeze.tr!(mk.("a"), mk.("b")) }} << log.dup
        log.clear
        r << t {{ "aabb".dup.squeeze!(mk.("a"), mk.("a-b")) }} << log.dup
        log.clear
        r << t {{ "aabb".dup.tr!(mk.("a"), mk.("x")) }} << log.dup
        # A set whose conversion freezes the receiver: the check comes after.
        fr = ->(s, set) {{ o = Object.new; o.define_singleton_method(:to_str) {{ s.freeze; set }}; o }}
        r << t {{ s = "aabb".dup; s.squeeze!(fr.(s, "a")) }}
        r << t {{ s = "aabb".dup; s.delete!(fr.(s, "a")) }}
        r << t {{ s = "aabb".dup; s.tr!(fr.(s, "a"), "b") }}
        r << t {{ s = "aabb".dup; s.tr_s!("a", fr.(s, "b")) }}
        r
        "##
    ));
}

// `rb_str_delete_bang` and `tr_trans` leave an empty receiver before
// they ask whether it is frozen — `delete!` before it even counts its
// arguments, `tr!` once both sets are converted. `rb_str_squeeze_bang`
// reads its sets and refuses a frozen receiver first.
#[test]
fn empty_receiver() {
    run_test(&format!(
        r##"{PRELUDE}
        [-> {{ "".dup.freeze }}, -> {{ "".dup }}].flat_map do |mk|
          [
            t {{ mk.().delete! }}, t {{ mk.().delete!("a") }}, t {{ mk.().delete!(1) }},
            t {{ mk.().delete!("z-a") }}, t {{ mk.().delete!(bad) }}, t {{ mk.().delete!("a", 1) }},
            t {{ mk.().delete }}, t {{ mk.().delete(1) }}, t {{ mk.().delete("z-a", euc) }},
            t {{ mk.().delete("a").frozen? }}, t {{ mk.().force_encoding("EUC-JP").delete("a").encoding.name }},
            t {{ mk.().squeeze! }}, t {{ mk.().squeeze!("a") }}, t {{ mk.().squeeze!(1) }},
            t {{ mk.().squeeze!("z-a") }}, t {{ mk.().squeeze!(bad) }}, t {{ mk.().squeeze!(euc) }},
            t {{ mk.().squeeze }}, t {{ mk.().squeeze(1) }}, t {{ mk.().squeeze("z-a") }},
            t {{ mk.().tr!("a", "b") }}, t {{ mk.().tr!("z-a", "b") }}, t {{ mk.().tr!("a", "z-a") }},
            t {{ mk.().tr!(bad, euc) }}, t {{ mk.().tr!("a", "") }},
            t {{ mk.().tr!(1, "a") }}, t {{ mk.().tr!("a", 1) }}, t {{ mk.().tr!("z-a", nil) }}, t {{ mk.().tr!("a") }},
            t {{ mk.().tr_s!("a", "b") }}, t {{ mk.().tr_s!("z-a", "b") }}, t {{ mk.().tr_s!(bad, "b") }},
            t {{ mk.().tr_s!(1, "a") }}, t {{ mk.().tr_s!("a", 1) }},
            t {{ mk.().tr("a", "b") }}, t {{ mk.().tr("z-a", "b") }}, t {{ mk.().tr(bad, euc) }},
            t {{ mk.().tr(1, "a") }}, t {{ mk.().tr("a", 1) }},
            t {{ mk.().tr_s("z-a", "b") }}, t {{ mk.().tr_s("a", "z-a") }}, t {{ mk.().tr_s(1, "a") }},
            t {{ mk.().tr("a", "b").frozen? }}, t {{ mk.().force_encoding("EUC-JP").tr("z-a", "b").encoding.name }},
          ]
        end
        "##
    ));
}

// A receiver that is broken in its own encoding is refused by the walk,
// which comes last: after a bad set, and after the frozen check.
#[test]
fn broken_receiver_is_refused_last() {
    run_test(&format!(
        r##"{PRELUDE}
        recvs = [
          "a\xffa".dup, "a\xffa".dup.force_encoding("US-ASCII"),
          "a\xa4".dup.force_encoding("EUC-JP"), "a\xffa".b,
        ]
        (recvs + recvs.map {{ |s| s.dup.freeze }}).flat_map do |recv|
          s = -> {{ recv.clone }}
          [
            t {{ s.().squeeze! }}, t {{ s.().squeeze!("a") }}, t {{ s.().squeeze!("b-c") }}, t {{ s.().squeeze!(1) }},
            t {{ s.().squeeze!("z-a") }}, t {{ s.().squeeze!(euc) }}, t {{ s.().squeeze!("a", nil) }},
            t {{ s.().delete!("a") }}, t {{ s.().delete!("b-c") }}, t {{ s.().delete!(1) }}, t {{ s.().delete!("z-a") }},
            t {{ s.().delete!(euc) }}, t {{ s.().delete!("z-a", 1) }}, t {{ s.().delete! }},
            t {{ s.().tr!("a", "b") }}, t {{ s.().tr!("x", "b") }}, t {{ s.().tr!(1, "b") }},
            t {{ s.().tr!("a", 1) }}, t {{ s.().tr!("z-a", "b") }}, t {{ s.().tr!("a", "z-a") }}, t {{ s.().tr!("z-a", "") }},
            t {{ s.().tr!("^a", "b") }}, t {{ s.().tr!("a", "b", "c") }},
            t {{ s.().tr_s!("a", "b") }}, t {{ s.().tr_s!(1, "b") }},
            t {{ s.().tr_s!("z-a", "b") }}, t {{ s.().tr_s!("a", "z-a") }},
            t {{ s.().squeeze(1) }}, t {{ s.().squeeze("z-a") }}, t {{ s.().delete(1) }}, t {{ s.().delete("z-a") }},
            t {{ s.().delete("z-a", 1) }}, t {{ s.().squeeze("a", nil) }},
            t {{ s.().tr(1, "b") }}, t {{ s.().tr("a", 1) }}, t {{ s.().tr("z-a", "b") }}, t {{ s.().tr("a", "z-a") }},
            t {{ s.().tr("z-a", "") }}, t {{ s.().tr_s(1, "b") }}, t {{ s.().tr_s("z-a", "b") }}, t {{ s.().tr_s("a", "z-a") }},
            t {{ s.().tr("a", "b") }}, t {{ s.().tr_s("a", "b") }}, t {{ s.().squeeze("a") }}, t {{ s.().delete("a") }},
          ]
        end
        "##
    ));
}

// A chilled String warns where a frozen one raises: not for a call a bad
// argument stops first.
#[test]
fn chilled_receiver_warns_after_the_sets_are_read() {
    run_test(
        r##"
        Warning[:deprecated] = true
        $w = []
        def Warning.warn(msg, category: nil)
          $w << msg[/warning: (.*)/, 1]
        end
        def t
          $w.clear
          r = begin
            yield
          rescue Exception => e
            e.class
          end
          [r, $w.size]
        end
        r = [
          t { :aabb.to_s.squeeze!("a") }, t { :aabb.to_s.squeeze!("z") }, t { :aabb.to_s.squeeze!(1) },
          t { :aabb.to_s.squeeze!("z-a") }, t { :aabb.to_s.squeeze!("a", 1) },
          t { :aabb.to_s.delete!("a") }, t { :aabb.to_s.delete!("z") }, t { :aabb.to_s.delete! },
          t { :aabb.to_s.delete!("z-a") }, t { :aabb.to_s.delete!("a", 1) },
          t { :aabb.to_s.tr!("a", "b") }, t { :aabb.to_s.tr!("z", "a") }, t { :aabb.to_s.tr!("z-a", "a") },
          t { :aabb.to_s.tr!(1, "a") }, t { :aabb.to_s.tr!("a", "") },
          t { :aabb.to_s.tr_s!("a", "b") }, t { :aabb.to_s.tr_s!("z", "b") }, t { :aabb.to_s.tr_s!("a", 1) },
          t { :"\u3042\u3042b".to_s.squeeze! }, t { :"\u3042\u3042b".to_s.delete!("z-a") },
          t { :"\u3042\u3042b".to_s.tr!("\u3042", "b") }, t { :"\u3042\u3042b".to_s.tr_s!("\u3042", "z-a") },
        ]
        r
        "##,
    );
}
