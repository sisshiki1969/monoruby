//! `alias $new $old` makes both names stand for one variable, as CRuby's
//! `rb_alias_variable` does: the names share the value and the hooks of
//! `trace_var`, and giving one of them to another variable leaves the
//! others where they are (#3244).

extern crate monoruby;
use monoruby::tests::*;

#[test]
fn an_alias_stays_with_its_variable() {
    run_test_once(
        r##"
        res = []
        $ga_a = 1
        alias $ga_b $ga_a
        alias $ga_a $ga_c
        $ga_b = 5
        res << [$ga_a, $ga_b, $ga_c]
        $ga_a = 6
        res << [$ga_a, $ga_b, $ga_c]
        $ga_c = 7
        res << [$ga_a, $ga_b, $ga_c]
        # A chain, and a name that ends where it began.
        $ga_n1 = 1; alias $ga_n2 $ga_n1; alias $ga_n3 $ga_n2; alias $ga_n1 $ga_n3
        $ga_n3 = 4
        res << [$ga_n1, $ga_n2, $ga_n3]
        alias $ga_n1 $ga_a
        $ga_n3 = 8
        res << [$ga_n1, $ga_n2, $ga_n3, $ga_a]
        "##,
    );
}

#[test]
fn an_alias_of_an_undefined_variable() {
    run_test_once(
        r##"
        res = []
        alias $gu_new $gu_old
        names = -> { [:$gu_new, :$gu_old].map { global_variables.include?(it) } }
        res << [defined?($gu_new), defined?($gu_old), names[]]
        $gu_new = 1
        res << [defined?($gu_new), defined?($gu_old), $gu_old, names[]]
        "##,
    );
}

#[test]
fn hooks_belong_to_the_variable() {
    run_test_once(
        r##"
        res = []
        $gt_a = 0
        c1 = proc { |v| res << [1, v] }
        c2 = proc { |v| res << [2, v] }
        trace_var(:$gt_a, c1)
        alias $gt_b $gt_a
        $gt_b = 1
        $gt_a = 2
        trace_var(:$gt_b, c2)
        $gt_a = 3
        res << (untrace_var(:$gt_b, c1) == [c1])
        res << untrace_var(:$gt_b, c1)
        $gt_a = 4
        # The hooks stay with the variable when a name leaves it.
        alias $gt_a $gt_other
        $gt_a = 5
        $gt_b = 6
        res << untrace_var(:$gt_a)
        res << (untrace_var(:$gt_b) == [c2])
        $gt_b = 7
        res
        "##,
    );
}

#[test]
fn trace_var_arguments() {
    run_test_once(
        r##"
        res = []
        try = ->(&b) { b.call rescue [$!.class, $!.message] }
        c = proc { |v| res << [:proc, v] }
        # An explicit command wins over the block, and nil takes the hooks off.
        trace_var(:$gv_a, c) { |v| res << [:block, v] }
        $gv_a = 1
        res << (trace_var(:$gv_a, nil) == [c])
        $gv_a = 2
        trace_var(:$gv_a, "$gv_s = 3")
        $gv_a = 3
        res << $gv_s << untrace_var(:$gv_a)
        res << try.() { trace_var(:$gv_a) }
        res << try.() { untrace_var(:$gv_never) }
        trace_var(:$gv_new, c)
        res << global_variables.include?(:$gv_new)
        # The newest hook runs first.
        trace_var(:$gv_a) { |v| res << [:old, v] }
        trace_var(:$gv_a) { |v| res << [:new, v] }
        $gv_a = 4
        res << untrace_var(:$gv_a).size
        res
        "##,
    );
}

#[test]
fn what_a_hook_may_do() {
    run_test_once(
        r##"
        res = []
        try = ->(&b) { b.call rescue [$!.class, $!.message] }
        # Assigning the variable it watches does not run it again.
        n = 0
        trace_var(:$gh_a) { |v| n += 1; $gh_a = v + 1 }
        $gh_a = 10
        res << [$gh_a, n]
        # The variable cannot be given another name's meaning meanwhile.
        $gh_b = 0; $gh_c = 5
        trace_var(:$gh_b) { alias $gh_b $gh_c }
        res << try.() { $gh_b = 1 } << $gh_b
        untrace_var(:$gh_b)
        alias $gh_b $gh_c
        res << $gh_b
        # What it raises reaches the assignment, which has been made.
        trace_var(:$gh_d) { raise "in hook" }
        res << try.() { $gh_d = 3 } << $gh_d
        res << try.() { $gh_d = 4 } << $gh_d
        untrace_var(:$gh_d)
        res
        "##,
    );
}

/// `alias` where the compiled code has the variable's place at hand.
#[test]
fn an_alias_made_after_the_code_was_compiled() {
    run_test_once(
        r##"
        res = []
        $gj_a = 0; $gj_b = -1
        alias $gj_n $gj_a
        def gj_run(n) = n.times { |i| $gj_n = $gj_n + 1 }
        def gj_hooked = trace_var(:$gj_b) { $gj_hits = $gj_hits.to_i + 1 }
        gj_run(500)
        res << [$gj_a, $gj_b, $gj_n]
        alias $gj_n $gj_b
        gj_run(500)
        res << [$gj_a, $gj_b, $gj_n]
        gj_hooked
        gj_run(500)
        res << [$gj_a, $gj_b, $gj_hits]
        def gj_alias(f) = (alias $gj_n $gj_a if f)
        def gj_refused(f) = (gj_alias(f); $gj_n)
        500.times { gj_refused(false) }
        trace_var(:$gj_b) { gj_refused(true) }
        res << (($gj_b = 1) rescue [$!.class, $!.message])
        untrace_var(:$gj_b)
        res << gj_refused(true)
        "##,
    );
}

#[test]
fn names_of_the_predefined_variables() {
    run_test_once(
        r##"
        res = []
        alias $gp_match $~
        alias $gp_out $stdout
        alias $gp_verbose $VERBOSE
        alias $gp_pid $$
        "abc" =~ /b/
        res << $gp_match[0] << $gp_out.equal?($stdout) << ($gp_pid == $$)
        old = $VERBOSE
        $gp_verbose = 1
        res << $VERBOSE
        $VERBOSE = old
        res << (eval("$gp_pid = 1") rescue [$!.class, $!.message])
        "##,
    );
}
