//! A local that a block assigns, when the block runs as a unit of its
//! own (#3380): the compiled code of the local's frame knows nothing of
//! the class of the local after the call, whatever it knew before
//! (`AbstractState::forget_block_assigned_classes`,
//! `ISeqInfo::block_assigned`).
//!
//! Each method runs compiled with the store never taken, then once with
//! it taken.

use monoruby::tests::*;

/// `body` is the method `f(n)`; it is warmed up with small `n`, then
/// called with 500, where its block assigns the local.
fn after_warm_up(prelude: &str, body: &str) {
    run_test(&format!(
        r#"
        {prelude}
        def f(n)
          {body}
        end
        r = []
        i = 0
        while i < 60
          r << f(i) if i < 3
          f(i)
          i += 1
        end
        begin
          r << f(500)
        rescue => e
          r << e.class
        end
        r << f(7)
        r
        "#
    ));
}

#[test]
fn native_callee_runs_the_block() {
    after_warm_up("", "k = n + 1; catch(:x) { k = nil if n == 500 }; k > 0");
    after_warm_up("", r#"k = n + 1; catch(:x) { k = "s" if n == 500 }; k + 2"#);
    after_warm_up(
        "",
        r#"k = n + 1; "ab".gsub(/a/) { k = nil if n == 500; "x" }; k > 0"#,
    );
    after_warm_up(
        "",
        "k = n + 1; [2, 1].sort { |a, b| k = nil if n == 500; a <=> b }; k > 0",
    );
    after_warm_up("", "k = n + 1; instance_eval { k = nil if n == 500 }; k > 0");
    after_warm_up(
        "",
        r#"k = n + 1; "a\nb".each_line { k = nil if n == 500 }; k > 0"#,
    );
    after_warm_up(
        "",
        r#"k = n + 1; "abc".scan(/b/) { k = nil if n == 500 }; k > 0"#,
    );
}

#[test]
fn every_class_the_local_had() {
    // An Integer that becomes a String where a method of Integer is
    // called, a Float, a String, an Array.
    after_warm_up("", r#"k = n * 2; catch(:x) { k = "s" if n == 500 }; k.to_s"#);
    after_warm_up(
        "",
        "k = n * 1.5; catch(:x) { k = :sym if n == 500 }; k + 1.0",
    );
    after_warm_up("", "k = n.to_s; catch(:x) { k = 5 if n == 500 }; k.size");
    after_warm_up("", "k = [n]; catch(:x) { k = nil if n == 500 }; k[0]");
    // The block changes the class by computing with the local.
    after_warm_up(
        "",
        r#"k = n; "aa".gsub(/a/) { k += (n == 500 ? 1.5 : 1); "" }; k + 1"#,
    );
}

#[test]
fn the_store_is_a_frame_or_a_block_away() {
    // The local belongs to the frame around a block that is compiled in
    // line, and the store is in a block inside the one handed out.
    after_warm_up(
        "",
        "k = n + 1; 1.times { catch(:x) { k = nil if n == 500 } }; k > 0",
    );
    after_warm_up(
        "",
        "k = n + 1; catch(:x) { catch(:y) { k = nil if n == 500 } }; k > 0",
    );
    after_warm_up(
        "",
        "k = n + 1; 1.times { 1.times { catch(:x) { [1].each { k = nil if n == 500 } } } }; k > 0",
    );
    // A parameter of the block in between.
    after_warm_up(
        "",
        "r = 0; [n + 1].each { |x| catch(:x) { x = nil if n == 500 }; r = x + 1 }; r",
    );
}

#[test]
fn ruby_callee_hands_the_block_on() {
    // The callee is compiled into the unit, and what it does with its
    // block is not.
    after_warm_up(
        "def g; yield; end",
        "k = n + 1; send(:g) { k = nil if n == 500 }; k > 0",
    );
    after_warm_up(
        "class A; def g; yield; end; end; class B < A; def g; super; end; end; $o = B.new",
        "k = n + 1; $o.g { k = nil if n == 500 }; k > 0",
    );
    after_warm_up(
        r#"def g; "a".gsub(/a/) { yield; "" }; end"#,
        "k = n + 1; g { k = nil if n == 500 }; k > 0",
    );
    after_warm_up(
        "def g; catch(:q) { yield }; end",
        "k = n + 1; g { k = nil if n == 500 }; k > 0",
    );
    after_warm_up(
        "def h; catch(:q) { yield }; end; def g; h { yield }; end",
        "k = n + 1; g { k = nil if n == 500 }; k > 0",
    );
}

#[test]
fn method_missing_runs_the_block() {
    run_test(
        r#"
        class MM
          def method_missing(*a)
            yield
          end
          def f(n)
            k = n + 1
            gg { k = nil if n == 500 }
            k > 0
          end
        end
        o = MM.new
        r = []
        i = 0
        while i < 60
          o.f(i)
          i += 1
        end
        begin
          r << o.f(500)
        rescue => e
          r << e.class
        end
        r << o.f(7)
        r
        "#,
    );
}

#[test]
fn in_a_loop() {
    // The class is given up at the loop's head as well, through the
    // back edge.
    run_test(
        r#"
        def f(n)
          k = 0
          i = 0
          while i < n
            k += i
            "a".gsub(/a/) { k = nil if i == 700; "b" }
            i += 1
          end
          k
        end
        r = [f(600)]
        begin
          r << f(800)
        rescue => e
          r << e.class
        end
        r << f(10)
        r
        "#,
    );
}

#[test]
fn a_local_the_block_only_reads() {
    // What the block does not assign keeps its class; the answers are
    // the same either way.
    after_warm_up(
        "",
        "k = n + 1; m = n * 2; j = 0; catch(:x) { j = k + m }; k + m + j",
    );
}
