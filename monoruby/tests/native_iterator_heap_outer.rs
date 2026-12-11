use monoruby::tests::*;

// A native iterator fetches its block's ProcData once and invokes it per
// element. When the block moves the method's frame to the heap on its first
// run (a `proc { }` or `binding` closing over it), the ProcData's outer frame
// is the stack tombstone from then on: every later run must be forwarded to
// the heap copy, or its writes to the method's locals are lost. aarch64's
// block invoker did not forward it.

#[test]
fn native_iterator_block_after_frame_moves_to_heap() {
    run_test_with_prelude(
        r##"
        [by_each_char, by_each_codepoint, by_binding]
        "##,
        r##"
        def by_each_char
          a = 0
          ps = []
          "abcd".each_char { |c| a += 1; ps << proc { a } }
          [a, ps.map(&:call)]
        end
        def by_each_codepoint
          a = 0
          ps = []
          "xyz".each_codepoint { |c| a += c; ps << -> { a } }
          [a, ps.map(&:call)]
        end
        def by_binding
          a = 0
          bs = []
          "abc".each_char { |c| a += 1; bs << binding }
          [a, bs.map { |b| b.local_variable_get(:a) }]
        end
        "##,
    );
}
