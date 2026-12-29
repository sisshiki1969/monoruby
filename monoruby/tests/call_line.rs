//! The line of a call is the one its method name is on, which in a chain
//! over several lines is not the one the expression begins on (#3243).

extern crate monoruby;
use monoruby::tests::*;

/// `line { .. }` answers the lines of the frames from the block's down,
/// counted from the line `line` is written on.
const PRELUDE: &str = r##"
    class CallLine
      def n(*) = self
      def nm = nil
      def y = yield
      def at(*) = throw(:line, caller_locations(1, 9))
      def [](*) = at
      def +(o) = at
      def -@ = at
      def w(*) = warn("w", uplevel: 1)
      attr_accessor :acc
      def ro=(v); at; end
      def boom(*) = raise("boom")
    end
    def line(base = caller_locations(1, 1)[0].lineno, &b)
      locs = catch(:line) do
        b.call
        nil
      rescue Exception
        $!.backtrace_locations
      end
      return :none unless locs
      locs.select { it.label.include?("block") && it.path == b.source_location[0] }
          .map { it.lineno - base }.reject(&:negative?)
    end
"##;

#[test]
fn chains() {
    run_test_with_prelude(
        r##"
        o = CallLine.new
        [line { o.at },
         line { o
           .at },
         line { o.
           at },
         line { o
           .n
           .n.at },
         line { o
           .n # a comment
           # and another
           .at(1,
             2) },
         line { o
           &.at },
         line { o
           .nm&.at },
         line { o
           .n(o
             .n
             .at) },
         line { o
           .n
           .undefined_one },
         line { o
           .n
           .at do
             1
           end }]
        "##,
        PRELUDE,
    );
}

#[test]
fn calls_written_in_other_ways() {
    run_test_with_prelude(
        r##"
        o = CallLine.new
        [line { o
           .n[1] },
         line { o[
           1] },
         line { o +
           1 },
         line { o \
           + 1 },
         line { o
           .+(1) },
         line { -
           o },
         line { o
           .ro = 1 },
         line { o.
           ro = o
             .n },
         line { o
           .acc += 1 },
         line { a, o
           .ro = 1, 2 },
         line { ->(x) { x
           .at }
           .(o) },
         line { ->(x) { x
           .at }
           .call(o) },
         line { o
           .send(:at,
             1) },
         line { "#{o
           .at}" },
         line { if o
           .n
           .at then 1 end },
         line { [1]
           .fetch(
             9) },
         line { 1
           .+(nil) },
         line { Object
           .const_get(:NoSuchConstant) }]
        "##,
        PRELUDE,
    );
}

#[test]
fn blocks() {
    run_test_with_prelude(
        r##"
        o = CallLine.new
        [line { o
           .y {
             o
               .at } },
         line { o
           .n
           .then { |x|
             x
               .n
               .boom }
           .n },
         line { o.n
           .instance_eval { at } }]
        "##,
        PRELUDE,
    );
}

/// A method compiled by the JIT reports the same lines.
#[test]
fn a_compiled_method() {
    run_test_with_prelude(
        r##"
        def call_line_hot(a, b)
          a
            .itself
            .+(b)
        end
        def call_line_hot2(o, f)
          o
            .n
          f && o
            .n
            .boom
        end
        o = CallLine.new
        200.times { call_line_hot(1, 2); call_line_hot2(o, false) }
        first = method(:call_line_hot).source_location[1]
        l1 = begin; call_line_hot(1, nil); rescue TypeError
          $!.backtrace_locations.find { it.label.include?("call_line_hot") }.lineno; end
        l2 = begin; call_line_hot2(o, true); rescue RuntimeError
          $!.backtrace_locations.find { it.label.include?("call_line_hot2") }.lineno; end
        [l1 - first, l2 - first]
        "##,
        PRELUDE,
    );
}

#[test]
fn warnings_and_evals() {
    run_test_with_prelude(
        r##"
        require "stringio"
        old, $stderr = $stderr, StringIO.new
        begin
          eval(<<~R, binding, "ev.rb", 100)
            o = CallLine.new
            o
              .n
              .w
            Kernel
              .warn("k",
                uplevel: 0)
          R
          eval(<<~R, binding, "ev.rb", 200)
            verbose, $VERBOSE = $VERBOSE, true
            Kernel
              .format("%d", 1, 2)
            $VERBOSE = verbose
          R
          msgs = $stderr.string.lines
        ensure
          $stderr = old
        end
        bt = begin; eval("1\n  .itself\n  .undefined_one", binding, "ev.rb", 10); rescue NoMethodError
          $!.backtrace[0]; end
        [msgs, bt, eval("1\n  .then { __LINE__ }", binding, "ev.rb", 10),
         eval("binding\n  .itself", binding, "ev.rb", 10).source_location,
         eval("proc {\n  1 }\n  .itself", binding, "ev.rb", 10).source_location]
        "##,
        PRELUDE,
    );
}
