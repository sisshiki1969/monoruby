//! `ObjectSpace.count_objects` and objspace's counts, sizes, references,
//! dumps and allocation sites. The numbers of the first four are of monoruby's own heap, so what is compared with CRuby is what they
//! grow by when a program makes some objects of a kind, and that the size
//! of an object covers what is in it.

use monoruby::tests::*;

/// Each kind of object is counted under CRuby's type for it, also where
/// monoruby keeps it in another way (a Set is a Hash's table, a Mutex or a
/// Random an object of a class written in Ruby).
#[test]
fn count_objects_by_type() {
    run_test_once(
        r##"
        require "monitor"
        cos_struct = Struct.new(:a)
        cos_data = Data.define(:a)
        cos_mutex = Class.new(Thread::Mutex)
        cos_set = Class.new(Set)
        kinds = {
          T_OBJECT: [-> { Object.new }, -> { RuntimeError.new }, -> { Object.new.extend(Comparable) }],
          T_CLASS: [-> { Class.new }], T_MODULE: [-> { Module.new }], T_ICLASS: [-> { Class.new { include Comparable } }],
          T_FLOAT: [-> { 1e300 * 1.5 }], T_BIGNUM: [-> { 2**70 }], T_COMPLEX: [-> { Complex(1, 2) }], T_RATIONAL: [-> { Rational(1, 3) }],
          T_STRING: [-> { "a" * 3 }], T_ARRAY: [-> { [1, 2] }], T_HASH: [-> { { a: 1 } }], T_REGEXP: [-> { Regexp.new("cos") }],
          T_MATCH: [-> { /a/.match("a") }], T_FILE: [-> { File.open("/dev/null") }],
          T_STRUCT: [-> { Range.new(1, 2) }, -> { cos_struct.new(1) }, -> { cos_data.new(a: 1) }],
          T_DATA: [
            -> { proc {} }, -> { Set.new }, -> { cos_set.new }, -> { Time.now }, -> { [].each }, -> { 1.step(3) },
            -> { 1.method(:+) }, -> { Integer.instance_method(:+) }, -> { binding },
            -> { ObjectSpace::WeakMap.new }, -> { ObjectSpace::WeakKeyMap.new }, -> { Fiber.new {} },
            -> { Thread::Mutex.new }, -> { cos_mutex.new }, -> { Thread::Queue.new }, -> { Thread::SizedQueue.new(1) },
            -> { Thread::ConditionVariable.new }, -> { Monitor.new }, -> { ThreadGroup.new }, -> { TracePoint.new(:line) {} },
            -> { Random.new(1) }, -> { Dir.new("/") }, -> { File.stat("/") }, -> { Encoding::Converter.new("UTF-8", "EUC-JP") },
            -> { [].lazy }, -> { [].each + [] }, -> { Enumerator::Product.new([1]) },
          ],
        }
        kinds.map do |type, makers|
          makers.map do |make|
            make.() # what the first one of a kind loads
            GC.start
            GC.disable
            before = ObjectSpace.count_objects
            keep = Array.new(30) { make.() }
            after = ObjectSpace.count_objects
            GC.enable
            keep.each { |x| x.close if x.is_a?(IO) || x.is_a?(Dir) }
            grown = %i[T_OBJECT T_STRUCT T_FILE T_MATCH T_REGEXP].select do |t|
              after.fetch(t, 0) - before.fetch(t, 0) >= 30
            end
            [type, after.fetch(type, 0) - before.fetch(type, 0) >= 30, grown]
          end
        end
        "##,
    );
}

/// `TOTAL` is the free cells and the ones of each type, a type nothing is
/// of is left out, and a dead object is not counted.
#[test]
fn count_objects_totals() {
    run_test_once(
        r##"
        def cos_drop(n) = n.times { Complex(_1, 2) }
        c = ObjectSpace.count_objects
        types = c.reject { |k, _| %i[TOTAL FREE].include?(k) }
        GC.start
        before = ObjectSpace.count_objects.fetch(:T_COMPLEX, 0)
        cos_drop(5000)
        3.times { GC.start }
        after = ObjectSpace.count_objects.fetch(:T_COMPLEX, 0)
        [c.keys.first(2), c[:TOTAL] == c[:FREE] + types.values.sum, c[:FREE] >= 0,
         types.values.all?(&:positive?), types.keys.all? { |k| k.start_with?("T_") },
         after - before < 1000, c.key?(:T_ZOMBIE), c.key?(:T_NODE)]
        "##,
    );
}

/// The Hash a count is stored in: the values it already has become 0, its
/// order and its default stay, and it must be a Hash that can be changed.
#[test]
fn the_hash_of_a_count() {
    run_test_once(
        r##"
        require "objspace"
        o = ObjectSpace
        err = ->(&b) { (b.call; :ok) rescue [$!.class.to_s, $!.message] }
        %i[count_objects count_symbols count_tdata_objects].map do |m|
          h = { x: 5, "y" => :z, TOTAL: "t" }
          sub = Class.new(Hash).new(7)
          [o.send(m, h).equal?(h), h.keys.first(3), h[:x], h["y"], h[:TOTAL] == "t",
           o.send(m, sub).equal?(sub), sub[:nothing],
           err.() { o.send(m, 3) }, err.() { o.send(m, nil) }, err.() { o.send(m, Set[]) },
           err.() { o.send(m, {}.freeze) }, err.() { o.send(m, { x: 1 }.freeze) },
           o.method(m).arity]
        end
        "##,
    );
}

/// The `T_DATA` objects by class: a singleton class and a subclass count
/// for themselves.
#[test]
fn count_tdata_objects_by_class() {
    run_test_once(
        r##"
        require "objspace"
        cos_queue = Class.new(Thread::Queue)
        own = Set.new
        def own.x = 1
        makers = {
          Proc => -> { proc {} }, Set => -> { Set.new }, Time => -> { Time.now }, Enumerator => -> { [].each },
          Method => -> { 1.method(:+) }, Binding => -> { binding }, Thread::Mutex => -> { Thread::Mutex.new },
          cos_queue => -> { cos_queue.new }, Random => -> { Random.new(1) }, own.singleton_class => -> { own },
        }
        makers.values.each(&:call)
        GC.start
        GC.disable
        before = ObjectSpace.count_tdata_objects
        keep = makers.values.map { |make| Array.new(30) { make.() } }
        after = ObjectSpace.count_tdata_objects
        GC.enable
        [makers.keys.map { |c| after.fetch(c, 0) - before.fetch(c, 0) >= 30 },
         after[own.singleton_class], after[Encoding] == Encoding.list.size, after.key?(String), after.key?(Object),
         keep.size]
        "##,
    );
}

/// A new Symbol is counted, as one of a kind or another: monoruby has no
/// Symbol that is ever collected.
#[test]
fn count_symbols_total() {
    run_test_once(
        r##"
        require "objspace"
        before = ObjectSpace.count_symbols
        keep = Array.new(10) { "cos_symbol_#{_1}_#{Process.pid}".to_sym }
        after = ObjectSpace.count_symbols
        sum = ->(c) { c[:mortal_dynamic_symbol] + c[:immortal_symbol] }
        [before.keys, sum.(after) - sum.(before) >= 10, keep.size,
         after[:immortal_symbol] == after[:immortal_dynamic_symbol] + after[:immortal_static_symbol]]
        "##,
    );
}

/// The size of an object covers the memory it owns outside of its cell, at
/// least the bytes its contents take; an immediate has none, and a view of
/// another object's buffer does not count it.
#[test]
fn memsize_of_what_an_object_owns() {
    run_test_once(
        r##"
        require "objspace"
        size = ObjectSpace.method(:memsize_of)
        err = ->(&b) { (b.call; :ok) rescue [$!.class.to_s, $!.message] }
        ivars = Object.new
        100.times { ivars.instance_variable_set("@ms#{_1}", 1) }
        many = Class.new { 100.times { |i| define_method("ms#{i}") {} } }
        consts = Module.new { 100.times { |i| const_set("MS#{i}", i) } }
        wide = Struct.new(*(0...100).map { :"ms#{_1}" })
        weak = ObjectSpace::WeakMap.new
        keys = Array.new(200) { "k#{_1}" }
        keys.each { weak[_1] = _1 }
        file = File.open("/etc/passwd")
        file.getc
        big_str, big_ary = "a" * 10_000, Array.new(10_000)
        owned = [
          [ivars, 800], ["a" * 5000, 5000], [String.new(capacity: 5000), 5000],
          [Array.new(1000), 8000], [(1..1000).to_h { [_1, 1] }, 16000], [(1..1000).to_h { [_1, 1] }.compare_by_identity, 16000],
          [Set.new(1..1000), 8000], [2**80000, 10000], [wide.new, 800], [many, 800], [consts, 800],
          [Regexp.new("(a|b)*" * 200), 1200], [weak, 1600], [IO::Buffer.new(3000), 3000], [file, 200],
          [/#{"(a)" * 50}/.match("a" * 50), 400],
        ]
        res = [
          [nil, true, false, 1, -1, :ms, 1.5, 0.0].map(&size),
          owned.map { |obj, bytes| size.(obj) >= bytes },
          [Object.new, BasicObject.new, "a", [], [1], {}, 1e300 * 1.5, 2**64, 1i, 1r, 1..2, proc {}, 1.method(:+), Time.now, binding,
           RuntimeError.new, Thread.current, Fiber.new {}, [].each, 1.step(3), $stdout, ARGF, Thread::Mutex.new, Random.new(1),
           Encoding::Converter.new("UTF-8", "EUC-JP", crlf_newline: true)].map { size.(_1) > 0 },
          size.(big_str[1000..]) < 1000, size.(big_ary[0, 9000]) < 1000, size.(big_str) >= 0,
          err.() { size.() }, err.() { size.(1, 2) }, size.arity,
        ]
        file.close
        res
        "##,
    );
}

/// `memsize_of_all` sums the objects of a class, or all of them with the
/// buffers that Strings share.
#[test]
fn memsize_of_all_the_objects() {
    run_test_once(
        r##"
        require "objspace"
        all = ObjectSpace.method(:memsize_of_all)
        err = ->(&b) { (b.call; :ok) rescue [$!.class.to_s, $!.message] }
        ms_class = Class.new { def initialize = 100.times { instance_variable_set("@m#{_1}", 1) } }
        ms_class.new
        GC.start
        GC.disable
        none = all.(ms_class) # the one above may still be there
        one = ms_class.new
        grown = all.(ms_class) - none
        before = all.()
        root = "a" * 1_000_000
        view = root[100_000..]
        shared = all.() - before
        GC.enable
        res = [
          grown == ObjectSpace.memsize_of(one), shared.between?(1_000_000, 1_200_000), view.size,
          all.(String) > 1000, all.(Comparable) >= all.(String), all.(Module) >= all.(Class),
          all.() > all.(BasicObject) - 1000, all.(Class.new),
          err.() { all.(nil) }, err.() { all.(3) }, err.() { all.(1, 2) }, all.arity,
        ]
        "##,
    );
}

/// The bytes by type: `TOTAL`, last, is their sum.
#[test]
fn count_objects_size_by_type() {
    run_test_once(
        r##"
        require "objspace"
        o = ObjectSpace
        err = ->(&b) { (b.call; :ok) rescue [$!.class.to_s, $!.message] }
        o.count_objects_size
        GC.start
        GC.disable
        before = o.count_objects_size
        str = "a" * 1_000_000
        ary = Array.new(100_000)
        set = Set.new(1..10_000)
        after = o.count_objects_size
        GC.enable
        grown = ->(t) { after[t] - before[t] }
        h = { x: 5, TOTAL: "t" }
        [grown.(:T_STRING) >= 1_000_000, grown.(:T_ARRAY) >= 800_000, grown.(:T_DATA) >= 80_000,
         after.keys.last, after[:TOTAL] == after.values.sum - after[:TOTAL], after.values.all?(&:positive?),
         after.keys - o.count_objects.keys, after.key?(:FREE),
         o.count_objects_size(h).equal?(h), h.keys.first(2), h[:x], h[:TOTAL] == "t",
         err.() { o.count_objects_size(nil) }, err.() { o.count_objects_size({}.freeze) }, o.method(:count_objects_size).arity,
         [str, ary, set].map(&:size)]
        "##,
    );
}

/// Objects in the states the test above leaves out: a pipe to a process, a
/// stream with characters pushed back or closed, a class with class
/// variables and one with refinements, a Hash with a default, a Rational
/// of big parts.
#[test]
fn memsize_of_less_common_states() {
    run_test_once(
        r##"
        require "objspace"
        size = ObjectSpace.method(:memsize_of)
        pipe = IO.popen(["cat"], "r+")
        pipe.write("ms\n")
        pipe.close_write
        pipe.getc
        reader = File.open("/etc/passwd", "rt")
        reader.ungetc("x" * 300)
        utf16, feed = IO.pipe
        utf16.binmode
        utf16.set_encoding("UTF-16:UTF-8")
        feed.binmode
        feed.write("\xFE\xFF\0m\0s".b)
        feed.close
        utf16.getc
        writer = File.open(File::NULL, "w:UTF-16")
        writer.write("abc")
        closed = File.open("/etc/passwd").tap(&:close)
        cvars = Class.new { 50.times { class_variable_set("@@ms#{_1}", 1) } }
        refined = Module.new { refine(String) { def ms = 1 } }
        ran = Fiber.new { Fiber.yield }
        ran.resume
        conv = Encoding::Converter.new("UTF-8", "US-ASCII", undef: :replace)
        conv.replacement = "!" * 100
        raised = (raise "m" * 1000 rescue $!)
        slice = IO::Buffer.new(1000).slice(0, 10)
        waiting = Thread.new { Thread.stop }
        Thread.pass until waiting.stop?
        res = [pipe, reader, utf16, writer, closed, cvars, refined, ran, Fiber.current, conv, raised, slice, waiting,
               Rational(10**100, 3), $stdin, 1.step(by: 2, to: 9), ObjectSpace::WeakKeyMap.new,
               Hash.new(5), /a/.match("a")].map { size.(_1) > 0 }
        res << (ObjectSpace.memsize_of_all(IO) > 0)
        waiting.kill.join
        [pipe, reader, utf16, writer].each(&:close)
        res
        "##,
    );
}

/// What an object refers to directly: its class and its contents, each
/// once; nil for an immediate, nothing for a number.
#[test]
fn reachable_objects_from() {
    run_test_once(
        r##"
        require "objspace"
        class RofHolder
          def initialize; @a = "iv"; @b = [1]; end
        end
        rof_struct = Struct.new(:a, :b)
        o = ObjectSpace
        names = ->(v) do
          o.reachable_objects_from(v)&.map do |x|
            case x
            when o::InternalObjectWrapper then x.type.to_s
            when Module, String, Integer then x.inspect
            else x.class.to_s
            end
          end&.sort
        end
        x = "q"
        [
          nil, true, 42, :a, 1.5, 1e300 * 1.5, 2**70, Object.new, RofHolder.new, "abc",
          ["a", "b", 1, nil, ["c"]], [x, x], { "k" => "v", 1 => 2 }, Hash.new { "d" },
          ("a".."b"), Complex(1.5, 2), Set["a"], /a/.match("cat"), RuntimeError.new("m"),
          ["q"].each, Mutex.new, Time.now, o::WeakMap.new.tap { _1["a"] = 1 },
        ].map(&names) + [
          o.reachable_objects_from(rof_struct.new("x", 1)) == [rof_struct, "x"],
          o.reachable_objects_from(x)[0].equal?(String),
          o.reachable_objects_from([x])[1].equal?(x),
          names.(proc {}).include?("T_IMEMO"),
        ]
        "##,
    );
}

/// The references of a class are also what its tables hold.
#[test]
fn reachable_objects_from_class() {
    run_test_once(
        r##"
        require "objspace"
        class RofBase; end
        class RofClass < RofBase
          CONST = "cst"
          include Comparable
        end
        o = ObjectSpace
        meta = RofBase.singleton_class
        single = Object.new
        def single.z; end
        res = [
          o.reachable_objects_from(RofBase).values_at(0).include?(meta),
          o.reachable_objects_from(RofBase).include?(Object),
        ]
        refs = o.reachable_objects_from(RofClass)
        res += [
          ["cst", RofBase].map { |v| refs.include?(v) },
          o.reachable_objects_from(single) == [single.singleton_class],
          o.reachable_objects_from(single.singleton_class).include?(single),
          o.reachable_objects_from(Class.new(RofClass)).include?(RofClass),
          o.reachable_objects_from(Module.new { const_set(:XX, "x") }).include?("x"),
        ]
        # The module of an `include`, through the iclass between them.
        deep = refs.grep(o::InternalObjectWrapper).flat_map { |w| o.reachable_objects_from(w) || [] }
        res << (refs + deep).include?(Comparable)
        body = proc {}
        by_proc = Class.new { define_method(:m, &body) }
        all = o.reachable_objects_from(by_proc)
        all += all.grep(o::InternalObjectWrapper).flat_map { |w| o.reachable_objects_from(w) || [] }
        res << all.any?(Proc)
        res
        "##,
    );
}

/// What is not a program's to touch comes in a wrapper, whose references
/// can be asked for in turn.
#[test]
fn reachable_objects_internal() {
    run_test_once(
        r##"
        require "objspace"
        o = ObjectSpace
        q = Queue.new
        q << "in the queue"
        w = o.reachable_objects_from(q).find { |v| o::InternalObjectWrapper === v }
        [
          w.type, w.inspect.sub(/0x\h{16}/, "XX"), w.internal_object_id.class,
          w.internal_object_id == o.reachable_objects_from(q).grep(w.class)[0].internal_object_id,
          o.reachable_objects_from(w).include?("in the queue"),
          w.class.instance_methods(false).sort, w.class.superclass,
          (w.class.new rescue [$!.class, $!.message]),
          (w.class.allocate rescue [$!.class, $!.message]),
          o.reachable_objects_from(("a".."z").to_a[5..]).include?("f"),
          (o.reachable_objects_from rescue $!.class),
        ]
        "##,
    );
    // The variables a block closes over, through its frame; the buffer that
    // substrings share; the class that `extend` shares.
    run_test_no_result_check(
        r##"
        require "objspace"
        o = ObjectSpace
        type_of = ->(v, type) { o.reachable_objects_from(v).find { |x| o::InternalObjectWrapper === x && x.type == type } }
        captured = "captured variable"
        frame = type_of.(proc { captured }, :T_IMEMO)
        raise "frame" unless o.reachable_objects_from(frame).any? { |v| captured.equal?(v) }
        s = "z" * 2000
        root = type_of.(s[1000..], :T_STRING) or raise "root"
        raise "root refers" unless o.reachable_objects_from(root) == []
        raise "extend" unless o.reachable_objects_from(Object.new.extend(Comparable))[0]
        begin
          ObjectSpace.__internal_object_info(1)
          raise "immediate"
        rescue ArgumentError
        end
        "##,
    );
}

/// The roots, by kind; looking at them, or at the references of every
/// object, leaves the collector as it was.
#[test]
fn reachable_objects_from_root() {
    run_test_once(
        r##"
        require "objspace"
        $rof_global = "in a global"
        class RofRoot; end
        roots = ObjectSpace.reachable_objects_from_root
        [
          roots.class, roots.compare_by_identity?,
          %w[vm global_tbl machine_context].map { |k| roots.any? { |name, v| name == k && v.is_a?(Array) } },
          roots.find { |name, _| name == "global_tbl" }[1].any? { |v| $rof_global.equal?(v) },
          (ObjectSpace.reachable_objects_from_root(1) rescue $!.class),
        ]
        "##,
    );
    run_test_no_result_check(
        r##"
        require "objspace"
        require "stringio"
        # What an earlier interpreter of this OS thread left on the heap has
        # classes that this one does not know.
        GC.start
        o = ObjectSpace
        kept = StringIO.new("kept string")
        weak = o::WeakMap.new
        make = -> { 200.times { |i| weak["dead #{i}"] = i } }
        3.times do
          make.()
          n = 0
          o.each_object { |v| n += o.reachable_objects_from(v)&.size || 0 }
          raise "no references" if n < 1000
          o.reachable_objects_from_root
          GC.start(full_mark: false)
          GC.start
          raise "kept" unless kept.string == "kept string"
          raise "collected #{weak.size}" if weak.size > 50
        end
        raise "stringio" unless o.reachable_objects_from(kept).any? { |v| kept.string.equal?(v) }
        "##,
    );
}

/// A dumped object is CRuby's line for it, but for what tells of the heap.
#[test]
fn dump_objects() {
    run_test_once(
        r##"
        require "objspace"
        require "json"
        class DmpHolder
          CONST = "cst"
          def initialize; @a = "iv"; @b = [1]; end
        end
        dmp_struct = Struct.new(:a)
        keys = %w[type frozen bytesize value encoding coderange broken length size ivars name
                  singleton real_class_name fd struct]
        line = ->(v) do
          text = ObjectSpace.dump(v)
          h = JSON.parse(text)
          [h.slice(*keys), h["references"]&.size, text.end_with?("}\n"),
           h["address"].match?(/\A0x\h+\z/), h["memsize"] > 0, h["flags"]["age"].class]
        end
        long = "x" * 300
        [
          [nil, true, false, 1, -5, :abc, :"a\"b", :"日", 1.5, 0.0, -0.1, 1e10].map { ObjectSpace.dump(_1) },
          [
            Object.new, DmpHolder.new, "abc", "日本", "\xff\x00".b, "\xff", (0..127).map(&:chr).join,
            "日".encode("Shift_JIS"), "ab".encode("UTF-16LE"), "ab".freeze, long, "", "".b,
            [], [1, "a"], (1..100).to_a, {}, { "k" => "v", 1 => 2 }, Hash.new(Object.new),
            1..2, 1e300 * 1.5, -1e300, Float::NAN, Float::INFINITY, -Float::INFINITY, 2**70,
            Complex(1, 2), dmp_struct.new("x"), Set["a"], Time.now,
          ].map(&line),
          line.(DmpHolder)[0], line.(DmpHolder.singleton_class)[0], line.(Module.new)[0],
          line.(Class.new)[0], line.(Kernel)[0],
          [proc {}, "x".method(:upcase), String.instance_method(:upcase), binding, [].each, Fiber.new {},
           Thread.current, $stdout].map { |v| line.(v)[0] },
          JSON.parse(ObjectSpace.dump(/ab/))["type"], JSON.parse(ObjectSpace.dump(/a/.match("a")))["type"],
        ]
        "##,
    );
    // What the keys refer to.
    run_test_once(
        r##"
        require "objspace"
        require "json"
        at = ->(v) { JSON.parse(ObjectSpace.dump(v))["address"] }
        of = ->(v) { JSON.parse(ObjectSpace.dump(v)) }
        class DmpBase; end
        class DmpSub < DmpBase; end
        o = Object.new
        default = proc { 1 }
        grown = +""
        2000.times { grown << "x" }
        big = "z" * 5000
        view = big[1000..]
        res = [
          of.(o)["class"] == at.(Object), of.(o)["flags"]["object_id"],
          (o.object_id; of.(o)["flags"]["object_id"] == o.object_id),
          of.([o])["references"] == [at.(o)],
          of.(DmpSub)["superclass"] == at.(DmpBase),
          of.(Hash.new(&default))["default"] == at.(default),
          of.("abc")["embedded"], of.([1])["embedded"], of.(o)["embedded"], of.((1..99).to_a)["embedded"],
          of.(grown)["capacity"] >= 2000, of.(view)["shared"], of.(view)["bytesize"], of.((1..99).to_a[5..])["shared"],
        ]
        GC.start; GC.start; GC.start; GC.start
        res << of.(o)["flags"]["old"]
        "##,
    );
}

/// Where a dump goes.
#[test]
fn dump_output() {
    run_test_once(
        r##"
        require "objspace"
        require "tempfile"
        # What an earlier interpreter of this OS thread left on the heap has
        # classes that this one does not know.
        GC.start
        o = ObjectSpace
        err = ->(&b) { b.call rescue [$!.class, $!.message[/\A[\w :]+/]] }
        res = %i[dump dump_all].map do |m|
          args = m == :dump ? ["abc"] : []
          rest = m == :dump ? {} : { shapes: false }
          held = "abc"
          [:file, nil].map do |output|
            f = o.send(m, *args, output: output, **rest)
            pos = f.pos
            f.rewind
            text = f.read
            [f.class, File.basename(f.path)[/\A[a-z]+/], File.extname(f.path), pos == text.bytesize,
             text.include?('"value":"abc"')]
          ensure
            f.close
            File.unlink(f.path)
          end + [
            Tempfile.create("dmp") do |f|
              f.write("ahead\n")
              same = o.send(m, *args, output: f, **rest).equal?(f)
              f.write("after\n")
              f.rewind
              lines = f.readlines
              [same, lines.first, lines.last, lines.any? { |l| l.include?('"value":"abc"') }]
            end,
            o.send(m, *args, output: :string, **rest).then { |s| [s.class, s.encoding.to_s, s.include?('"value":"abc"')] },
            err.() { o.send(m, *args, output: :other) }, err.() { o.send(m, *args, output: 3) },
          ]
        end
        res << err.() { o.dump_all(output: :string, shapes: "a") } << err.() { o.dump_all(output: :string, since: "a") }
        # Nothing tells the generation of an object while none is traced.
        res << o.dump_all(output: :string, since: GC.count, shapes: false)
        res << o.dump_all(output: :string, since: 0, shapes: false).lines.all? { |l| l.include?('"type":"ROOT"') }
        "##,
    );
    run_test_no_result_check(
        r##"
        require "objspace"
        GC.start
        # A pipe, which CRuby's `dump_all` cannot write a heap to.
        r, w = IO.pipe
        reader = Thread.new { r.read }
        ObjectSpace.dump_all(output: w)
        w.close
        raise "pipe" unless reader.value.lines.size > 1000
        r, w = IO.pipe
        pid = fork do
          STDOUT.reopen(w)
          raise "dump" unless ObjectSpace.dump("abc", output: :stdout).nil?
          raise "dump_all" unless ObjectSpace.dump_all(output: :stdout).nil?
          STDOUT.flush
          exit!(0)
        end
        w.close
        lines = r.readlines
        Process.wait(pid)
        raise unless $?.success? && lines[0].include?('"value":"abc"') && lines.size > 1000
        # A descriptor that cannot be written to.
        f = File.open("/tmp/monoruby_dump_ro_#{$$}", "w+")
        ro = File.open(f.path)
        begin
          ObjectSpace.dump_all(output: ro)
          raise "written"
        rescue IOError, SystemCallError
        ensure
          File.unlink(f.path)
        end
        "##,
    );
}

/// The dump of the heap: every line is JSON, and whatever a line refers to
/// has a line of its own.
#[test]
fn dump_all_is_closed() {
    run_test_no_result_check(
        r##"
        require "objspace"
        require "json"
        class DmpIncl; include Comparable; end
        captured = "in a frame"
        kept = [proc { captured }, ("y" * 5000)[1000..], (1..500).to_a[5..], Object.new.extend(Comparable)]
        junk = Array.new(5000) { Object.new }
        junk = nil
        GC.start
        lines = ObjectSpace.dump_all(output: :string, full: true).lines
        objs = lines.map { |l| JSON.parse(l) }
        types = objs.map { |o| o["type"] }.tally
        raise "roots" unless objs.select { |o| o["type"] == "ROOT" }.map { |o| o["root"] } == %w[vm global_tbl machine_context]
        %w[OBJECT STRING ARRAY HASH CLASS MODULE ICLASS IMEMO DATA NONE].each do |t|
          raise "no #{t}: #{types}" unless types[t]
        end
        known = objs.to_h { |o| [o["address"], o["type"]] }
        objs.each do |o|
          [o["class"], o["superclass"], o["default"], *o["references"]].compact.each do |a|
            raise "dangling #{a} in #{o}" if known[a].nil? || known[a] == "NONE"
          end
        end
        raise "not full" if ObjectSpace.dump_all(output: :string).include?('"type":"NONE"')
        raise "sum" unless objs.sum { |o| o["memsize"] || 0 } > 100_000
        kept
        "##,
    );
}

/// Where an object was allocated: the file, the line and, for the methods
/// that are a frame of their own on both, the method.
#[test]
fn allocation_sites() {
    run_test_once(
        r##"
        require "objspace"
        os = ObjectSpace
        class AlsNode
          def initialize(x)
            @s = "k#{x}"
          end
          attr_reader :s
          def arr = ["a", x = 1,
            "x"]
          def to_s = "K" +
            "s"
          def blk
            [1].map { |i|
              "b#{i}" }[0]
          end
          def self.single
            "s#{1}"
          end
        end
        als = {}
        os.trace_object_allocations do
          k = AlsNode.new(1)
          als[:object] = k
          als[:ivar] = k.s
          als[:array] = k.arr
          als[:element] = k.arr[2]
          als[:block] = k.blk
          als[:single] = AlsNode.single
          # `to_s` runs Ruby in the middle of the instruction.
          als[:interp] = "a#{k}b"
          als[:map] = [1, 2].map { |x|
            "m#{x}" }[1]
          als[:hash] = { a: k,
            b: "u" }
          als[:hash_val] = als[:hash][:b]
          als[:proc] = proc { 1 }
          als[:up] = "abc".upcase
          als[:split] = "a b".split[1]
          als[:struct] = Struct.new(:a).new(1)
          als[:to_a] = [3].each_with_index.to_a
          als[:thread] = Thread.new {
            "thread #{1}" }.value
          als[:fiber] = Fiber.new {
            "fiber #{1}" }.resume
          fiber = Fiber.new { Fiber.yield(1)
            2 }
          fiber.resume; fiber.resume
          als[:after_fiber] = [k]
          als[:send] = k.send(:blk)
          als[:eval] = eval("[k,\n'e']", binding, "als_eval.rb", 40)[1]
          als[:kw] = ->(a: "kw#{1}") { a }.call
          als[:exc] = (raise "x" rescue $!)
        end
        after = Object.new
        [
          als.map { |key, v| [key, os.allocation_sourcefile(v) == (key == :eval ? "als_eval.rb" : __FILE__),
                              os.allocation_sourceline(v), os.allocation_generation(v).class] },
          %i[ivar array element block single interp up split hash proc].map { |key|
            [os.allocation_method_id(als[key]), os.allocation_class_path(als[key])] },
          [after, 1, nil, :a, 1.5, "lit".freeze].map { |v|
            [os.allocation_sourcefile(v), os.allocation_sourceline(v), os.allocation_method_id(v),
             os.allocation_class_path(v), os.allocation_generation(v)] },
        ]
        "##,
    );
}

/// Starts and stops are counted, the records outlive the last stop, and
/// `clear` does not end the recording.
#[test]
fn allocation_trace_nesting() {
    run_test_once(
        r##"
        require "objspace"
        os = ObjectSpace
        line = ->(o) { os.allocation_sourceline(o).class }
        res = [os.trace_object_allocations_stop, os.trace_object_allocations_clear]
        res << os.trace_object_allocations_start << os.trace_object_allocations_start
        a = Object.new
        res << os.trace_object_allocations_stop
        b = Object.new
        res << os.trace_object_allocations { c = Object.new; line.(c) }
        d = Object.new
        res << [a, b, d].map(&line) << os.trace_object_allocations_clear << [a, b, d].map(&line)
        e = Object.new
        res << line.(e)
        res << os.trace_object_allocations_stop << os.trace_object_allocations_stop
        f = Object.new
        res << [e, f].map(&line)
        res << (os.trace_object_allocations { raise "x" } rescue $!.message)
        g = Object.new
        res << line.(g) << os.trace_object_allocations_clear << line.(e)
        begin
          os.trace_object_allocations_debug_start
          h = Object.new
        ensure
          os.trace_object_allocations_stop
        end
        res << line.(h) << os.trace_object_allocations_clear << line.(h)
        "##,
    );
}

/// A record goes with its object: a cell that is handed out again has not
/// the one of the object before.
#[test]
fn allocation_records_and_the_collector() {
    run_test_no_result_check(
        r##"
        require "objspace"
        os = ObjectSpace
        GC.start
        def als_fill(n) = Array.new(n) { |i| "f#{i}" }
        gen = GC.count
        os.trace_object_allocations_start
        kept = als_fill(5_000)
        als_fill(12_000)
        os.trace_object_allocations_stop
        GC.start
        GC.start(full_mark: false)
        raise "lost" unless kept.all? { |s| os.allocation_sourceline(s) == 5 && os.allocation_generation(s) >= gen }
        fresh = als_fill(12_000)
        raise "stale" unless fresh.all? { |s| os.allocation_sourceline(s).nil? }
        # Whole pages go, and the next records make new ones.
        kept = fresh = nil
        3.times { GC.start }
        later = nil
        os.trace_object_allocations { later = als_fill(9_000) }
        raise "later" unless later.all? { |s| os.allocation_sourceline(s) == 5 }
        os.trace_object_allocations_clear
        "##,
    );
}

/// Compiled code gives way while allocations are recorded, and comes back;
/// TracePoints run at the same time.
#[test]
fn allocation_trace_and_compiled_code() {
    run_test_once(
        r##"
        require "objspace"
        os = ObjectSpace
        def als_make(i)
          [i,
           "v#{i}"]
        end
        def als_loop(n, at)
          out = nil
          i = 0
          while i < n
            ObjectSpace.trace_object_allocations_start if i == at
            out = als_make(i)
            i += 1
          end
          out
        end
        als_loop(1000, -1)
        res = []
        3.times do
          v = als_loop(1000, 500)
          res << os.allocation_sourceline(v) << os.allocation_sourceline(v[1])
          os.trace_object_allocations_stop
          res << os.allocation_sourceline(als_loop(1000, -1))
        end
        events = []
        me = Thread.current
        tp = TracePoint.new(:call, :line, :return) { |t|
          events << [t.event, t.lineno] if t.method_id == :als_make && Thread.current == me }
        call = TracePoint.new(:call) { |t| events << "c#{t.lineno}" if t.method_id == :als_make }
        os.trace_object_allocations_start
        x = tp.enable { als_make(1) }
        y = call.enable { als_make(2) }
        z = als_make(3)
        res << [x, y, z].map { |v| [os.allocation_sourceline(v), os.allocation_sourceline(v[1])] }
        tp.enable
        os.trace_object_allocations_stop
        w = als_make(4)
        tp.disable
        res << events << os.allocation_sourceline(w)
        res << als_loop(1000, -1)
        os.trace_object_allocations_clear
        res
        "##,
    );
}

/// Every thread and fiber has its allocations recorded under its own frame.
#[test]
fn allocation_sites_of_threads() {
    run_test_once(
        r##"
        require "objspace"
        os = ObjectSpace
        os.trace_object_allocations_start
        threads = [
          Thread.new { Array.new(200) { |i| Thread.pass if i % 20 == 0
            "a#{i}" } },
          Thread.new { Array.new(200) { |i| Thread.pass if i % 20 == 0; "b#{i}" } },
          Thread.new { Enumerator.new { |y| 100.times { |i|
            y << "c#{i}" } }.then { |e| Array.new(100) { e.next } } },
        ]
        r, w = IO.pipe
        # Woken inside `read`, after others have run.
        reader = Thread.new {
          r.read }
        lines = threads.map { |t| t.value.map { |s| os.allocation_sourceline(s) }.uniq }
        w.write("piped"); w.close
        lines << os.allocation_sourceline(reader.value)
        os.trace_object_allocations_stop
        os.trace_object_allocations_clear
        lines
        "##,
    );
}

/// What a dump says of where an object came from.
#[test]
fn dump_allocation_sites() {
    run_test_once(
        r##"
        require "objspace"
        require "json"
        GC.start
        os = ObjectSpace
        def als_dumped
          "d#{1}"
        end
        keys = %w[file line method generation]
        of = ->(text) { h = JSON.parse(text); h["file"] = h["file"] == __FILE__ if h["file"]; h["generation"] &&= 0; h.slice(*keys).to_a }
        os.trace_object_allocations_start
        a = als_dumped
        GC.start
        gen = GC.count
        b = als_dumped
        os.trace_object_allocations_stop
        c = als_dumped
        res = [a, b, c].map { |v| of.(os.dump(v)) }
        res << os.dump(a)[/"file".*"memsize"/].sub(__FILE__, "F").sub(/\d+, "memsize/, "_")
        since = ->(n) {
          at = os.dump_all(output: :string, since: n, shapes: false).lines.map { |l| JSON.parse(l)["address"] }
          [a, b, c].map { |v| at.include?(JSON.parse(os.dump(v))["address"]) }
        }
        res << since.(0) << since.(gen) << since.(gen + 1000)
        os.trace_object_allocations_clear
        res << of.(os.dump(a)) << since.(gen)
        "##,
    );
}

/// `require "objspace/trace"` records from there on and has `p` tell.
#[test]
fn objspace_trace() {
    run_test_once(
        r##"
        require "stringio"
        out, $stdout = $stdout, StringIO.new
        old_p = Kernel.instance_method(:p)
        $VERBOSE, verbose = nil, $VERBOSE
        begin
          require "objspace/trace"
          a = "foo"
          b = [a,
            "b" + "c"]
          p a, b[1], 42
          $stdout.string.gsub(__FILE__, "F")
        ensure
          ObjectSpace.trace_object_allocations_stop
          Kernel.define_method(:p, old_p)
          $stdout, $VERBOSE = out, verbose
        end
        "##,
    );
}
