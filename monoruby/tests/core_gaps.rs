extern crate monoruby;
use monoruby::tests::*;

// Small methods and constants of the core that were missing (#2592).

#[test]
fn kernel_iterator_p_and_random_seed() {
    run_test(
        r#"
        def m = iterator?
        Random.srand(42)
        [m { }, m, Random.seed, Random.seed.class]
        "#,
    );
}

#[test]
fn enumerator_producer() {
    run_test(
        r##"
        def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
        e = Enumerator.produce(1, &:succ)
        res = [e.inspect.sub(/0x\h+/, "XX"), e.size, e.take(3), e.next, e.next, e.peek, e.class]
        res << e.lazy.map { _1 * 2 }.first(2)
        res << [-> { 7 }, nil, 3, 2.5, Float::INFINITY].map { |s| Enumerator.produce(size: s) { 1 }.size }
        res << t { Enumerator.produce(size: "x") { 1 } }
        res << Enumerator.produce { raise StopIteration }.to_a
        a = [1, 2]
        res << Enumerator.produce { a.shift or raise StopIteration }.to_a
        res << Enumerator.produce(1) { |x| raise StopIteration if x > 2; x + 1 }.to_a
        res << Enumerator.produce(1, &:succ).each { |x| raise StopIteration if x > 2 }
        res << Enumerator.produce(1, &:succ).each { |x| break x if x > 2 }
        res << Enumerator.produce([1, 2]) { |a, b| [b, a + b] }.take(3)
        res << [Enumerator::Producer.superclass, Enumerator::Producer.instance_methods(false)]
        res << [Enumerator::Producer.new.instance_variables, t { Enumerator::Producer.new.each { } }]
        res << t { Enumerator.produce(1, 2) { } } << t { Enumerator.produce(1) }
        res << t { Enumerator.produce(1, foo: 1) { } } << t { Enumerator.produce(foo: 1, bar: 2) { } }
        "##,
    );
}

#[test]
fn constants_and_errno_noerror() {
    run_test(
        r#"
        [
          File::FNM_SHORTNAME, File::Constants::FNM_SHORTNAME,
          File::Constants.const_defined?(:NOATIME) == IO.const_defined?(:NOATIME),
          [IO::SEEK_DATA, IO::SEEK_HOLE].sort,
          IO::EINPROGRESSWaitReadable.ancestors.first(3),
          Errno::NOERROR::Errno, Errno::NOERROR.superclass, Errno::NOERROR.new.errno,
          SystemCallError.new(0).class,
          Errno::EDOOFUS.equal?(Errno::NOERROR), Errno::ECAPMODE.name, Errno::EIPSEC,
          Errno.constants.include?(:EDOOFUS),
        ]
        "#,
    );
}

#[test]
fn module_functions_and_binding_irb() {
    run_test(
        r#"
        o = Object.new.extend(FileTest)
        res = [o.send(:empty?, "/dev/null"), o.send(:zero?, "/dev/null")]
        res << (FileTest.singleton_methods - FileTest.private_instance_methods).sort
        res << FileTest.public_instance_methods(false)
        res << ObjectSpace.private_instance_methods(false).sort
        res << ObjectSpace.public_instance_methods(false)
        os = Object.new.extend(ObjectSpace)
        res << os.send(:garbage_collect) << os.send(:count_objects).class
        res << Object.new.extend(Process).private_methods.include?(:detach)
        res << [binding.respond_to?(:irb), Binding.instance_method(:irb).arity]
        "#,
    );
}

#[test]
fn gc_stat_heap() {
    run_test(
        r##"
        def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
        h = { x: 1 }
        all = {}
        [
          GC.stat_heap.class, GC.stat_heap[0].class, GC.stat_heap(0).keys,
          GC.stat_heap(0).values.all?(Integer), GC.stat_heap(0, :slot_size).class,
          GC.stat_heap(0, h).equal?(h), h.keys, GC.stat_heap(nil, all).equal?(all), all[0].class,
          t { GC.stat_heap(-1) }, t { GC.stat_heap(0, :bogus) }, t { GC.stat_heap(nil, :slot_size) },
          t { GC.stat_heap("a") }, t { GC.stat_heap(0, 1) }, t { GC.stat_heap(0, "slot_size") },
          GC.method(:stat_heap).arity, GC.method(:stat_heap).parameters,
        ]
        "##,
    );
}
