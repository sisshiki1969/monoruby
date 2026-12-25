//! Who frees the memory behind a `Fiddle::Pointer`, and when, and the
//! writes through one (`Fiddle::Pointer#[]=`).
extern crate monoruby;
use monoruby::tests::*;

/// How many objects the lifetime tests make: under `gc-stress` every
/// safepoint collects, so a few will do.
const N: usize = if cfg!(feature = "gc-stress") { 20 } else { 300 };

// #3073: a block `Pointer.malloc` made without a free function is not freed
// with the Pointer. fiddle/struct.rb makes a struct from the address and
// drops the Pointer.
#[test]
fn a_struct_keeps_its_memory() {
    run_test_once(&format!(
        r#"
        require "fiddle/import"
        m = Module.new {{ extend Fiddle::Importer }}
        st = m.struct(["int a", "int b[31]"])
        ss = {N}.times.map {{ |i| s = st.malloc(Fiddle::RUBY_FREE); s.a = i; s }}
        addresses = {N}.times.map {{ |i| q = Fiddle::Pointer.malloc(128); q[0, 4] = [i].pack("l"); q.to_i }}
        5.times {{ GC.start }}
        other = {N}.times.map {{ "z" * 128 }}
        r = [ss.each_with_index.count {{ |s, i| s.a != i }}]
        r << addresses.each_with_index.count {{ |a, i| Fiddle::Pointer.new(a)[0, 4].unpack1("l") != i }}
        addresses.each {{ |a| Fiddle.free(a) }}
        r << other.uniq.size
        "#
    ));
}

// #3073: a `Fiddle::Function` holds the closure it calls.
#[test]
fn a_function_keeps_its_closure() {
    run_test_once(&format!(
        r#"
        require "fiddle"
        int = Fiddle::TYPE_INT
        cl = Class.new(Fiddle::Closure) {{ def call(a) = a + 1 }}
        gone = 0
        count = proc {{ gone += 1 }}
        fs = {N}.times.map do
          c = cl.new(int, [int])
          ObjectSpace.define_finalizer(c, count)
          Fiddle::Function.new(c, [int], int)
        end
        5.times {{ GC.start }}
        [gone, fs.sum {{ |f| f.call(1) }} == 2 * fs.size]
        "#
    ));
}

// The free function is called with the address when the Pointer is
// collected, unless the memory was freed or given up before. It is
// `close(2)` here and the address the write end of a pipe, so that the
// other end sees it.
#[test]
fn the_free_function_runs_with_the_collection() {
    run_test_once(
        r#"
        require "fiddle"
        libc = Fiddle.dlopen(nil)
        close = libc["close"]
        # F_DUPFD_CLOEXEC, not dup(2): a process another test spawns must not
        # inherit the write end, or it would keep the pipe open.
        fcntl = Fiddle::Function.new(libc["fcntl"], [Fiddle::TYPE_INT, Fiddle::TYPE_INT, Fiddle::TYPE_VARIADIC], Fiddle::TYPE_INT)
        dupfd = RUBY_PLATFORM.include?("darwin") ? 67 : 1030
        make = lambda do |n, &b|
          n.times.map do
            r, w = IO.pipe
            fd = fcntl.call(w.fileno, dupfd, Fiddle::TYPE_INT, 0)
            w.close
            b.call(fd)
            [r, fd]
          end
        end
        closed = ->(ends) { ends.count { |r, _| r.read_nonblock(1, exception: false).nil? } }
        dropped = make.(20) { |fd| Fiddle::Pointer.new(fd, 0, close) }
        held = []
        kept = make.(20) { |fd| held << Fiddle::Pointer.new(fd, 0, close) }
        given_up = make.(20) { |fd| Fiddle::Pointer.new(fd, 0, close).free = nil }
        no_function = make.(20) { |fd| Fiddle::Pointer.new(fd) }
        freed = make.(20) { |fd| q = Fiddle::Pointer.new(fd, 0, close); q.call_free; q.call_free }
        5.times { GC.start }
        # (CRuby scans the machine stack, which may still have one or two.)
        res = [closed.(dropped) >= 15, closed.(kept), closed.(given_up), closed.(no_function), closed.(freed)]
        held.each(&:call_free)
        res << closed.(kept) << held.all?(&:freed?)
        [given_up, no_function].each { |ends| ends.each { |_, fd| IO.for_fd(fd).close } }
        res
        "#,
    );
}

// #3074: one byte with one offset; `len` bytes of a String or of the memory
// at an address with a length.
#[test]
fn pointer_aset() {
    run_test_once(
        r#"
        require "fiddle"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        pt = Fiddle::Pointer
        q = pt.malloc(64, Fiddle::RUBY_FREE)
        r = [(q[0] = 1), q[0]]
        q[1] = 300
        q[2] = -1
        q[3] = 65.9
        r << q[0, 4].bytes
        r << err.() { q[0] = "abc" } << err.() { q[0] = nil } << err.() { q[0] = 2**40 }
        q[8, 3] = "abcdef"
        r << q[8, 6]
        q[16, 6] = "hello"
        r << q[16, 6]
        q[24, 4] = pt["wxyz1"]
        r << q[24, 5]
        q[32, 4] = q.to_i + 8
        r << q[32, 5]
        r << err.() { q[0, 2] = nil }.first << err.() { q[0, 2] = :a }.first
        null = pt.new(0)
        r << err.() { null[0] } << err.() { null[0, 1] } << err.() { null[0] = 1 } << err.() { null[0, 1] = "a" }
        r
        "#,
    );
}

#[test]
fn pointer_free_function() {
    run_test_once(
        r#"
        require "fiddle"
        err = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message]; end }
        pt = Fiddle::Pointer
        free = Fiddle::RUBY_FREE
        q = pt.malloc(64, free)
        r = [q[0, 64] == "\0" * 64, q.free.class, q.free.to_i == free, q.freed?, q.call_free, q.freed?, q.null?, q.call_free]
        q = pt.malloc(4)
        r << q.free << q.call_free << q.freed?
        q.free = free
        r << (q.free.to_i == free)
        q.free = nil
        r << q.free
        q.free = Fiddle::Function.new(free, [Fiddle::TYPE_VOIDP], Fiddle::TYPE_VOID)
        r << (q.free.to_i == free) << q.call_free << q.freed?
        r << err.() { pt.malloc(4) {} }
        inner = nil
        r << pt.malloc(8, free) { |b| inner = b; b[0, 3] = "abc"; b[0, 3] } << inner.freed?
        r << pt.malloc(0, free).null?
        # A closure as the function.
        got = []
        cl = Class.new(Fiddle::Closure) { define_method(:call) { |b| got << b.class; Fiddle.free(b.to_i); nil } }
        q = pt.malloc(4, cl.new(Fiddle::TYPE_VOID, [Fiddle::TYPE_VOIDP]))
        q.call_free
        q.call_free
        r << got << q.freed?
        r << err.() { pt.new(nil) } << Integer(pt.new(12)) << pt.new(pt.new(12)).to_i
        # What an address was taken from is held with it.
        kept = pt.new(pt[("held " + "by the pointer").b])
        3.times { GC.start }
        r << kept[0, 19]
        "#,
    );
}

// The low-level primitives check what they are given.
#[test]
fn primitives_check_their_arguments() {
    run_test_no_result_check(
        r#"
        require "fiddle"
        address = Fiddle.malloc(8)
        [
          [TypeError, -> { Fiddle.___write_bytes(address, 1) }],
          [TypeError, -> { Fiddle.___write_bytes(address, nil) }],
          [RuntimeError, -> { Fiddle.___write_bytes(0, "a") }],
          [RuntimeError, -> { Fiddle.___block_new(address, 8, 0) }],
          [TypeError, -> { Fiddle.___block_disown(address) }],
        ].each do |expected, code|
          begin
            code.call
            raise "nothing raised"
          rescue expected
          end
        end
        block = Fiddle.___block_new(address, 8, Fiddle::RUBY_FREE)
        raise "disown" unless [Fiddle.___block_disown(block), Fiddle.___block_disown(block)] == [true, false]
        Fiddle.free(address)
        raise "null" if Fiddle.___block_disown(Fiddle.___block_new(0, 8, Fiddle::RUBY_FREE))
        "#,
    );
}
