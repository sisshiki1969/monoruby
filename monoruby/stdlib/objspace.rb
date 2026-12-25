# frozen_string_literal: true
#
# objspace for monoruby: the part of CRuby's `ext/objspace` that answers
# without the VM's internals.
#
# CRuby's objspace.so is written against the collector and the allocator
# (`rb_objspace_each_objects`, `rb_obj_memsize_of`, the allocation
# tracer's NEWOBJ / FREEOBJ hooks), so unlike `ext/date` or `ext/zlib` it
# cannot be built on the C API layer, and the host CRuby's objspace.so
# found on `$LOAD_PATH` is rightly refused.
#
# The sizes (`memsize_of`, `memsize_of_all`, `count_objects_size`), the
# references (`reachable_objects_from`, `reachable_objects_from_root`), the
# dumps (`dump`, `dump_all`), the allocation tracer, `count_symbols` and
# `count_tdata_objects` are real. What there is nothing for here:
#
# - `count_nodes` and `count_imemo_objects` count nothing.
# - `dump_shapes` raises NotImplementedError: there are no object shapes.

module ObjectSpace
  # Stands for an object that is not a program's to touch, wherever a
  # reference leads to one: a captured frame, an iclass, the root of a
  # shared buffer, the Array inside a Thread::Queue. What it refers to can
  # be asked for as for any other object.
  class InternalObjectWrapper
    def self.allocate
      raise TypeError, "allocator undefined for #{self}"
    end

    def self.new(*) = allocate

    # The type of the object, as a Symbol like :T_IMEMO.
    def type = ObjectSpace.__internal_object_info(self)[0]

    # The `object_id` of the object.
    def internal_object_id = ObjectSpace.__internal_object_info(self)[2]

    def inspect
      type, address, _ = ObjectSpace.__internal_object_info(self)
      format("#<InternalObject:0x%016x %s>", address, type)
    end
  end

  module_function

  # The file *obj* was allocated in, or nil if that was not recorded.
  def allocation_sourcefile(obj) = __alloc_info(obj)&.at(0)

  # The line *obj* was allocated on.
  def allocation_sourceline(obj) = __alloc_info(obj)&.at(1)

  # The name of the class of the method *obj* was allocated in.
  def allocation_class_path(obj) = __alloc_info(obj)&.at(2)

  # The name of the method *obj* was allocated in.
  def allocation_method_id(obj) = __alloc_info(obj)&.at(3)

  # How many times the GC had run when *obj* was allocated (`GC.count`).
  def allocation_generation(obj) = __alloc_info(obj)&.at(4)

  # Records where the objects made in the block are allocated. Nothing is
  # compiled meanwhile.
  def trace_object_allocations
    trace_object_allocations_start
    begin
      yield
    ensure
      trace_object_allocations_stop
    end
  end

  def trace_object_allocations_start = __alloc_trace_start

  # The records stay, also those of `trace_object_allocations`, until
  # `trace_object_allocations_clear` or until their object is gone.
  def trace_object_allocations_stop = __alloc_trace_stop

  def trace_object_allocations_clear = __alloc_trace_clear

  # CRuby also has its crash report list the recorded objects from here on.
  def trace_object_allocations_debug_start = __alloc_trace_start

  # The bytes *obj* takes: its heap cell (64 bytes, whatever the class) and
  # the memory it owns outside of it. 0 for an immediate. A buffer Strings
  # or Arrays share is not in the size of any of them, as in CRuby.
  def memsize_of(obj) = __memsize_of(obj)

  # The bytes of all the objects, or of those that are a *klass*.
  def memsize_of_all(...) = __memsize_of_all(...)

  # The bytes of the objects of each type.
  def count_objects_size(result = {})
    __store_counts(result, __count_objects_size)
  end

  # Every Symbol is an entry of one table that never shrinks, so all of
  # them are CRuby's static ones.
  def count_symbols(result = {})
    count = Symbol.all_symbols.size
    __store_counts(result, [:mortal_dynamic_symbol, 0, :immortal_dynamic_symbol, 0,
                            :immortal_static_symbol, count, :immortal_symbol, count])
  end

  # The `T_DATA` objects by class. A class whose instances CRuby keeps in
  # C structs counts here also where monoruby writes it in Ruby.
  def count_tdata_objects(result = {})
    __store_counts(result, __count_tdata_objects)
  end

  # Nothing of what these count exists here: AST nodes on the heap, and
  # the objects of CRuby's VM.
  def count_nodes(result = {}) = __store_counts(result, [])
  def count_imemo_objects(result = {}) = __store_counts(result, [])

  # The objects *obj* refers to directly, its class among them, or nil for
  # an immediate.
  def reachable_objects_from(obj)
    __reachable_objects_from(obj, InternalObjectWrapper)
  end

  # What the interpreter itself refers to, by the kind of root: the VM's
  # tables, the global variables, the stacks.
  def reachable_objects_from_root
    result = {}.compare_by_identity
    __reachable_objects_from_root(InternalObjectWrapper).each_slice(2) do |name, objects|
      result[name] = objects
    end
    result
  end

  def internal_class_of(obj) = ::Kernel.instance_method(:class).bind_call(obj)

  def internal_super_of(obj)
    raise ArgumentError, "class or module is expected" unless Module === obj
    Class === obj ? obj.superclass : nil
  end

  # A line of JSON that describes *obj*, with CRuby's keys.
  def dump(obj, output: :string)
    out = __dump_output(output, "rubyobj")
    out << __dump(obj)
    output == :stdout ? nil : out
  end

  # A line of JSON for each root and for each object of the heap.
  #
  # *shapes* is there for CRuby's sake: this heap has none.
  def dump_all(output: :file, full: false, since: nil, shapes: true)
    Integer === shapes || !shapes || shapes == true or
      raise TypeError, "no implicit conversion of #{shapes.class} into Integer"
    out = __dump_output(output, "rubyheap")
    if IO === out && out.stat.file?
      # Straight to the file: the text can be as large as the heap.
      out.flush
      __dump_all(full, since, out.fileno)
    else
      out << __dump_all(full, since)
    end
    output == :stdout ? nil : out
  end

  # Where a dump goes, by the argument *output*.
  def __dump_output(output, name)
    case output
    when :file, nil
      require "tempfile"
      Tempfile.create([name, ".json"])
    when :stdout
      STDOUT
    when :string
      +""
    when IO
      output
    else
      raise ArgumentError, "wrong output option: #{output.inspect}"
    end
  end

  def dump_shapes(output: :file, since: 0)
    raise NotImplementedError, "ObjectSpace.dump_shapes is not implemented on monoruby"
  end
end
