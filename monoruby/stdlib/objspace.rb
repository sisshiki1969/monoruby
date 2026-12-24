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
# The sizes (`memsize_of`, `memsize_of_all`, `count_objects_size`),
# `count_symbols` and `count_tdata_objects` are real. Every other function
# is still a stub (#1951): it takes the arguments CRuby's takes and answers
# with a value of the same kind, but counts and records nothing.
# That is enough for a program that calls them on the way to something else
# (the debug gem requires this file unconditionally).
#
# - The allocation-site queries answer nil, as CRuby's do for an object
#   allocated while `trace_object_allocations` is off, and the tracer
#   itself only runs its block.
# - `count_nodes` and `count_imemo_objects` count nothing, and the
#   references of an object are an empty Array.
# - `dump`, `dump_all` and `dump_shapes` raise NotImplementedError: a heap
#   dump with nothing in it would only mislead whoever reads the file.

module ObjectSpace
  module_function

  # The file *obj* was allocated in, recorded by the allocation tracer.
  def allocation_sourcefile(obj) = nil

  # The line *obj* was allocated on, recorded by the allocation tracer.
  def allocation_sourceline(obj) = nil

  # The class of the method *obj* was allocated in.
  def allocation_class_path(obj) = nil

  # The name of the method *obj* was allocated in.
  def allocation_method_id(obj) = nil

  # The GC generation *obj* was allocated in.
  def allocation_generation(obj) = nil

  # Runs the block. Nothing is recorded.
  def trace_object_allocations = yield

  def trace_object_allocations_start = nil
  def trace_object_allocations_stop = nil
  def trace_object_allocations_clear = nil
  def trace_object_allocations_debug_start = nil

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

  # nil for an immediate, as in CRuby.
  def reachable_objects_from(obj) = memsize_of(obj) == 0 ? nil : []
  def reachable_objects_from_root = {}

  def internal_class_of(obj) = ::Kernel.instance_method(:class).bind_call(obj)

  def internal_super_of(obj)
    raise ArgumentError, "class or module is expected" unless Module === obj
    Class === obj ? obj.superclass : nil
  end

  def dump(obj, output: :string)
    raise NotImplementedError, "ObjectSpace.dump is not implemented on monoruby"
  end

  def dump_all(output: :file, full: false, since: nil, shapes: true)
    raise NotImplementedError, "ObjectSpace.dump_all is not implemented on monoruby"
  end

  def dump_shapes(output: :file, since: 0)
    raise NotImplementedError, "ObjectSpace.dump_shapes is not implemented on monoruby"
  end
end
