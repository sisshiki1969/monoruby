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
# What is here: the allocation-site queries. monoruby does not record
# where objects were allocated, which is what CRuby answers too for every
# object allocated while `trace_object_allocations` is off: nil. That is
# all the debug gem asks (`p` / `pp` print "allocated at" when there is
# an answer), and it requires this file unconditionally.
#
# What is not (#1951): the allocation tracer itself
# (`trace_object_allocations` and its `_start` / `_stop` / `_clear`),
# the size and count queries (`memsize_of`, `count_objects_size`, ...),
# `reachable_objects_from` and `dump`. They are left undefined rather
# than answering wrongly, so `respond_to?` tells a library the truth.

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
end
