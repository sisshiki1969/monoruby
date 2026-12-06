# frozen_string_literal: true
# monoruby-hidden-ivars: true
# monoruby-untraced: true
#
# TracePoint.
#
# CRuby's trace_point.rb over vm_trace.c; here the class is this file over
# the primitives of src/builtins/tracepoint.rs, which keep the table of
# enabled hooks and raise the events. Nothing of it exists until the
# constant is referenced: startup.rb registers `TracePoint` as an autoload
# of this file, so a program that traces nothing does not pay for loading
# it. See doc/tracepoint.md for what is raised and what is not yet.
#
# The state of a TracePoint (its events, its block, the thread it is
# limited to) is in hidden instance variables, as CRuby keeps it in the
# object's C struct (doc/hidden_ivars.md).
#
# `monoruby-untraced`: nothing in this file raises an event. `enable` and
# `disable` are C functions in CRuby, and a tracer must not be told about
# the lines of the method that switched it on.
#
class TracePoint
  class << self
    def new(*events, &blk)
      flags = 0
      if events.empty?
        # RUBY_EVENT_TRACEPOINT_ALL, as far as the events are raised.
        flags = ::Kernel.__tp_event_flag(:__all)
      else
        # Not `each`: Array#each is Ruby, and its frames would raise the
        # events of the hooks that are enabled (as would those of every
        # Ruby-written core method called from here).
        i = 0
        while i < events.size
          flags |= __event_flag(events[i])
          i += 1
        end
      end
      ::Kernel.raise ::ArgumentError, "must be called with a block" unless blk
      __new(flags, blk)
    end

    # `rb_tracepoint_new` of the C API comes in here too, with the
    # `rb_event_flag_t` it was given.
    def __new(flags, blk)
      tp = __allocate
      tp.__send__(:__setup, flags, blk)
      tp
    end
    private :__new

    def trace(*events, &blk)
      tp = new(*events, &blk)
      tp.enable
      tp
    end

    # "Internal information of TracePoint", implementation specific in
    # CRuby as well.
    def stat
      {}
    end

    def allow_reentry(&blk)
      ::Kernel.__tp_allow_reentry(&blk)
    end

    alias __allocate allocate
    private :__allocate

    # The events and names of a trace func (`set_trace_func`), CRuby's
    # RUBY_EVENT_ALL.
    TRACE_FUNC_EVENTS = {
      line: "line", class: "class", end: "end", call: "call", return: "return",
      c_call: "c-call", c_return: "c-return", raise: "raise",
    }.freeze
    private_constant :TRACE_FUNC_EVENTS

    # `set_trace_func` (*thread* nil) / `Thread#set_trace_func`, or
    # `Thread#add_trace_func` (*add*): each trace func is a TracePoint of
    # its own, kept here by the thread it is for (:all for every thread).
    def __trace_func(handler, thread, add)
      funcs = (@__trace_funcs ||= {})
      key = thread || :all
      unless add
        old = funcs.delete(key) || []
        i = 0
        while i < old.size
          old[i].disable
          i += 1
        end
        return if handler.nil?
      end
      tp = new(*TRACE_FUNC_EVENTS.keys) do |t|
        handler.call(TRACE_FUNC_EVENTS[t.event], t.path, t.lineno, t.method_id, t.binding, t.defined_class)
      end
      tp.enable(target_thread: thread)
      (funcs[key] ||= []) << tp
    end

    def allocate
      ::Kernel.raise ::TypeError, "allocator undefined for #{self}"
    end

    private

    def __event_flag(event)
      unless ::Symbol === event
        sym = event.respond_to?(:to_sym) ? event.to_sym : nil
        unless ::Symbol === sym
          ::Kernel.raise ::TypeError, "no implicit conversion of #{__builtin_class_name(event)} into Symbol"
        end
        event = sym
      end
      ::Kernel.__tp_event_flag(event) || ::Kernel.raise(::ArgumentError, "unknown event: #{event}")
    end
  end

  def enable(target: nil, target_line: nil, target_thread: :default, &blk)
    previous = ::Kernel.__tp_enabled(self)
    if target_thread == :default
      target_thread = blk && target.nil? && target_line.nil? ? ::Thread.current : nil
    end
    if target_thread
      ::Kernel.raise ::ArgumentError, "can not override target_thread filter" if @__thread
      unless ::Thread === target_thread
        ::Kernel.raise ::TypeError, "wrong argument type #{__builtin_class_name(target_thread)} (expected VM/thread)"
      end
    else
      target_thread = nil
    end
    if target.nil?
      ::Kernel.raise ::ArgumentError, "only target_line is specified" unless target_line.nil?
      ::Kernel.raise ::ArgumentError, "can't nest-enable a targeting TracePoint" if @__targeted
    else
      ::Kernel.raise ::ArgumentError, "can't nest-enable a targeting TracePoint" if previous
      unless target_line.nil?
        if @__events & 1 == 0
          ::Kernel.raise ::ArgumentError, "target_line is specified, but line event is not specified"
        end
        unless ::Integer === target_line
          unless target_line.respond_to?(:to_int)
            ::Kernel.raise ::TypeError, "no implicit conversion of #{__builtin_class_name(target_line)} into Integer"
          end
          target_line = target_line.to_int
        end
      end
    end
    ::Kernel.__tp_enable(self, @__events, @__proc, target_thread, target, target_line)
    @__thread = target_thread
    @__targeted = !target.nil?
    return previous unless blk
    begin
      yield
    ensure
      __disable unless previous
    end
  end

  def disable(&blk)
    if blk && @__targeted
      ::Kernel.raise ::ArgumentError, "can't disable a targeting TracePoint in a block"
    end
    previous = __disable
    return previous unless blk
    begin
      yield
    ensure
      ::Kernel.__tp_enable(self, @__events, @__proc, nil, nil, nil) if previous
    end
  end

  def enabled?
    ::Kernel.__tp_enabled(self)
  end

  def inspect
    event = ::Kernel.__tp_attr(:active)
    case event
    when nil
      "#<TracePoint:#{enabled? ? "enabled" : "disabled"}>"
    when :call, :c_call, :return, :c_return
      "#<TracePoint:#{event} '#{method_id}' #{path}:#{lineno}>"
    when :thread_begin, :thread_end
      "#<TracePoint:#{event} #{::Kernel.__tp_attr(:self)}>"
    else
      "#<TracePoint:#{event} #{path}:#{lineno}>"
    end
  end

  def event
    ::Kernel.__tp_attr(:event)
  end

  def path
    ::Kernel.__tp_attr(:path)
  end

  def lineno
    ::Kernel.__tp_attr(:lineno)
  end

  def method_id
    ::Kernel.__tp_attr(:method_id)
  end

  def callee_id
    ::Kernel.__tp_attr(:callee_id)
  end

  def defined_class
    ::Kernel.__tp_attr(:defined_class)
  end

  def binding
    ::Kernel.__tp_attr(:binding)
  end

  def self
    ::Kernel.__tp_attr(:self)
  end

  def raised_exception
    ::Kernel.__tp_attr(:raised_exception)
  end

  def return_value
    ::Kernel.__tp_attr(:return_value)
  end

  def parameters
    ::Kernel.__tp_attr(:parameters)
  end

  def eval_script
    ::Kernel.__tp_attr(:eval_script)
  end

  def instruction_sequence
    ::Kernel.__tp_attr(:instruction_sequence)
  end

  private

  def __setup(flags, blk)
    @__events = flags
    @__proc = blk
    @__thread = nil
    @__targeted = false
    self
  end

  def __disable
    @__thread = nil
    @__targeted = false
    ::Kernel.__tp_disable(self)
  end
end
