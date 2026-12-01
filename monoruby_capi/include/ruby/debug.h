/*
 * ruby/debug.h — TracePoint and the debug inspector from C.
 *
 * A TracePoint made here is the same object `TracePoint.new` makes, with
 * a C function for its block; the `rb_trace_arg_t` of a running hook is
 * what the TracePoint's own accessors answer from. The events monoruby
 * raises are listed in doc/tracepoint.md: a TracePoint that asks for any
 * other is refused by `rb_tracepoint_enable` (NotImplementedError), as
 * `TracePoint#enable` refuses it.
 *
 * The debug inspector hands out the frames of the calling thread as
 * `caller_locations(0)` lists them. A frame's binding is nil for a method
 * written in C or in Rust, and for a Ruby frame that cannot be captured
 * where it is stopped (doc/tracepoint.md). There are no instruction
 * sequence objects: `rb_debug_inspector_frame_iseq_get` is always nil.
 *
 * Not here yet: the `rb_profile_frames` family, `rb_add_event_hook` and
 * its relatives, and postponed jobs.
 */
#ifndef MONORUBY_CAPI_RUBY_DEBUG_H
#define MONORUBY_CAPI_RUBY_DEBUG_H 1

#include "ruby/ruby.h"

#ifdef __cplusplus
extern "C" {
#endif

/* --- the debug inspector --- */

typedef struct rb_debug_inspector_struct rb_debug_inspector_t;
typedef VALUE (*rb_debug_inspector_func_t)(const rb_debug_inspector_t *dc,
                                           void *data);

/* Calls `func(dc, data)` with the frames of the current thread; `dc` is
 * valid until it returns. */
VALUE rb_debug_inspector_open(rb_debug_inspector_func_t func, void *data);
/* An Array of Thread::Backtrace::Location, the caller of
 * rb_debug_inspector_open first. The indices below are into it. */
VALUE rb_debug_inspector_backtrace_locations(const rb_debug_inspector_t *dc);
VALUE rb_debug_inspector_frame_self_get(const rb_debug_inspector_t *dc,
                                        long index);
VALUE rb_debug_inspector_frame_class_get(const rb_debug_inspector_t *dc,
                                         long index);
VALUE rb_debug_inspector_frame_binding_get(const rb_debug_inspector_t *dc,
                                           long index);
VALUE rb_debug_inspector_frame_iseq_get(const rb_debug_inspector_t *dc,
                                        long index);
#define RB_DEBUG_INSPECTOR_FRAME_DEPTH(dc, index) \
    rb_debug_inspector_frame_depth(dc, index)
VALUE rb_debug_inspector_frame_depth(const rb_debug_inspector_t *dc,
                                     long index);
VALUE rb_debug_inspector_current_depth(void);

/* --- TracePoint --- */

typedef struct rb_trace_arg_struct rb_trace_arg_t;

/* `target_thread` must be nil (CRuby names the parameter
 * `target_thread_not_supported_yet`). */
VALUE rb_tracepoint_new(VALUE target_thread, rb_event_flag_t events,
                        void (*func)(VALUE, void *), void *data);
VALUE rb_tracepoint_enable(VALUE tpval);
VALUE rb_tracepoint_disable(VALUE tpval);
VALUE rb_tracepoint_enabled_p(VALUE tpval);

/* Only inside a hook, as the accessors of TracePoint are. */
rb_trace_arg_t *rb_tracearg_from_tracepoint(VALUE tpval);
rb_event_flag_t rb_tracearg_event_flag(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_event(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_lineno(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_path(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_parameters(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_method_id(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_callee_id(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_defined_class(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_binding(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_self(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_return_value(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_raised_exception(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_eval_script(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_instruction_sequence(rb_trace_arg_t *trace_arg);
VALUE rb_tracearg_object(rb_trace_arg_t *trace_arg);

#ifdef __cplusplus
}
#endif

#endif /* MONORUBY_CAPI_RUBY_DEBUG_H */
