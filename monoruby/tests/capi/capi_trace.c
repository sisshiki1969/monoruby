/*
 * ruby/debug.h (doc/c_api.md §3.30, doc/tracepoint.md): a TracePoint
 * whose hook is a C function, the trace argument of a running hook, and
 * the debug inspector, alone and from inside a `:raise` hook, which is
 * how the bindex gem attaches the bindings of the stack to an exception.
 * Built against CRuby and monoruby by tests/capi.rs; the output must be
 * identical.
 */
#include <ruby.h>
#include <ruby/debug.h>

static VALUE trace_log;
static ID id_bindings;

static VALUE inspect_frames(const rb_debug_inspector_t *dc, void *data);

/* What a hook can read of its event, as one Array on the log. */
static void
record(VALUE tpval, void *data)
{
    rb_trace_arg_t *arg = rb_tracearg_from_tracepoint(tpval);
    rb_event_flag_t flag = rb_tracearg_event_flag(arg);
    VALUE entry = rb_ary_new();
    rb_ary_push(entry, rb_str_new_cstr((const char *)data));
    rb_ary_push(entry, rb_tracearg_event(arg));
    rb_ary_push(entry, UINT2NUM(flag));
    rb_ary_push(entry, rb_tracearg_lineno(arg));
    VALUE path = rb_tracearg_path(arg);
    rb_ary_push(entry, NIL_P(path) ? Qnil : rb_funcall(rb_cFile, rb_intern("basename"), 1, path));
    rb_ary_push(entry, rb_tracearg_method_id(arg));
    rb_ary_push(entry, rb_tracearg_callee_id(arg));
    rb_ary_push(entry, rb_tracearg_defined_class(arg));
    rb_ary_push(entry, rb_tracearg_self(arg));
    if (flag == RUBY_EVENT_RAISE) {
        rb_ary_push(entry, rb_tracearg_raised_exception(arg));
        rb_ary_push(entry, rb_obj_class(rb_tracearg_binding(arg)));
    }
    if (flag & (RUBY_EVENT_RETURN | RUBY_EVENT_B_RETURN)) {
        rb_ary_push(entry, rb_tracearg_return_value(arg));
    }
    rb_ary_push(trace_log, entry);
}

static VALUE
t_tracer(VALUE self, VALUE events)
{
    (void)self;
    return rb_tracepoint_new(Qnil, NUM2UINT(events), record, (void *)"hook");
}

static VALUE
t_enable(VALUE self, VALUE tp)
{
    (void)self;
    rb_tracepoint_enable(tp);
    return rb_tracepoint_enabled_p(tp);
}

static VALUE
t_disable(VALUE self, VALUE tp)
{
    (void)self;
    rb_tracepoint_disable(tp);
    return rb_tracepoint_enabled_p(tp);
}

static VALUE
t_log(VALUE self)
{
    (void)self;
    VALUE log = trace_log;
    trace_log = rb_ary_new();
    return log;
}

/* The trace argument outside a hook: a RuntimeError. */
static VALUE
t_outside(VALUE self, VALUE tp)
{
    (void)self;
    return rb_tracearg_event(rb_tracearg_from_tracepoint(tp));
}

/* An attribute the event does not have: a RuntimeError too. */
static void
ask_return_value(VALUE tpval, void *data)
{
    (void)data;
    rb_tracearg_return_value(rb_tracearg_from_tracepoint(tpval));
}

static VALUE
t_bad_attr_tracer(VALUE self)
{
    (void)self;
    return rb_tracepoint_new(Qnil, RUBY_EVENT_RAISE, ask_return_value, NULL);
}

/* The bindings of the Ruby frames of the stack, innermost first. */
static VALUE
collect_bindings(const rb_debug_inspector_t *dc, void *data)
{
    (void)data;
    VALUE locations = rb_debug_inspector_backtrace_locations(dc);
    VALUE bindings = rb_ary_new();
    long len = RARRAY_LEN(locations);
    for (long i = 0; i < len; i++) {
        VALUE binding = rb_debug_inspector_frame_binding_get(dc, i);
        if (!NIL_P(binding))
            rb_ary_push(bindings, binding);
    }
    return bindings;
}

/* bindex's hook: the bindings of the stack on the exception, once. */
static void
attach_bindings(VALUE tpval, void *data)
{
    (void)data;
    VALUE exc = rb_tracearg_raised_exception(rb_tracearg_from_tracepoint(tpval));
    if (NIL_P(rb_attr_get(exc, id_bindings)))
        rb_ivar_set(exc, id_bindings, rb_debug_inspector_open(collect_bindings, NULL));
}

static VALUE
t_binding_tracer(VALUE self)
{
    (void)self;
    return rb_tracepoint_new(Qnil, RUBY_EVENT_RAISE, attach_bindings, NULL);
}

static VALUE
t_bindings(VALUE self)
{
    (void)self;
    return rb_debug_inspector_open(collect_bindings, NULL);
}

/* Not in a public header: debug.gem declares them itself, to turn a
 * frame's instruction sequence into its file. */
typedef struct rb_iseq_struct rb_iseq_t;
const rb_iseq_t *rb_iseqw_to_iseq(VALUE iseqw);
VALUE rb_iseq_realpath(const rb_iseq_t *iseq);

/* What a frame's instruction sequence says: nil for a C frame, else
 * `[label, first_lineno, file name]`, the file name through
 * `rb_iseq_realpath` as debug.gem reads it. */
static VALUE
iseq_summary(VALUE iseq)
{
    if (NIL_P(iseq)) return Qnil;
    VALUE realpath = rb_iseq_realpath(rb_iseqw_to_iseq(iseq));
    return rb_ary_new_from_args(3, rb_funcall(iseq, rb_intern("label"), 0),
                                rb_funcall(iseq, rb_intern("first_lineno"), 0),
                                rb_funcall(rb_cFile, rb_intern("basename"), 1, realpath));
}

/* `[label, self, class, has a binding, instruction sequence]` of every
 * frame, and first the instruction sequence of the innermost one, a C
 * frame: nil. */
static VALUE
inspect_frames(const rb_debug_inspector_t *dc, void *data)
{
    (void)data;
    VALUE locations = rb_debug_inspector_backtrace_locations(dc);
    VALUE frames = rb_ary_new();
    long len = RARRAY_LEN(locations);
    rb_ary_push(frames, rb_debug_inspector_frame_iseq_get(dc, 0));
    for (long i = 0; i < len; i++) {
        VALUE entry = rb_ary_new();
        rb_ary_push(entry, rb_funcall(rb_ary_entry(locations, i), rb_intern("label"), 0));
        rb_ary_push(entry, rb_debug_inspector_frame_self_get(dc, i));
        rb_ary_push(entry, rb_debug_inspector_frame_class_get(dc, i));
        rb_ary_push(entry, NIL_P(rb_debug_inspector_frame_binding_get(dc, i)) ? Qfalse : Qtrue);
        rb_ary_push(entry, iseq_summary(rb_debug_inspector_frame_iseq_get(dc, i)));
        rb_ary_push(frames, entry);
    }
    return frames;
}

static VALUE
t_frames(VALUE self)
{
    (void)self;
    return rb_debug_inspector_open(inspect_frames, NULL);
}

/* The depths of the frames relative to the current one. */
static VALUE
inspect_depths(const rb_debug_inspector_t *dc, void *data)
{
    long current = NUM2LONG(*(VALUE *)data);
    VALUE depths = rb_ary_new();
    for (long i = 0; i < 3; i++)
        rb_ary_push(depths, LONG2NUM(NUM2LONG(rb_debug_inspector_frame_depth(dc, i)) - current));
    return depths;
}

static VALUE
t_depths(VALUE self)
{
    (void)self;
    VALUE current = rb_debug_inspector_current_depth();
    return rb_debug_inspector_open(inspect_depths, &current);
}

void
Init_capi_trace(void)
{
    VALUE m = rb_define_module("CapiTrace");
    id_bindings = rb_intern("@bindings");
    trace_log = rb_ary_new();
    rb_gc_register_address(&trace_log);
    rb_define_const(m, "RAISE", UINT2NUM(RUBY_EVENT_RAISE));
    rb_define_const(m, "CLASS", UINT2NUM(RUBY_EVENT_CLASS | RUBY_EVENT_END));
    rb_define_const(m, "THREAD", UINT2NUM(RUBY_EVENT_THREAD_BEGIN | RUBY_EVENT_THREAD_END));
    rb_define_const(m, "FRAME", UINT2NUM(RUBY_EVENT_CALL | RUBY_EVENT_RETURN | RUBY_EVENT_B_CALL |
                                         RUBY_EVENT_B_RETURN | RUBY_EVENT_LINE));
    rb_define_singleton_method(m, "tracer", t_tracer, 1);
    rb_define_singleton_method(m, "enable", t_enable, 1);
    rb_define_singleton_method(m, "disable", t_disable, 1);
    rb_define_singleton_method(m, "log", t_log, 0);
    rb_define_singleton_method(m, "outside", t_outside, 1);
    rb_define_singleton_method(m, "bad_attr_tracer", t_bad_attr_tracer, 0);
    rb_define_singleton_method(m, "binding_tracer", t_binding_tracer, 0);
    rb_define_singleton_method(m, "bindings", t_bindings, 0);
    rb_define_singleton_method(m, "frames", t_frames, 0);
    rb_define_singleton_method(m, "depths", t_depths, 0);
}
