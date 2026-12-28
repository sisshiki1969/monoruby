/* rb_errinfo and $! across rb_rescue / rb_ensure / rb_protect (#3202). */
#include <ruby.h>

static VALUE log_;

static void
note(const char *label)
{
    rb_ary_push(log_, rb_ary_new_from_args(3, rb_str_new_cstr(label), rb_errinfo(), rb_gv_get("$!")));
}

static VALUE
yielder(VALUE a)
{
    return rb_yield(a);
}

static VALUE
rescue_note(VALUE a, VALUE e)
{
    note("rescue");
    return Qnil;
}

static VALUE
rescue_nested(VALUE a, VALUE e)
{
    note("outer rescue, before");
    rb_rescue(yielder, Qnil, rescue_note, Qnil);
    note("outer rescue, after");
    return Qnil;
}

static VALUE
rescue_raise(VALUE a, VALUE e)
{
    note("rescue");
    rb_raise(rb_eArgError, "second");
}

static VALUE
ensure_note(VALUE a)
{
    note("ensure");
    return Qnil;
}

static VALUE
ensure_raise(VALUE a)
{
    note("ensure");
    rb_raise(rb_eArgError, "from ensure");
}

static VALUE
rescue_raising(VALUE a)
{
    return rb_rescue(yielder, Qnil, rescue_raise, Qnil);
}

static VALUE
ei_log(VALUE self)
{
    VALUE l = rb_ary_dup(log_);
    rb_ary_clear(log_);
    return l;
}

static VALUE
ei_rescue(VALUE self)
{
    note("before");
    rb_rescue(yielder, Qnil, rescue_note, Qnil);
    note("after");
    return Qnil;
}

static VALUE
ei_nested(VALUE self)
{
    rb_rescue(yielder, Qnil, rescue_nested, Qnil);
    note("after");
    return Qnil;
}

static VALUE
ei_ensure(VALUE self)
{
    note("before");
    rb_ensure(yielder, Qnil, ensure_note, Qnil);
    note("after");
    return Qnil;
}

static VALUE
ei_ensure_raise(VALUE self)
{
    return rb_ensure(yielder, Qnil, ensure_raise, Qnil);
}

static VALUE
ei_protect(VALUE self)
{
    int state;
    rb_protect(yielder, Qnil, &state);
    note("after");
    return INT2FIX(state);
}

static VALUE
ei_protect_clear(VALUE self)
{
    int state;
    rb_protect(yielder, Qnil, &state);
    rb_set_errinfo(Qnil);
    note("cleared");
    return INT2FIX(state);
}

static VALUE
ei_protect_rescue(VALUE self)
{
    int state;
    rb_protect(rescue_raising, Qnil, &state);
    note("after");
    VALUE e = rb_errinfo();
    rb_set_errinfo(Qnil);
    note("cleared");
    return e;
}

static VALUE
ei_protect_jump(VALUE self)
{
    int state;
    rb_protect(yielder, Qnil, &state);
    note("after");
    if (state)
        rb_jump_tag(state);
    return Qnil;
}

static VALUE
ei_note(VALUE self)
{
    note("note");
    return Qnil;
}

static VALUE
ei_yield(VALUE self)
{
    note("before");
    rb_yield(Qnil);
    note("after");
    return Qnil;
}

static VALUE
ei_set(VALUE self, VALUE e)
{
    rb_set_errinfo(e);
    note("set");
    return Qnil;
}

static VALUE
ei_raise(VALUE self)
{
    rb_raise(rb_eArgError, "c raise");
}

static VALUE
ei_exc_raise(VALUE self, VALUE e)
{
    rb_exc_raise(e);
}

void
Init_capi_errinfo(void)
{
    VALUE m = rb_define_module("CapiErrinfo");
    log_ = rb_ary_new();
    rb_gc_register_address(&log_);
    rb_define_singleton_method(m, "log", ei_log, 0);
    rb_define_singleton_method(m, "rescue_", ei_rescue, 0);
    rb_define_singleton_method(m, "nested", ei_nested, 0);
    rb_define_singleton_method(m, "ensure_", ei_ensure, 0);
    rb_define_singleton_method(m, "ensure_raise", ei_ensure_raise, 0);
    rb_define_singleton_method(m, "protect", ei_protect, 0);
    rb_define_singleton_method(m, "protect_clear", ei_protect_clear, 0);
    rb_define_singleton_method(m, "protect_rescue", ei_protect_rescue, 0);
    rb_define_singleton_method(m, "protect_jump", ei_protect_jump, 0);
    rb_define_singleton_method(m, "note", ei_note, 0);
    rb_define_singleton_method(m, "yield_", ei_yield, 0);
    rb_define_singleton_method(m, "set", ei_set, 1);
    rb_define_singleton_method(m, "raise_", ei_raise, 0);
    rb_define_singleton_method(m, "exc_raise", ei_exc_raise, 1);
}
