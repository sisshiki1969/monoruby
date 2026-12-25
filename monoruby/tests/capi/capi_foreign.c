/*
 * C functions of an extension that are called through a pointer, not by a
 * Ruby call of this extension: by a method of another one
 * (capi_foreign_caller.c) or by Fiddle. Built against CRuby and against
 * monoruby's C API layer, whose per-extension frame such a function lacks
 * (#3086).
 */
#include <ruby.h>
#include <stdint.h>

static VALUE target;

/* What the Ruby callable answers. */
static int
call(int i)
{
    return NUM2INT(rb_funcall(target, rb_intern("call"), 1, INT2NUM(i)));
}

/* The converted copies behind RARRAY_CONST_PTR are the call's own: one
 * made before a nested call of this function is still there after it. */
static int
keep(int i)
{
    VALUE ary = rb_ary_new_from_args(3, INT2NUM(i), Qtrue, Qfalse);
    const VALUE *p = RARRAY_CONST_PTR(ary);
    int inner = call(i);
    int ok = p[0] == INT2NUM(i) && p[1] == Qtrue && p[2] == Qfalse;
    RB_GC_GUARD(ary);
    return ok ? inner + 1 : -1000;
}

static VALUE
call_value(VALUE i)
{
    return rb_funcall(target, rb_intern("call"), 1, i);
}

static VALUE
rescued(VALUE arg, VALUE exc)
{
    VALUE msg = rb_funcall(exc, rb_intern("message"), 0);
    return INT2NUM(-(int)RSTRING_LEN(msg));
}

/* An exception that stays inside. */
static int
rescue(int i)
{
    int state = 0;
    rb_protect(call_value, INT2NUM(i), &state);
    if (state)
        rb_set_errinfo(Qnil);
    return NUM2INT(rb_rescue(call_value, INT2NUM(i), rescued, Qnil)) * 10 + (state != 0);
}

static VALUE
set_target(VALUE self, VALUE callable)
{
    return target = callable;
}

static VALUE
address(VALUE self, VALUE name)
{
    ID id = SYM2ID(name);
    int (*f)(int) = id == rb_intern("call") ? call : id == rb_intern("keep") ? keep : rescue;
    return ULL2NUM((unsigned long long)(uintptr_t)f);
}

void
Init_capi_foreign(void)
{
    VALUE mod = rb_define_module("CapiForeign");
    rb_gc_register_address(&target);
    rb_define_singleton_method(mod, "target=", set_target, 1);
    rb_define_singleton_method(mod, "address", address, 1);
}
