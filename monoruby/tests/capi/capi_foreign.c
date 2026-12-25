/*
 * C functions of an extension that are called through a pointer, not by a
 * Ruby call of this extension: by a method of another one
 * (capi_foreign_caller.c) or by Fiddle. Built against CRuby and against
 * monoruby's C API layer, whose per-extension frame such a function lacks
 * (#3086, #3088, #3097).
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

/* An exception that leaves the function: raised by C code, or by the Ruby
 * callable below an rb_ensure. */
static int
raise_it(int i)
{
    rb_raise(rb_eArgError, "raised in C: %d", i);
    return 0;
}

static VALUE
ensured(VALUE i)
{
    rb_funcall(target, rb_intern("ensured"), 1, i);
    return Qnil;
}

static int
ensure(int i)
{
    return NUM2INT(rb_ensure(call_value, INT2NUM(i), ensured, INT2NUM(i)));
}

/* Of the method that made the call, not of one of this extension's. */
static int
block(int i)
{
    return rb_block_given_p() ? NUM2INT(rb_yield(INT2NUM(i))) : -1;
}

/* A method of this extension under which Ruby code runs. */
static VALUE
outer(VALUE self)
{
    return rb_yield(Qnil);
}

/* And one that calls through a pointer itself. */
static VALUE
call_at(VALUE self, VALUE address, VALUE i)
{
    int (*f)(int) = (int (*)(int))(uintptr_t)NUM2ULL(address);
    return INT2NUM(f(NUM2INT(i)));
}

static VALUE
set_target(VALUE self, VALUE callable)
{
    return target = callable;
}

static VALUE
address(VALUE self, VALUE name)
{
    static const struct {
        const char *name;
        void *func;
    } funcs[] = {
        { "call", (void *)call },
        { "keep", (void *)keep },
        { "rescue", (void *)rescue },
        { "raise_it", (void *)raise_it },
        { "ensure", (void *)ensure },
        { "block", (void *)block },
    };
    for (size_t i = 0; i < sizeof funcs / sizeof funcs[0]; i++) {
        if (SYM2ID(name) == rb_intern(funcs[i].name))
            return ULL2NUM((unsigned long long)(uintptr_t)funcs[i].func);
    }
    rb_raise(rb_eKeyError, "no such function");
}

void
Init_capi_foreign(void)
{
    VALUE mod = rb_define_module("CapiForeign");
    rb_gc_register_address(&target);
    rb_define_singleton_method(mod, "target=", set_target, 1);
    rb_define_singleton_method(mod, "address", address, 1);
    rb_define_singleton_method(mod, "outer", outer, 0);
    rb_define_singleton_method(mod, "call_at", call_at, 2);
}
