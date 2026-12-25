/* The other extension of capi_foreign.c: calls an `int (*)(int)` whose
 * address it is given. */
#include <ruby.h>
#include <stdint.h>

static VALUE
call_at(VALUE self, VALUE address, VALUE i)
{
    int (*f)(int) = (int (*)(int))(uintptr_t)NUM2ULL(address);
    return INT2NUM(f(NUM2INT(i)));
}

struct at {
    int (*f)(int);
    int i;
};

static VALUE
call_it(VALUE p)
{
    const struct at *at = (const struct at *)p;
    return INT2NUM(at->f(at->i));
}

/* The same under an rb_protect of this extension: the exception. */
static VALUE
protect_at(VALUE self, VALUE address, VALUE i)
{
    struct at at = { (int (*)(int))(uintptr_t)NUM2ULL(address), NUM2INT(i) };
    int state = 0;
    VALUE res = rb_protect(call_it, (VALUE)&at, &state);
    if (state) {
        res = rb_errinfo();
        rb_set_errinfo(Qnil);
    }
    return res;
}

/* A function to be called through a pointer itself: `inner` under an
 * rb_protect, after which it raises again when `i` is negative. */
static int (*inner)(int);

static int
reraise(int i)
{
    struct at at = { inner, i };
    int state = 0;
    VALUE res = rb_protect(call_it, (VALUE)&at, &state);
    if (state && i < 0)
        rb_jump_tag(state);
    if (state)
        rb_set_errinfo(Qnil);
    return state ? 1000 + i : NUM2INT(res);
}

static VALUE
reraise_address(VALUE self, VALUE address)
{
    inner = (int (*)(int))(uintptr_t)NUM2ULL(address);
    return ULL2NUM((unsigned long long)(uintptr_t)reraise);
}

void
Init_capi_foreign_caller(void)
{
    VALUE mod = rb_define_module("CapiForeignCaller");
    rb_define_singleton_method(mod, "call_at", call_at, 2);
    rb_define_singleton_method(mod, "protect_at", protect_at, 2);
    rb_define_singleton_method(mod, "reraise_address", reraise_address, 1);
}
