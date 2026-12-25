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

void
Init_capi_foreign_caller(void)
{
    rb_define_singleton_method(rb_define_module("CapiForeignCaller"), "call_at", call_at, 2);
}
