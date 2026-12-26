/* ruby/atomic.h: its operations on a rb_atomic_t, a size_t, a pointer and
 * a VALUE, and what they answer. Then CRuby 4.1's rb_len_t, which the layer
 * already has: on a CRuby without it, `long` as CRuby 4.1 defines it. */
#include <ruby.h>
#include <ruby/atomic.h>
#include <limits.h>

#ifndef HAVE_RB_LEN_T
typedef long rb_len_t;
typedef unsigned long rb_ulen_t;
# define SIZEOF_RB_LEN_T SIZEOF_LONG
# define RB_LEN_MAX LONG_MAX
# define RB_LEN_MIN LONG_MIN
# define RB_ULEN_MAX ULONG_MAX
# define PRIdLEN "ld"
# define PRIuLEN "lu"
# define PRIxLEN "lx"
# define LEN2NUM LONG2NUM
# define NUM2LEN NUM2LONG
# define ULEN2NUM ULONG2NUM
# define NUM2ULEN NUM2ULONG
# define LEN2FIX LONG2FIX
# define FIX2LEN FIX2LONG
# define FIX2ULEN FIX2ULONG
# define rb_str_no_gvl_safe_acquire rb_str_new_frozen
# define rb_str_no_gvl_safe_release(orig, tmp) ((void)(orig), (void)(tmp))
#endif
#ifndef RUBY_TYPED_THREAD_SAFE_FREE
# define RUBY_TYPED_THREAD_SAFE_FREE 0
#endif

static VALUE
atomics(VALUE self)
{
    VALUE ary = rb_ary_new();
    rb_atomic_t a = 5;
#define PUSH(x) rb_ary_push(ary, UINT2NUM(x))
    PUSH(RUBY_ATOMIC_LOAD(a));
    RUBY_ATOMIC_SET(a, 7);
    PUSH(a);
    PUSH(RUBY_ATOMIC_FETCH_ADD(a, 3));
    PUSH(RUBY_ATOMIC_FETCH_SUB(a, 2));
    PUSH(a);
    RUBY_ATOMIC_OR(a, 0x10);
    PUSH(a);
    PUSH(RUBY_ATOMIC_EXCHANGE(a, 1));
    /* The value before, replaced or not. */
    PUSH(RUBY_ATOMIC_CAS(a, 2, 9));
    PUSH(a);
    PUSH(RUBY_ATOMIC_CAS(a, 1, 9));
    PUSH(a);
    RUBY_ATOMIC_ADD(a, 10);
    RUBY_ATOMIC_SUB(a, 4);
    RUBY_ATOMIC_INC(a);
    PUSH(a);
    RUBY_ATOMIC_DEC(a);
    PUSH(a);
    /* Operands are evaluated once, and it wraps as an unsigned int. */
    rb_atomic_t n = 0;
    RUBY_ATOMIC_SET(a, 0);
    PUSH(RUBY_ATOMIC_CAS(a, n++, 1));
    PUSH(n);
    RUBY_ATOMIC_SET(a, 0);
    RUBY_ATOMIC_DEC(a);
    rb_ary_push(ary, a == UINT_MAX ? Qtrue : Qfalse);
#undef PUSH
    return ary;
}

static VALUE
sizes(VALUE self)
{
    VALUE ary = rb_ary_new();
    size_t s = (size_t)1 << 40;
#define PUSH(x) rb_ary_push(ary, SIZET2NUM(x))
    PUSH(RUBY_ATOMIC_SIZE_FETCH_ADD(s, 5));
    RUBY_ATOMIC_SIZE_ADD(s, 10);
    RUBY_ATOMIC_SIZE_SUB(s, 1);
    RUBY_ATOMIC_SIZE_INC(s);
    RUBY_ATOMIC_SIZE_INC(s);
    RUBY_ATOMIC_SIZE_DEC(s);
    PUSH(s);
    PUSH(RUBY_ATOMIC_SIZE_CAS(s, 1, 2));
    PUSH(RUBY_ATOMIC_SIZE_CAS(s, s, (size_t)1 << 41));
    PUSH(RUBY_ATOMIC_SIZE_EXCHANGE(s, 3));
#ifdef RUBY_ATOMIC_SIZE_LOAD
    PUSH(RUBY_ATOMIC_SIZE_LOAD(s));
#else
    PUSH(s);
#endif
#undef PUSH
    return ary;
}

static VALUE
pointers(VALUE self)
{
    VALUE ary = rb_ary_new();
    char buf[4];
    char *p = buf, *q;
#define PUSH(x) rb_ary_push(ary, (x) ? Qtrue : Qfalse)
    q = RUBY_ATOMIC_PTR_LOAD(p);
    PUSH(q == buf);
    q = RUBY_ATOMIC_PTR_EXCHANGE(p, buf + 1);
    PUSH(q == buf && p == buf + 1);
    q = RUBY_ATOMIC_PTR_CAS(p, buf, buf + 2);
    PUSH(q == buf + 1 && p == buf + 1);
    q = RUBY_ATOMIC_PTR_CAS(p, buf + 1, buf + 2);
    PUSH(q == buf + 1 && p == buf + 2);
#undef PUSH
    return ary;
}

static VALUE slot = Qnil;

static VALUE
values(VALUE self, VALUE a, VALUE b)
{
    VALUE ary = rb_ary_new();
    RUBY_ATOMIC_VALUE_SET(slot, a);
    rb_ary_push(ary, slot);
    rb_ary_push(ary, RUBY_ATOMIC_VALUE_EXCHANGE(slot, b));
    rb_ary_push(ary, RUBY_ATOMIC_VALUE_CAS(slot, a, Qnil));
    rb_ary_push(ary, slot);
    rb_ary_push(ary, RUBY_ATOMIC_VALUE_CAS(slot, b, Qnil));
    rb_ary_push(ary, slot);
    return ary;
}

static VALUE
lengths(VALUE self, VALUE str)
{
    rb_len_t len = RSTRING_LEN(str);
    rb_ulen_t ulen = (rb_ulen_t)len;
    VALUE ary = rb_ary_new();
    rb_ary_push(ary, LEN2NUM(len));
    rb_ary_push(ary, ULEN2NUM(ulen));
    rb_ary_push(ary, LEN2NUM(RB_LEN_MAX));
    rb_ary_push(ary, LEN2NUM(RB_LEN_MIN));
    rb_ary_push(ary, ULEN2NUM(RB_ULEN_MAX));
    rb_ary_push(ary, LEN2NUM(FIX2LEN(LEN2FIX(-3))));
    rb_ary_push(ary, ULEN2NUM(FIX2ULEN(INT2FIX(3))));
    rb_ary_push(ary, INT2NUM(SIZEOF_RB_LEN_T == sizeof(rb_len_t)));
    rb_ary_push(ary, rb_sprintf("%" PRIdLEN " %" PRIuLEN " %" PRIxLEN, -len, ulen, ulen + 250));
    return ary;
}

static VALUE
num2len(VALUE self, VALUE num)
{
    return LEN2NUM(NUM2LEN(num));
}

static VALUE
num2ulen(VALUE self, VALUE num)
{
    return ULEN2NUM(NUM2ULEN(num));
}

/* The bytes of `str` as they were, although it is changed meanwhile. */
static VALUE
no_gvl_safe(VALUE self, VALUE str)
{
    VALUE tmp = rb_str_no_gvl_safe_acquire(str);
    const char *ptr = RSTRING_PTR(tmp);
    rb_len_t len = RSTRING_LEN(tmp);
    if (!OBJ_FROZEN(str))
        rb_str_cat_cstr(str, " and more, enough to need another buffer");
    VALUE ary = rb_ary_new_from_args(3, rb_str_new(ptr, len), OBJ_FROZEN(tmp) ? Qtrue : Qfalse,
                                     ptr[len] == 0 ? Qtrue : Qfalse);
    rb_str_no_gvl_safe_release(str, tmp);
    return ary;
}

static const rb_data_type_t cell_type = {
    "cell", { 0, RUBY_TYPED_DEFAULT_FREE, 0 }, 0, 0, RUBY_TYPED_THREAD_SAFE_FREE
};

static VALUE
cell(VALUE self, VALUE num)
{
    int *p, *q;
    VALUE obj = TypedData_Make_Struct(rb_cObject, int, &cell_type, p);
    *p = NUM2INT(num);
    TypedData_Get_Struct(obj, int, &cell_type, q);
    return INT2NUM(*q);
}

void
Init_capi_atomic(void)
{
    VALUE m = rb_define_module("CapiAtomic");
    rb_gc_register_address(&slot);
    rb_define_module_function(m, "atomics", atomics, 0);
    rb_define_module_function(m, "sizes", sizes, 0);
    rb_define_module_function(m, "pointers", pointers, 0);
    rb_define_module_function(m, "values", values, 2);
    rb_define_module_function(m, "lengths", lengths, 1);
    rb_define_module_function(m, "num2len", num2len, 1);
    rb_define_module_function(m, "num2ulen", num2ulen, 1);
    rb_define_module_function(m, "no_gvl_safe", no_gvl_safe, 1);
    rb_define_module_function(m, "cell", cell, 1);
}
