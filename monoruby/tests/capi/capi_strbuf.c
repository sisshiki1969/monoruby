/* RSTRING_PTR's terminator and the bytes past the length (#3201), and
 * rb_str_locktmp (#3203). */
#include <ruby.h>

static VALUE
s_set_len(VALUE self, VALUE str, VALUE len)
{
    rb_str_set_len(str, NUM2LONG(len));
    return str;
}

static VALUE
s_resize(VALUE self, VALUE str, VALUE len)
{
    return rb_str_resize(str, NUM2LONG(len));
}

static VALUE
s_cat(VALUE self, VALUE str)
{
    return rb_str_cat(str, "x", 1);
}

static VALUE
s_modify(VALUE self, VALUE str)
{
    rb_str_modify(str);
    return str;
}

static VALUE
s_expand(VALUE self, VALUE str, VALUE n)
{
    rb_str_modify_expand(str, NUM2LONG(n));
    return rb_str_capacity(str) >= (size_t)(RSTRING_LEN(str) + NUM2LONG(n)) ? Qtrue : Qfalse;
}

/* One byte at an offset, through an RSTRING_PTR of its own. */
static VALUE
s_write(VALUE self, VALUE str, VALUE off, VALUE byte)
{
    RSTRING_PTR(str)[NUM2LONG(off)] = (char)NUM2INT(byte);
    return str;
}

/* The bytes that follow the String's last one. */
static VALUE
s_after(VALUE self, VALUE str, VALUE n)
{
    return rb_str_new(RSTRING_PTR(str) + RSTRING_LEN(str), NUM2LONG(n));
}

static VALUE
s_capacity(VALUE self, VALUE str)
{
    return SIZET2NUM(rb_str_capacity(str));
}

static VALUE
s_buf_new(VALUE self, VALUE capa, VALUE bytes)
{
    VALUE s = rb_str_buf_new(NUM2LONG(capa));
    memcpy(RSTRING_PTR(s), StringValuePtr(bytes), RSTRING_LEN(bytes));
    long before = RSTRING_LEN(s);
    int same = memcmp(RSTRING_PTR(s), RSTRING_PTR(bytes), RSTRING_LEN(bytes)) == 0;
    rb_str_set_len(s, RSTRING_LEN(bytes));
    return rb_ary_new_from_args(3, s, LONG2NUM(before), same ? Qtrue : Qfalse);
}

static VALUE
s_lock(VALUE self, VALUE str)
{
    return rb_str_locktmp(str);
}

static VALUE
s_unlock(VALUE self, VALUE str)
{
    return rb_str_unlocktmp(str);
}

void
Init_capi_strbuf(void)
{
    VALUE m = rb_define_module("CapiStrbuf");
    rb_define_singleton_method(m, "set_len", s_set_len, 2);
    rb_define_singleton_method(m, "resize", s_resize, 2);
    rb_define_singleton_method(m, "cat", s_cat, 1);
    rb_define_singleton_method(m, "modify", s_modify, 1);
    rb_define_singleton_method(m, "expand", s_expand, 2);
    rb_define_singleton_method(m, "write", s_write, 3);
    rb_define_singleton_method(m, "after", s_after, 2);
    rb_define_singleton_method(m, "capacity", s_capacity, 1);
    rb_define_singleton_method(m, "buf_new", s_buf_new, 2);
    rb_define_singleton_method(m, "lock", s_lock, 1);
    rb_define_singleton_method(m, "unlock", s_unlock, 1);
}
