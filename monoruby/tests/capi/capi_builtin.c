/*
 * C API functions that CRuby implements without a method call:
 * rb_ary_clear does not call `Array#clear`, so a monkey patch of the
 * method, a subclass's override or a prepended module does not reach
 * it. capi_builtin.rb calls each one before and after patching the
 * methods of the same names and prints both; tests/capi.rs compares the
 * output with CRuby's. A few functions that do call a method in CRuby
 * too (rb_obj_as_string, rb_equal, rb_inspect) are there as controls.
 */
#include <ruby.h>
#include <ruby/encoding.h>
#include <ruby/re.h>

static VALUE
b_ary(VALUE self, VALUE a)
{
    VALUE r = rb_ary_new();
    rb_ary_push(r, rb_ary_join(rb_ary_new_from_args(2, rb_str_new_cstr("x"), rb_str_new_cstr("y")),
                               rb_str_new_cstr("-")));
    rb_ary_push(r, rb_ary_includes(a, INT2FIX(2)));
    rb_ary_push(r, rb_ary_subseq(a, 1, 2));
    rb_ary_push(r, rb_ary_plus(a, rb_ary_new_from_args(1, INT2FIX(9))));
    rb_ary_push(r, rb_ary_sort(rb_ary_dup(a)));
    VALUE d = rb_ary_dup(a);
    rb_ary_push(r, rb_obj_class(d));
    rb_ary_push(r, rb_ary_pop(d));
    rb_ary_push(r, rb_ary_shift(d));
    rb_ary_unshift(d, INT2FIX(0));
    rb_ary_concat(d, rb_ary_new_from_args(1, INT2FIX(7)));
    rb_ary_push(r, rb_ary_delete(d, INT2FIX(0)));
    rb_ary_push(r, rb_ary_reverse(d));
    rb_ary_clear(d);
    rb_ary_push(r, d);
    return r;
}

static VALUE
b_hash(VALUE self, VALUE h)
{
    VALUE r = rb_ary_new();
    rb_ary_push(r, rb_hash_aref(h, ID2SYM(rb_intern("a"))));
    VALUE d = rb_hash_dup(h);
    rb_ary_push(r, rb_hash_delete(d, ID2SYM(rb_intern("a"))));
    rb_ary_push(r, rb_hash_size(d));
    rb_hash_clear(d);
    rb_ary_push(r, d);
    return r;
}

static VALUE
b_str(VALUE self, VALUE s)
{
    VALUE r = rb_ary_new();
    VALUE d = rb_str_dup(s);
    rb_str_concat(d, rb_str_new_cstr("!"));
    rb_ary_push(r, d);
    rb_ary_push(r, rb_str_plus(s, rb_str_new_cstr("?")));
    rb_ary_push(r, rb_str_length(s));
    rb_ary_push(r, rb_str_substr(s, 1, 2));
    rb_ary_push(r, rb_str_times(s, INT2FIX(2)));
    rb_ary_push(r, rb_str_intern(s));
    rb_ary_push(r, rb_str_split(s, "b"));
    rb_ary_push(r, INT2FIX(rb_str_cmp(s, rb_str_new_cstr("abd"))));
    return r;
}

static VALUE
b_obj(VALUE self, VALUE klass, VALUE obj)
{
    VALUE r = rb_ary_new();
    rb_ary_push(r, rb_mod_name(klass));
    rb_ary_push(r, rb_class_superclass(klass));
    rb_ary_push(r, rb_const_get(klass, rb_intern("K")));
    rb_ary_push(r, rb_obj_class(rb_obj_dup(obj)));
    rb_ary_push(r, rb_ivar_defined(obj, rb_intern("@x")));
    rb_ary_push(r, rb_obj_instance_variables(obj));
    VALUE f = rb_obj_freeze(rb_obj_dup(obj));
    rb_ary_push(r, rb_obj_frozen_p(f));
    return r;
}

static VALUE
b_num(VALUE self, VALUE big, VALUE str)
{
    VALUE r = rb_ary_new();
    rb_ary_push(r, rb_big2str(big, 16));
    rb_ary_push(r, rb_Integer(str));
    rb_ary_push(r, rb_str_to_inum(str, 10, 0));
    rb_ary_push(r, rb_big_plus(big, INT2FIX(1)));
    return r;
}

static VALUE
b_misc(VALUE self, VALUE range, VALUE proc, VALUE st)
{
    VALUE r = rb_ary_new();
    VALUE b, e;
    int excl;
    rb_range_values(range, &b, &e, &excl);
    rb_ary_push(r, rb_ary_new_from_args(3, b, e, excl ? Qtrue : Qfalse));
    rb_ary_push(r, rb_proc_call(proc, rb_ary_new_from_args(1, INT2FIX(5))));
    rb_ary_push(r, rb_struct_aref(st, INT2FIX(0)));
    rb_ary_push(r, rb_struct_size(st));
    rb_ary_push(r, rb_funcall(rb_time_new(1700000000, 0), rb_intern("to_i"), 0));
    return r;
}

static VALUE
b_struct_size(VALUE self, VALUE st)
{
    return rb_struct_size(st);
}

/* The functions with an entry of their own in the ABI. */
static VALUE
b_nth(VALUE self, VALUE md, VALUE n)
{
    return rb_reg_nth_match(NUM2INT(n), md);
}

static VALUE
b_inum(VALUE self, VALUE str, VALUE base, VALUE badcheck)
{
    return rb_str_to_inum(str, NUM2INT(base), RTEST(badcheck));
}

static VALUE
b_hdel(VALUE self, VALUE h, VALUE k)
{
    return rb_hash_delete(h, k);
}

static VALUE
b_alloc(VALUE self, VALUE klass)
{
    return rb_obj_class(rb_obj_alloc(klass));
}

static VALUE
b_time(VALUE self, VALUE sec, VALUE sub, VALUE nano)
{
    VALUE t = RTEST(nano) ? rb_time_nano_new(NUM2LONG(sec), NUM2LONG(sub))
                          : rb_time_new(NUM2LONG(sec), NUM2LONG(sub));
    return rb_ary_new_from_args(3, rb_funcall(t, rb_intern("to_i"), 0),
                                rb_funcall(t, rb_intern("nsec"), 0),
                                rb_funcall(t, rb_intern("utc?"), 0));
}

static VALUE
b_enc(VALUE self, VALUE str)
{
    rb_encoding *e = rb_to_encoding(rb_obj_encoding(str));
    return rb_ary_new_from_args(3, rb_enc_from_encoding(e), rb_enc_from_encoding(rb_default_external_encoding()),
                                rb_enc_from_encoding(rb_to_encoding(rb_str_new_cstr("Shift_JIS"))));
}

/* Controls: CRuby calls the method in these. */
static VALUE
b_dynamic(VALUE self, VALUE obj)
{
    return rb_ary_new_from_args(3, rb_obj_as_string(obj), rb_equal(obj, obj), rb_inspect(obj));
}

void
Init_capi_builtin(void)
{
    VALUE m = rb_define_module("CapiBuiltin");
    rb_define_singleton_method(m, "ary", b_ary, 1);
    rb_define_singleton_method(m, "hash", b_hash, 1);
    rb_define_singleton_method(m, "str", b_str, 1);
    rb_define_singleton_method(m, "obj", b_obj, 2);
    rb_define_singleton_method(m, "num", b_num, 2);
    rb_define_singleton_method(m, "misc", b_misc, 3);
    rb_define_singleton_method(m, "dynamic", b_dynamic, 1);
    rb_define_singleton_method(m, "struct_size", b_struct_size, 1);
    rb_define_singleton_method(m, "nth", b_nth, 2);
    rb_define_singleton_method(m, "inum", b_inum, 3);
    rb_define_singleton_method(m, "hdel", b_hdel, 2);
    rb_define_singleton_method(m, "alloc", b_alloc, 1);
    rb_define_singleton_method(m, "time", b_time, 3);
    rb_define_singleton_method(m, "enc", b_enc, 1);
}
