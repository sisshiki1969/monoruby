/* ruby/ractor.h: Ractor-local storage and shareable objects. */
#include <ruby.h>
#include <ruby/ractor.h>

#ifndef HAVE_RB_EXT_RACTOR_SAFE
# error "HAVE_RB_EXT_RACTOR_SAFE is not defined"
#endif

static rb_ractor_local_key_t value_key, unset_key, ptr_key, plain_key;
static int freed;

struct holder {
    VALUE obj;
};

static void
holder_mark(void *p)
{
    rb_gc_mark(((struct holder *)p)->obj);
}

static void
holder_free(void *p)
{
    freed++;
    xfree(p);
}

static const struct rb_ractor_local_storage_type holder_type = { holder_mark, holder_free };

static VALUE
value_get(VALUE self)
{
    return rb_ractor_local_storage_value(value_key);
}

/* [set?, value], the value as it was when it is not set. */
static VALUE
value_lookup(VALUE self)
{
    VALUE val = ID2SYM(rb_intern("untouched"));
    bool set = rb_ractor_local_storage_value_lookup(value_key, &val);
    return rb_assoc_new(set ? Qtrue : Qfalse, val);
}

static VALUE
value_set(VALUE self, VALUE val)
{
    rb_ractor_local_storage_value_set(value_key, val);
    return val;
}

static VALUE
unset_get(VALUE self)
{
    return rb_ractor_local_storage_value(unset_key);
}

static VALUE
ptr_get(VALUE self)
{
    struct holder *h = rb_ractor_local_storage_ptr(ptr_key);
    return h ? h->obj : ID2SYM(rb_intern("null"));
}

static VALUE
ptr_set(VALUE self, VALUE obj)
{
    struct holder *old = rb_ractor_local_storage_ptr(ptr_key);
    struct holder *h = ALLOC(struct holder);
    h->obj = obj;
    rb_ractor_local_storage_ptr_set(ptr_key, h);
    /* Setting does not free what was there. */
    int before = freed;
    if (old)
        xfree(old);
    return INT2NUM(freed - before);
}

static VALUE
plain(VALUE self)
{
    char *p = rb_ractor_local_storage_ptr(plain_key);
    if (!p) {
        p = ruby_xmalloc(1);
        *p = 0;
        rb_ractor_local_storage_ptr_set(plain_key, p);
    }
    return INT2NUM(++*p);
}

static VALUE
freed_count(VALUE self)
{
    return INT2NUM(freed);
}

static VALUE
in_thread_body(void *p)
{
    return value_get(Qnil);
}

/* The storage as a thread made by C sees it. */
static VALUE
in_thread(VALUE self)
{
    return rb_funcall(rb_thread_create(in_thread_body, NULL), rb_intern("value"), 0);
}

static VALUE
shareable_p(VALUE self, VALUE obj)
{
    return rb_ractor_shareable_p(obj) ? Qtrue : Qfalse;
}

static VALUE
make_shareable(VALUE self, VALUE obj)
{
    return rb_ractor_make_shareable(obj);
}

static VALUE
make_shareable_copy(VALUE self, VALUE obj)
{
    return rb_ractor_make_shareable_copy(obj);
}

static VALUE
stdio(VALUE self)
{
    return rb_ary_new_from_args(3, rb_ractor_stdin(), rb_ractor_stdout(), rb_ractor_stderr());
}

static VALUE
stderr_set(VALUE self, VALUE io)
{
    rb_ractor_stderr_set(io);
    return Qnil;
}

static VALUE
ractor_class(VALUE self)
{
    return rb_cRactor;
}

void
Init_capi_ractor(void)
{
    rb_ext_ractor_safe(true);
    value_key = rb_ractor_local_storage_value_newkey();
    unset_key = rb_ractor_local_storage_value_newkey();
    ptr_key = rb_ractor_local_storage_ptr_newkey(&holder_type);
    plain_key = rb_ractor_local_storage_ptr_newkey(RB_RACTOR_LOCAL_STORAGE_TYPE_FREE);
    VALUE m = rb_define_module("CapiRactor");
    rb_define_module_function(m, "value_get", value_get, 0);
    rb_define_module_function(m, "value_lookup", value_lookup, 0);
    rb_define_module_function(m, "value_set", value_set, 1);
    rb_define_module_function(m, "unset_get", unset_get, 0);
    rb_define_module_function(m, "ptr_get", ptr_get, 0);
    rb_define_module_function(m, "ptr_set", ptr_set, 1);
    rb_define_module_function(m, "plain", plain, 0);
    rb_define_module_function(m, "freed", freed_count, 0);
    rb_define_module_function(m, "in_thread", in_thread, 0);
    rb_define_module_function(m, "shareable?", shareable_p, 1);
    rb_define_module_function(m, "make_shareable", make_shareable, 1);
    rb_define_module_function(m, "make_shareable_copy", make_shareable_copy, 1);
    rb_define_module_function(m, "stdio", stdio, 0);
    rb_define_module_function(m, "stderr_set", stderr_set, 1);
    rb_define_module_function(m, "ractor_class", ractor_class, 0);
}
