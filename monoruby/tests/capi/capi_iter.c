/* rb_iter_break, rb_iterate, rb_proc_new and rb_block_lambda (#3203). */
#include <ruby.h>

static VALUE
i_break(VALUE self)
{
    rb_iter_break();
    return Qnil;
}

static VALUE
i_break_value(VALUE self, VALUE val)
{
    rb_iter_break_value(val);
    return Qnil;
}

static VALUE
collect(RB_BLOCK_CALL_FUNC_ARGLIST(y, list))
{
    rb_ary_push(list, y);
    return y;
}

static VALUE
break_with_yielded(RB_BLOCK_CALL_FUNC_ARGLIST(y, list))
{
    rb_iter_break_value(y);
    return Qnil;
}

static VALUE
it_funcall(VALUE obj)
{
    return rb_funcall(obj, rb_intern("each"), 0);
}

/* The first call takes the block; the second has none. */
static VALUE
it_funcall_twice(VALUE obj)
{
    VALUE a = rb_funcall(obj, rb_intern("each"), 0);
    VALUE b = rb_funcall(obj, rb_intern("each"), 0);
    return rb_assoc_new(rb_obj_class(a), rb_obj_class(b));
}

/* The block is not the one of the running method. */
static VALUE
it_given(VALUE obj)
{
    int given = rb_block_given_p();
    rb_funcall(obj, rb_intern("each"), 0);
    return given ? Qtrue : Qfalse;
}

static VALUE
i_iterate_given(VALUE self)
{
    return rb_iterate(it_given, rb_ary_new(), collect, Qnil);
}

static VALUE
i_iterate(VALUE self, VALUE obj, VALUE which)
{
    static VALUE (*const fns[])(VALUE) = { rb_each, it_funcall, it_funcall_twice };
    VALUE list = rb_ary_new();
    VALUE r = rb_iterate(fns[FIX2INT(which)], obj, collect, list);
    return rb_ary_new_from_args(3, r, list, rb_obj_class(rb_funcall(obj, rb_intern("each"), 0)));
}

static VALUE
i_iterate_break(VALUE self, VALUE obj)
{
    return rb_iterate(rb_each, obj, break_with_yielded, Qnil);
}

static VALUE
i_block_call(VALUE self, VALUE obj, VALUE mid)
{
    return rb_block_call(obj, rb_sym2id(mid), 0, 0, collect, rb_ary_new());
}

static VALUE
i_block_call_break(VALUE self, VALUE obj)
{
    return rb_block_call(obj, rb_intern("each"), 0, 0, break_with_yielded, Qnil);
}

static VALUE
i_proc_new(VALUE self)
{
    return rb_proc_new(collect, rb_ary_new());
}

static VALUE
i_proc_break(VALUE self)
{
    return rb_proc_new(break_with_yielded, Qnil);
}

static VALUE
i_block_lambda(VALUE self)
{
    return rb_block_lambda();
}

void
Init_capi_iter(void)
{
    VALUE m = rb_define_module("CapiIter");
    rb_define_singleton_method(m, "break_", i_break, 0);
    rb_define_singleton_method(m, "break_value", i_break_value, 1);
    rb_define_singleton_method(m, "iterate", i_iterate, 2);
    rb_define_singleton_method(m, "iterate_given", i_iterate_given, 0);
    rb_define_singleton_method(m, "iterate_break", i_iterate_break, 1);
    rb_define_singleton_method(m, "block_call", i_block_call, 2);
    rb_define_singleton_method(m, "block_call_break", i_block_call_break, 1);
    rb_define_singleton_method(m, "proc_new", i_proc_new, 0);
    rb_define_singleton_method(m, "proc_break", i_proc_break, 0);
    rb_define_singleton_method(m, "block_lambda", i_block_lambda, 0);
}
