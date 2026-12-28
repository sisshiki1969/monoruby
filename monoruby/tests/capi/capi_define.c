/* Methods over one C function (#3200), and what defining classes and
 * constants from C calls and allows (#3203). */
#include <ruby.h>

static VALUE
call_super(int argc, VALUE *argv, VALUE self)
{
    return rb_call_super(argc, argv);
}

static VALUE
call_super_kw(int argc, VALUE *argv, VALUE self)
{
    return rb_call_super_kw(argc, argv, RB_PASS_CALLED_KEYWORDS);
}

static VALUE
this_func(VALUE self)
{
    return rb_ary_new_from_args(2, ID2SYM(rb_frame_this_func()), ID2SYM(rb_frame_callee()));
}

/* The same in a function run as a block (#3213). */
static VALUE
this_func_block(RB_BLOCK_CALL_FUNC_ARGLIST(x, data))
{
    return this_func(x);
}

static VALUE
in_block_call(VALUE self)
{
    return rb_block_call(rb_ary_new_from_args(1, self), rb_intern("map"), 0, NULL, this_func_block, Qnil);
}

static VALUE
in_proc(VALUE self)
{
    return rb_proc_new(this_func_block, Qnil);
}

static VALUE
nested_block(RB_BLOCK_CALL_FUNC_ARGLIST(x, data))
{
    return rb_ary_new_from_args(3, this_func(x), in_block_call(x), rb_funcall(x, rb_intern("in_ruby"), 0));
}

static VALUE
in_nested_block(VALUE self)
{
    return rb_block_call(rb_ary_new_from_args(1, self), rb_intern("map"), 0, NULL, nested_block, Qnil);
}

static VALUE
one(VALUE self)
{
    return INT2FIX(1);
}

static VALUE
two(VALUE self)
{
    return INT2FIX(2);
}

static VALUE
d_method(VALUE self, VALUE klass, VALUE name, VALUE which)
{
    const char *n = StringValueCStr(name);
    switch (FIX2INT(which)) {
      case 0: rb_define_method(klass, n, call_super, -1); break;
      case 1: rb_define_method(klass, n, call_super_kw, -1); break;
      case 2: rb_define_method(klass, n, this_func, 0); break;
      case 3: rb_define_method(klass, n, one, 0); break;
      case 4: rb_define_method(klass, n, two, 0); break;
      case 5: rb_define_method(klass, n, in_block_call, 0); break;
      case 6: rb_define_method(klass, n, in_proc, 0); break;
      case 7: rb_define_method(klass, n, in_nested_block, 0); break;
    }
    return Qnil;
}

static VALUE
d_class(VALUE self, VALUE super)
{
    return rb_define_class("CapiDefined", super);
}

static VALUE
d_class_under(VALUE self, VALUE outer, VALUE super)
{
    return rb_define_class_under(outer, "Under", super);
}

static VALUE
d_class_id_under(VALUE self, VALUE outer, VALUE super)
{
    return rb_define_class_id_under(outer, rb_intern("UnderId"), super);
}

static VALUE
d_class_id(VALUE self, VALUE super)
{
    return rb_define_class_id(rb_intern("ById"), super);
}

static VALUE
d_class_new(VALUE self, VALUE super)
{
    return rb_class_new(super);
}

static VALUE
d_module_under(VALUE self, VALUE outer)
{
    return rb_define_module_under(outer, "Mod");
}

static VALUE
d_const_set(VALUE self, VALUE mod, VALUE name, VALUE val)
{
    rb_const_set(mod, rb_intern_str(name), val);
    return Qnil;
}

static VALUE
d_define_const(VALUE self, VALUE mod, VALUE name, VALUE val)
{
    rb_define_const(mod, StringValueCStr(name), val);
    return Qnil;
}

static VALUE
d_const_get(VALUE self, VALUE mod, VALUE name)
{
    return rb_const_get(mod, rb_intern_str(name));
}

static VALUE
d_const_get_at(VALUE self, VALUE mod, VALUE name)
{
    return rb_const_get_at(mod, rb_intern_str(name));
}

static VALUE
d_const_get_from(VALUE self, VALUE mod, VALUE name)
{
    return rb_const_get_from(mod, rb_intern_str(name));
}

static VALUE
d_const_defined(VALUE self, VALUE mod, VALUE name)
{
    ID id = rb_intern_str(name);
    return rb_ary_new_from_args(3, rb_const_defined(mod, id) ? Qtrue : Qfalse,
                                rb_const_defined_at(mod, id) ? Qtrue : Qfalse,
                                rb_const_defined_from(mod, id) ? Qtrue : Qfalse);
}

static VALUE
d_const_remove(VALUE self, VALUE mod, VALUE name)
{
    return rb_const_remove(mod, rb_intern_str(name));
}

static VALUE
d_cvar_defined(VALUE self, VALUE mod, VALUE name)
{
    return rb_cvar_defined(mod, rb_intern_str(name));
}

static VALUE
d_fatal(VALUE self, VALUE msg)
{
    rb_raise(rb_eFatal, "%s", StringValueCStr(msg));
}

void
Init_capi_define(void)
{
    VALUE m = rb_define_module("CapiDefine");
    rb_define_singleton_method(m, "method_", d_method, 3);
    rb_define_singleton_method(m, "class_", d_class, 1);
    rb_define_singleton_method(m, "class_under", d_class_under, 2);
    rb_define_singleton_method(m, "class_id_under", d_class_id_under, 2);
    rb_define_singleton_method(m, "class_id", d_class_id, 1);
    rb_define_singleton_method(m, "class_new", d_class_new, 1);
    rb_define_singleton_method(m, "module_under", d_module_under, 1);
    rb_define_singleton_method(m, "const_set_", d_const_set, 3);
    rb_define_singleton_method(m, "define_const", d_define_const, 3);
    rb_define_singleton_method(m, "const_get_", d_const_get, 2);
    rb_define_singleton_method(m, "const_get_at", d_const_get_at, 2);
    rb_define_singleton_method(m, "const_get_from", d_const_get_from, 2);
    rb_define_singleton_method(m, "const_defined_", d_const_defined, 2);
    rb_define_singleton_method(m, "const_remove", d_const_remove, 2);
    rb_define_singleton_method(m, "cvar_defined", d_cvar_defined, 2);
    rb_define_singleton_method(m, "fatal", d_fatal, 1);
}
