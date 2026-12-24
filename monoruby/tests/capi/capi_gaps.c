/*
 * API that real gems' extensions (psych, sqlite3, nokogiri, zlib, racc)
 * use and an earlier layer lacked: non-local exits through rb_protect,
 * rb_integer_pack, rb_range_beg_len, rb_utf8_str_new_static,
 * rb_enc_str_buf_cat, rb_io_extract_encoding_option, hidden instance
 * variables, rb_pid_t and STRINGIZE; and what liquid-c and rbs (ruby-bench)
 * use: snprintf(NULL, 0, ...) for the length, a positive rb_str_capacity,
 * rb_check_symbol_cstr, rb_obj_encoding, alloca, an alloc function keeping
 * its own object in the payload, ruby_vm_at_exit; and what bootsnap and
 * io-console use: DLEXT / DLEXT_MAXLEN / SOEXT and InitVM; and encoding
 * indices as Encoding.list positions, rb_define_dummy_encoding,
 * rb_enc_alias and rb_enc_associate on a Regexp (ruby/spec's
 * capi/encoding_spec); and the exception an extension catches with
 * rb_protect / rb_rescue2 (the raised object, with its instance
 * variables and backtrace), and Data objects of a class whose allocator
 * is undefined or the default one (rb_data_object_check); and what ffi
 * uses: an alloc function given to a class that already has subclasses,
 * NUM2ULL / NUM2ULONG of what `to_int` makes, ruby_native_thread_p, and
 * a function of the extension that Fiddle calls and that calls Ruby.
 * Built against
 * CRuby and monoruby by
 * tests/capi.rs; the output must be identical.
 */
#include <ruby.h>
#include <ruby/thread.h>
#include <ruby/encoding.h>
#include <ruby/io.h>
#include <ruby/oniguruma.h>
#include <ruby/vm.h>
#include <string.h>

static VALUE
g_yield(VALUE arg)
{
    return rb_yield(arg);
}

/* Runs the block under rb_protect and re-raises whatever left it, as
 * psych's parser does around its event handlers. */
static VALUE
g_protect_yield(VALUE self, VALUE arg)
{
    (void)self;
    int state = 0;
    VALUE r = rb_protect(g_yield, arg, &state);
    if (state)
        rb_jump_tag(state);
    return rb_ary_new_from_args(2, ID2SYM(rb_intern("normal")), r);
}

static VALUE
g_noop(VALUE arg)
{
    (void)arg;
    return Qnil;
}

static VALUE
g_ensure_yield(VALUE self, VALUE arg)
{
    (void)self;
    return rb_ensure(g_yield, arg, g_noop, Qnil);
}

/* [result, the bytes] of rb_integer_pack into numwords * wordsize bytes */
static VALUE
g_pack(VALUE self, VALUE v, VALUE numwords, VALUE wordsize, VALUE flags)
{
    (void)self;
    unsigned char buf[64];
    size_t n = NUM2SIZET(numwords), w = NUM2SIZET(wordsize);
    if (n * w > sizeof(buf))
        rb_raise(rb_eArgError, "too big");
    memset(buf, 0xaa, sizeof(buf));
    int r = rb_integer_pack(v, buf, n, w, 0, NUM2INT(flags));
    return rb_ary_new_from_args(2, INT2FIX(r), rb_str_new((const char *)buf, (long)(n * w)));
}

/* rb_integer_unpack of the bytes of str as numwords * wordsize */
static VALUE
g_unpack(VALUE self, VALUE str, VALUE numwords, VALUE wordsize, VALUE flags)
{
    (void)self;
    size_t n = NUM2SIZET(numwords), w = NUM2SIZET(wordsize);
    if ((size_t)RSTRING_LEN(str) < n * w)
        rb_raise(rb_eArgError, "too short");
    return rb_integer_unpack(RSTRING_PTR(str), n, w, 0, NUM2INT(flags));
}

static VALUE
g_negative_flag(VALUE self)
{
    (void)self;
    return INT2FIX(INTEGER_PACK_NEGATIVE);
}

/* [rb_absint_size, its nlz bits] */
static VALUE
g_absint(VALUE self, VALUE v)
{
    (void)self;
    int nlz = -1;
    size_t n = rb_absint_size(v, &nlz);
    return rb_ary_new_from_args(2, SIZET2NUM(n), INT2FIX(nlz));
}

static VALUE
g_range_new(VALUE self, VALUE b, VALUE e, VALUE excl)
{
    (void)self;
    return rb_range_new(b, e, RTEST(excl));
}

static VALUE
g_hash_fetch(VALUE self, VALUE h, VALUE k)
{
    (void)self;
    return rb_hash_fetch(h, k);
}

/* rb_hash_aset, then [the stored key, whether it is the given one, its frozen?, rb_hash_size] */
static VALUE
g_hash_aset(VALUE self, VALUE h, VALUE k, VALUE v)
{
    (void)self;
    rb_hash_aset(h, k, v);
    VALUE keys = rb_funcall(h, rb_intern("keys"), 0);
    VALUE stored = rb_ary_entry(keys, RARRAY_LEN(keys) - 1);
    return rb_ary_new_from_args(4, stored, stored == k ? Qtrue : Qfalse,
                                OBJ_FROZEN(stored) ? Qtrue : Qfalse, rb_hash_size(h));
}

static VALUE
g_ary_store(VALUE self, VALUE a, VALUE i, VALUE v)
{
    (void)self;
    rb_ary_store(a, NUM2LONG(i), v);
    return a;
}

static VALUE
g_ary_from_values(VALUE self, VALUE a)
{
    (void)self;
    VALUE r = rb_ary_new_from_values(RARRAY_LEN(a), RARRAY_CONST_PTR(a));
    return rb_ary_new_from_args(2, r, r == a ? Qtrue : Qfalse);
}

static VALUE
g_flags(VALUE self)
{
    (void)self;
    return rb_ary_new_from_args(4, INT2FIX(INTEGER_PACK_LITTLE_ENDIAN), INT2FIX(INTEGER_PACK_BIG_ENDIAN),
                                INT2FIX(INTEGER_PACK_2COMP), INT2FIX(INTEGER_PACK_NATIVE_BYTE_ORDER));
}

static VALUE
g_beg_len(VALUE self, VALUE range, VALUE len, VALUE err)
{
    (void)self;
    long beg = -1, rlen = -1;
    VALUE r = rb_range_beg_len(range, &beg, &rlen, NUM2LONG(len), NUM2INT(err));
    if (r == Qtrue)
        return rb_ary_new_from_args(3, Qtrue, LONG2NUM(beg), LONG2NUM(rlen));
    return rb_ary_new_from_args(1, r);
}

static VALUE
g_strings(VALUE self)
{
    (void)self;
    VALUE s = rb_utf8_str_new_static("caf\xc3\xa9", 5);
    VALUE b = rb_str_buf_new(0);
    rb_enc_str_buf_cat(b, "\xc3\xa9t\xc3\xa9", 6, rb_utf8_encoding());
    return rb_ary_new_from_args(4, s, rb_enc_from_encoding(rb_enc_get(s)), b, rb_enc_from_encoding(rb_enc_get(b)));
}

/* rb_enc_str_buf_cat appends in place when the encodings agree or the
 * text is ASCII between ASCII-compatible encodings, and keeps the
 * receiver's encoding then; otherwise string.c's rules decide. */
static VALUE
g_buf_cat(VALUE self)
{
    (void)self;
    VALUE bin = rb_str_buf_new(0);
    rb_enc_str_buf_cat(bin, "\xff", 1, rb_ascii8bit_encoding());
    rb_enc_str_buf_cat(bin, "GET /", 5, rb_utf8_encoding());
    VALUE us = rb_usascii_str_new_cstr("a");
    rb_enc_str_buf_cat(us, "bc", 2, rb_utf8_encoding());
    VALUE u8 = rb_utf8_str_new_cstr("x");
    rb_enc_str_buf_cat(u8, "\xc3\xa9", 2, rb_utf8_encoding());
    rb_enc_str_buf_cat(u8, "yz", 2, rb_ascii8bit_encoding());
    VALUE us2 = rb_usascii_str_new_cstr("a");
    rb_enc_str_buf_cat(us2, "\xc3\xa9", 2, rb_utf8_encoding());
    VALUE res = rb_ary_new();
    VALUE strs[4] = {bin, us, u8, us2};
    for (int i = 0; i < 4; i++) {
        rb_ary_push(res, strs[i]);
        rb_ary_push(res, rb_enc_from_encoding(rb_enc_get(strs[i])));
    }
    return res;
}

static VALUE
enc_or_nil(rb_encoding *e)
{
    return e ? rb_enc_from_encoding(e) : Qnil;
}

static VALUE
g_extract(VALUE self, VALUE opts)
{
    (void)self;
    rb_encoding *enc = NULL, *enc2 = NULL;
    int r = rb_io_extract_encoding_option(opts, &enc, &enc2, NULL);
    return rb_ary_new_from_args(3, INT2FIX(r), enc_or_nil(enc), enc_or_nil(enc2));
}

/* A name without '@' is invisible to Ruby, as sqlite3's "-aggregators". */
static VALUE
g_hidden(VALUE self, VALUE obj)
{
    (void)self;
    ID id = rb_intern("-hidden");
    VALUE before = rb_ivar_defined(obj, id);
    rb_iv_set(obj, "-hidden", INT2FIX(7));
    return rb_ary_new_from_args(4, before, rb_ivar_defined(obj, id), rb_iv_get(obj, "-hidden"),
                                rb_funcall(obj, rb_intern("instance_variables"), 0));
}

static VALUE
g_misc(VALUE self)
{
    (void)self;
    rb_pid_t pid = getpid();
    return rb_ary_new_from_args(2, rb_str_new_cstr(STRINGIZE(1.2.3)), pid > 0 ? Qtrue : Qfalse);
}

/* $_ of the calling Ruby frame, and a global set and read back. */
static VALUE
g_lastline(VALUE self)
{
    (void)self;
    rb_gv_set("capi_gaps_gv", INT2FIX(3));
    return rb_ary_new_from_args(2, rb_lastline_get(), rb_gv_get("$capi_gaps_gv"));
}

/* rb_thread_local_aref (fiber-local, as Thread#[]), and rb_obj_freeze
 * freezing an existing singleton class with the object. */
static VALUE
g_local(VALUE self, VALUE thread, VALUE key)
{
    (void)self;
    return rb_thread_local_aref(thread, SYM2ID(key));
}

static VALUE
g_freeze(VALUE self, VALUE obj)
{
    (void)self;
    rb_obj_freeze(obj);
    return rb_ary_new_from_args(2, OBJ_FROZEN(obj) ? Qtrue : Qfalse,
                                rb_funcall(rb_singleton_class(obj), rb_intern("frozen?"), 0));
}

/* liquid-c's write_fixnum: the length from snprintf(NULL, 0), then the
 * digits into the string's spare capacity, grown by doubling
 * rb_str_capacity (which therefore must not be 0). */
static VALUE
g_append_num(VALUE self, VALUE out, VALUE num)
{
    (void)self;
    long long number = RB_NUM2LL(num);
    int write_length = snprintf(NULL, 0, "%lld", number);
    long old_size = RSTRING_LEN(out);
    long new_size = old_size + write_length;
    long capacity = rb_str_capacity(out);
    if (new_size > capacity) {
        do {
            capacity *= 2;
        } while (new_size > capacity);
        rb_str_resize(out, capacity);
    }
    rb_str_set_len(out, new_size);
    snprintf(RSTRING_PTR(out) + old_size, write_length + 1, "%lld", number);
    char small[3];
    int n = snprintf(small, sizeof(small), "%c%c%c%s", 'a', 'b', 'c', "def");
    return rb_ary_new_from_args(3, out, INT2FIX(n), rb_str_new_cstr(small));
}

static VALUE
g_symbols(VALUE self, VALUE name)
{
    (void)self;
    rb_encoding *utf8 = rb_utf8_encoding();
    VALUE sym = rb_check_symbol_cstr(RSTRING_PTR(name), RSTRING_LEN(name), utf8);
    char *buf = alloca(4);
    memcpy(buf, "abc", 4);
    VALUE frozen = rb_str_dup_frozen(rb_str_new_cstr(buf));
    return rb_ary_new_from_args(4, sym, rb_obj_encoding(rb_utf8_str_new_literal("x")),
                                frozen, OBJ_FROZEN(frozen) ? Qtrue : Qfalse);
}

/* liquid-c's DocumentBody: the alloc function keeps its object in the
 * payload and later asks whether that object is frozen. */
struct g_selfref {
    VALUE self;
};

static void
g_selfref_mark(void *p)
{
    rb_gc_mark(((struct g_selfref *)p)->self);
}

static const rb_data_type_t g_selfref_type = {
    "capi_gaps_selfref", { g_selfref_mark, RUBY_TYPED_DEFAULT_FREE, NULL }, NULL, NULL, 0
};

static VALUE
g_selfref_alloc(VALUE klass)
{
    struct g_selfref *p;
    VALUE obj = TypedData_Make_Struct(klass, struct g_selfref, &g_selfref_type, p);
    p->self = obj;
    return obj;
}

static VALUE
g_selfref_check(VALUE self)
{
    struct g_selfref *p;
    TypedData_Get_Struct(self, struct g_selfref, &g_selfref_type, p);
    return rb_ary_new_from_args(2, p->self == self ? Qtrue : Qfalse,
                                RB_OBJ_FROZEN(p->self) ? Qtrue : Qfalse);
}

static void
g_vm_exit(ruby_vm_t *vm)
{
    (void)vm;
}

/* What bootsnap and io-console take from the headers: the extension
 * suffix macros of ruby/config.h, and InitVM, which Init_console uses to
 * run its InitVM_console. */
static VALUE
g_dlext(VALUE self)
{
    (void)self;
    return rb_ary_new_from_args(3, rb_str_new_cstr(DLEXT), INT2FIX(DLEXT_MAXLEN),
                                rb_str_new_cstr(SOEXT));
}

/* An encoding's index, by name and by object, and the round trip
 * through rb_enc_from_index. */
static VALUE
g_enc_index(VALUE self, VALUE name)
{
    (void)self;
    int i = rb_enc_find_index(StringValueCStr(name));
    int j = rb_to_encoding_index(name);
    rb_encoding *e = rb_enc_from_index(i);
    return rb_ary_new_from_args(3, INT2FIX(i), INT2FIX(j), INT2FIX(e ? rb_enc_to_index(e) : -1));
}

static VALUE
g_enc_name(VALUE self, VALUE idx)
{
    (void)self;
    rb_encoding *e = rb_enc_from_index(NUM2INT(idx));
    return e ? rb_str_new_cstr(rb_enc_name(e)) : Qnil;
}

static VALUE
g_define_dummy(VALUE self, VALUE name)
{
    (void)self;
    return INT2FIX(rb_define_dummy_encoding(StringValueCStr(name)));
}

static VALUE
g_enc_alias(VALUE self, VALUE alias, VALUE orig)
{
    (void)self;
    return INT2FIX(rb_enc_alias(StringValueCStr(alias), StringValueCStr(orig)));
}

static VALUE
g_associate(VALUE self, VALUE obj, VALUE name)
{
    (void)self;
    return rb_enc_associate(obj, rb_enc_find(StringValueCStr(name)));
}

/* The exception rb_protect caught, as rb_errinfo has it. */
static VALUE
g_protect_errinfo(VALUE self, VALUE arg)
{
    (void)self;
    int state = 0;
    rb_protect(g_yield, arg, &state);
    VALUE e = rb_errinfo();
    rb_set_errinfo(Qnil);
    return rb_ary_new_from_args(2, INT2FIX(state != 0), e);
}

static VALUE
g_rescue_return(VALUE arg, VALUE exc)
{
    (void)arg;
    return exc;
}

static VALUE
g_rescue_reraise(VALUE arg, VALUE exc)
{
    (void)arg;
    rb_exc_raise(exc);
    return Qnil;
}

/* The exception the rescue function of rb_rescue2 is handed. */
static VALUE
g_rescue_yield(VALUE self, VALUE arg)
{
    (void)self;
    return rb_rescue2(g_yield, arg, g_rescue_return, Qnil, rb_eException, (VALUE)0);
}

/* rb_rescue2 whose rescue function raises the exception again. */
static VALUE
g_rescue_raise_yield(VALUE self, VALUE arg)
{
    (void)self;
    return rb_rescue2(g_yield, arg, g_rescue_reraise, Qnil, rb_eException, (VALUE)0);
}

static int g_data_payload;
static const rb_data_type_t g_data_type = {"capi_gaps_data", {0, 0, 0}, 0, 0, RUBY_TYPED_FREE_IMMEDIATELY};

static VALUE
g_wrap(VALUE self, VALUE klass)
{
    (void)self;
    return TypedData_Wrap_Struct(klass, &g_data_type, &g_data_payload);
}

static VALUE
g_undef_alloc(VALUE self, VALUE klass)
{
    (void)self;
    rb_undef_alloc_func(klass);
    return Qnil;
}

static VALUE
g_data_alloc(VALUE klass)
{
    return TypedData_Wrap_Struct(klass, &g_data_type, &g_data_payload);
}

static VALUE
g_define_alloc(VALUE self, VALUE klass)
{
    (void)self;
    rb_define_alloc_func(klass, g_data_alloc);
    return Qnil;
}

static VALUE
g_has_alloc(VALUE self, VALUE klass)
{
    (void)self;
    return rb_get_alloc_func(klass) ? Qtrue : Qfalse;
}

/* An alloc function given to a class after its subclasses were made. */
struct late_box {
    long v;
};

static const rb_data_type_t late_box_type = {
    "late_box", { 0, RUBY_DEFAULT_FREE, 0 }, 0, 0, RUBY_TYPED_FREE_IMMEDIATELY,
};

static VALUE
late_alloc(VALUE klass)
{
    struct late_box *b;
    VALUE obj = TypedData_Make_Struct(klass, struct late_box, &late_box_type, b);
    b->v = 7;
    return obj;
}

static VALUE
late_get(VALUE self)
{
    struct late_box *b;
    TypedData_Get_Struct(self, struct late_box, &late_box_type, b);
    return LONG2NUM(b->v);
}

static VALUE
g_late_sub(VALUE self, VALUE name, VALUE super)
{
    return rb_define_class_under(self, StringValueCStr(name), super);
}

static VALUE
g_late_alloc(VALUE self, VALUE klass)
{
    (void)self;
    rb_define_alloc_func(klass, late_alloc);
    rb_define_method(klass, "late_get", late_get, 0);
    return klass;
}

static VALUE
g_num2ull(VALUE self, VALUE v)
{
    (void)self;
    return ULL2NUM(NUM2ULL(v));
}

static VALUE
g_num2ulong(VALUE self, VALUE v)
{
    (void)self;
    return ULONG2NUM(NUM2ULONG(v));
}

static VALUE
g_to_int(VALUE self, VALUE v)
{
    (void)self;
    return rb_to_int(v);
}

static VALUE
g_native_thread(VALUE self)
{
    (void)self;
    return INT2FIX(ruby_native_thread_p());
}

/* Functions of the extension that Fiddle calls through their addresses:
 * no Ruby call of the extension is under them. */
static VALUE fc_callable = Qnil;

static long
fc_thread(void)
{
    return ruby_native_thread_p() * 10 + ruby_thread_has_gvl_p();
}

static long
fc_call(long x)
{
    VALUE r = rb_funcall(fc_callable, rb_intern("call"), 1, LONG2NUM(x));
    VALUE s = rb_str_new_cstr("abc");
    return NUM2LONG(r) + RSTRING_LEN(s);
}

static VALUE
fc_body(VALUE arg)
{
    return rb_funcall(fc_callable, rb_intern("call"), 1, arg);
}

static long
fc_protect(long x)
{
    int state = 0;
    VALUE r = rb_protect(fc_body, LONG2NUM(x), &state);
    if (state) {
        rb_set_errinfo(Qnil);
        return -1;
    }
    return NUM2LONG(r);
}

/* Functions Fiddle made (`Fiddle::Closure`), called by a method of the
 * extension: `n` times, the answers summed up. */
static VALUE
g_fp_int(VALUE self, VALUE addr, VALUE x, VALUE n)
{
    int (*fp)(int) = (int (*)(int))(uintptr_t)NUM2ULL(addr);
    int sum = 0;
    (void)self;
    for (int i = 0; i < NUM2INT(n); i++)
        sum += fp(NUM2INT(x) + i);
    return INT2NUM(sum);
}

static VALUE
g_fp_void(VALUE self, VALUE addr)
{
    void (*fp)(void) = (void (*)(void))(uintptr_t)NUM2ULL(addr);
    (void)self;
    fp();
    return Qnil;
}

/* The same from the hooks of a global variable. */
static int (*fp_gvar)(int);

static VALUE
fp_gvar_get(ID id, VALUE *data)
{
    (void)id;
    (void)data;
    return INT2NUM(fp_gvar(1));
}

static void
fp_gvar_set(VALUE val, ID id, VALUE *data)
{
    (void)id;
    (void)data;
    fp_gvar(NUM2INT(val));
}

static VALUE
g_fp_gvar(VALUE self, VALUE addr)
{
    (void)self;
    fp_gvar = (int (*)(int))(uintptr_t)NUM2ULL(addr);
    rb_define_virtual_variable("$capi_gaps_fp", fp_gvar_get, fp_gvar_set);
    return Qnil;
}

static VALUE
g_yield_twice(VALUE self)
{
    (void)self;
    rb_yield(INT2FIX(1));
    rb_yield(INT2FIX(2));
    return Qnil;
}

static VALUE
g_fc_set(VALUE self, VALUE callable)
{
    (void)self;
    fc_callable = callable;
    return callable;
}

static VALUE
g_fc_addrs(VALUE self)
{
    (void)self;
    return rb_ary_new_from_args(3, ULL2NUM((unsigned long long)(uintptr_t)fc_thread),
                                ULL2NUM((unsigned long long)(uintptr_t)fc_call),
                                ULL2NUM((unsigned long long)(uintptr_t)fc_protect));
}

void InitVM_capi_gaps(void);
void
InitVM_capi_gaps(void)
{
    rb_define_singleton_method(rb_define_module("CapiGaps"), "dlext", g_dlext, 0);
}

void
Init_capi_gaps(void)
{
    InitVM(capi_gaps);
    VALUE m = rb_define_module("CapiGaps");
    rb_define_singleton_method(m, "protect_yield", g_protect_yield, 1);
    rb_define_singleton_method(m, "ensure_yield", g_ensure_yield, 1);
    rb_define_singleton_method(m, "pack", g_pack, 4);
    rb_define_singleton_method(m, "unpack", g_unpack, 4);
    rb_define_singleton_method(m, "negative_flag", g_negative_flag, 0);
    rb_define_singleton_method(m, "absint", g_absint, 1);
    rb_define_singleton_method(m, "range_new", g_range_new, 3);
    rb_define_singleton_method(m, "hash_fetch", g_hash_fetch, 2);
    rb_define_singleton_method(m, "hash_aset", g_hash_aset, 3);
    rb_define_singleton_method(m, "ary_store", g_ary_store, 3);
    rb_define_singleton_method(m, "ary_from_values", g_ary_from_values, 1);
    rb_define_singleton_method(m, "flags", g_flags, 0);
    rb_define_singleton_method(m, "beg_len", g_beg_len, 3);
    rb_define_singleton_method(m, "strings", g_strings, 0);
    rb_define_singleton_method(m, "buf_cat", g_buf_cat, 0);
    rb_define_singleton_method(m, "extract", g_extract, 1);
    rb_define_singleton_method(m, "hidden", g_hidden, 1);
    rb_define_singleton_method(m, "misc", g_misc, 0);
    rb_define_singleton_method(m, "lastline", g_lastline, 0);
    rb_define_singleton_method(m, "local", g_local, 2);
    rb_define_singleton_method(m, "freeze", g_freeze, 1);
    rb_define_singleton_method(m, "append_num", g_append_num, 2);
    rb_define_singleton_method(m, "symbols", g_symbols, 1);
    rb_define_singleton_method(m, "enc_index", g_enc_index, 1);
    rb_define_singleton_method(m, "enc_name", g_enc_name, 1);
    rb_define_singleton_method(m, "define_dummy", g_define_dummy, 1);
    rb_define_singleton_method(m, "enc_alias", g_enc_alias, 2);
    rb_define_singleton_method(m, "associate", g_associate, 2);
    rb_define_singleton_method(m, "protect_errinfo", g_protect_errinfo, 1);
    rb_define_singleton_method(m, "rescue_yield", g_rescue_yield, 1);
    rb_define_singleton_method(m, "rescue_raise_yield", g_rescue_raise_yield, 1);
    rb_define_singleton_method(m, "wrap", g_wrap, 1);
    rb_define_singleton_method(m, "undef_alloc", g_undef_alloc, 1);
    rb_define_singleton_method(m, "define_alloc", g_define_alloc, 1);
    rb_define_singleton_method(m, "has_alloc", g_has_alloc, 1);
    VALUE c = rb_define_class_under(m, "SelfRef", rb_cObject);
    rb_define_alloc_func(c, g_selfref_alloc);
    rb_define_method(c, "check", g_selfref_check, 0);
    ruby_vm_at_exit(g_vm_exit);
    rb_define_singleton_method(m, "late_alloc", g_late_alloc, 1);
    rb_define_singleton_method(m, "late_sub", g_late_sub, 2);
    rb_define_singleton_method(m, "num2ull", g_num2ull, 1);
    rb_define_singleton_method(m, "num2ulong", g_num2ulong, 1);
    rb_define_singleton_method(m, "to_int", g_to_int, 1);
    rb_define_singleton_method(m, "native_thread", g_native_thread, 0);
    rb_gc_register_address(&fc_callable);
    rb_define_singleton_method(m, "fc_set", g_fc_set, 1);
    rb_define_singleton_method(m, "fc_addrs", g_fc_addrs, 0);
    rb_define_singleton_method(m, "fp_int", g_fp_int, 3);
    rb_define_singleton_method(m, "fp_void", g_fp_void, 1);
    rb_define_singleton_method(m, "fp_gvar", g_fp_gvar, 1);
    rb_define_singleton_method(m, "yield_twice", g_yield_twice, 0);
}
