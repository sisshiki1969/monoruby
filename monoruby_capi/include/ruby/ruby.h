/*
 * ruby/ruby.h — monoruby's CRuby-compatible C API.
 *
 * A C extension written for CRuby builds against this header instead of
 * CRuby's and links `monoruby_capi/src/capi.c` (the layer that implements
 * the `rb_*` functions over monoruby's extension ABI, monoruby_ext.h).
 * The result loads with a plain `require` from $LOAD_PATH.
 *
 * This is *API* compatibility, not ABI compatibility: a library
 * compiled against CRuby's headers cannot be loaded and has to be
 * rebuilt. The object layout macros (RSTRING_PTR, RARRAY_LEN, ...) are
 * functions here. What is not provided yet is listed in doc/c_api.md;
 * using it is a compile or link error, never a silent misbehaviour.
 *
 * A VALUE has CRuby's bit layout (64-bit, flonum): Qfalse is 0, Qnil
 * 0x04, Qtrue 0x14, Qundef 0x24, a Fixnum is `n << 1 | 1`, a flonum has
 * its low two bits `10`, a static Symbol is `id << 8 | 0x0c`, and
 * anything else is a pointer. Code that tests `if (v)` for Qfalse, keeps
 * Qnil/Qfalse apart with `v & ~Qnil`, or reads `SYM2ID` by shifting
 * therefore behaves as on CRuby. The layer (capi.c) converts to and from
 * the interpreter's own encoding at every call across the ABI; nothing
 * in an extension sees the interpreter's bits.
 *
 * Differences an extension can observe:
 *   - Every VALUE the extension receives during a method call stays
 *     alive until that call returns (the collector is precise, so this
 *     stands in for CRuby's conservative stack scan). A VALUE kept in a
 *     C global beyond the call needs rb_gc_register_address /
 *     rb_global_variable / rb_gc_register_mark_object, as in CRuby.
 *   - rb_raise and friends longjmp, as in CRuby, but only across the
 *     extension's own C frames: the layer catches the jump where Ruby
 *     called the extension and hands the exception back to the
 *     interpreter.
 */
#ifndef MONORUBY_CAPI_RUBY_RUBY_H
#define MONORUBY_CAPI_RUBY_RUBY_H 1

/* As CRuby's ruby/internal/config.h: ruby/config.h (whose feature-test
 * macros have to precede every system header) and then the header mkmf's
 * `create_header` writes (and names with -DRUBY_EXTCONF_H) come before
 * everything else, so their HAVE_* answers are in force for an extension
 * that does not include them itself. */
#include "ruby/config.h"
#ifdef RUBY_EXTCONF_H
#include RUBY_EXTCONF_H
#endif

#include <limits.h>
#include <stdarg.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
/* CRuby's ruby.h brings in <stdio.h> and <inttypes.h>; extension sources
 * and mkmf's own conftests (which call printf without including it) rely
 * on that. */
#include <stdio.h>
#include <inttypes.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <time.h>
#include <unistd.h>
#include <errno.h>
#include <fcntl.h>
#include <sys/time.h>
#include <sys/select.h>
/* glibc's <pthread.h> pulls <signal.h> in and macOS's does not; ext/socket's
 * raddrinfo.c calls sigemptyset() relying on the former. */
#include <signal.h>
#if defined(__GNUC__) || defined(__clang__)
/* CRuby's ruby.h makes alloca() available (ruby/internal/memory.h). */
#include <alloca.h>
#endif

#include "ruby/version.h"

#ifdef __cplusplus
extern "C" {
#endif

#define MONORUBY_CAPI 1
/* ruby/defines.h: "this compilation unit includes Ruby's C API". The
 * digest library's sha2.h keys its symbol renaming and integer types on
 * it. */
#ifndef RUBY
#define RUBY 1
#endif

#include "ruby/assert.h"

/* ---- VALUE and ID ----------------------------------------------------- */

typedef uintptr_t VALUE;
typedef uintptr_t ID;
typedef intptr_t SIGNED_VALUE;
typedef uintptr_t st_data_t;
#define ST_DATA_T_DEFINED

/* ruby/defines.h's stringification helpers. */
#define STRINGIZE(expr) STRINGIZE0(expr)
#define STRINGIZE0(expr) #expr
typedef st_data_t st_index_t;
#define MONORUBY_CAPI_ST_INDEX_T_DEFINED

#define PRI_VALUE_PREFIX "l"
#define RUBY_PRI_VALUE_MARK "\v"
#define PRIdVALUE PRI_VALUE_PREFIX "d"
#define PRIiVALUE PRI_VALUE_PREFIX "i"
#define PRIuVALUE PRI_VALUE_PREFIX "u"
#define PRIxVALUE PRI_VALUE_PREFIX "x"
#define PRIsVALUE PRI_VALUE_PREFIX "i" RUBY_PRI_VALUE_MARK

/* The other printf prefixes of ruby/defines.h and the decimal-width
 * helpers, for the LP64 targets monoruby builds on. */
#define LONG_LONG long long
#define PRI_INT_PREFIX ""
#define PRI_LONG_PREFIX "l"
#define PRI_SHORT_PREFIX "h"
#define PRIdSIZE PRI_SIZE_PREFIX "d"
#define PRIiSIZE PRI_SIZE_PREFIX "i"
#define PRIoSIZE PRI_SIZE_PREFIX "o"
#define PRIuSIZE PRI_SIZE_PREFIX "u"
#define PRIxSIZE PRI_SIZE_PREFIX "x"
#define PRIXSIZE PRI_SIZE_PREFIX "X"
/* CRuby 4.1's type for the length of a String or an Array. It is `long` on
 * every platform but 64-bit mswin, so an extension written for 4.1 and one
 * written for 4.0 see the same functions. HAVE_RB_LEN_T is how CRuby says
 * that the type is there. */
typedef long rb_len_t;
typedef unsigned long rb_ulen_t;
#define HAVE_RB_LEN_T 1
#define SIZEOF_RB_LEN_T SIZEOF_LONG
#define RB_LEN_MAX LONG_MAX
#define RB_LEN_MIN LONG_MIN
#define RB_ULEN_MAX ULONG_MAX
#define PRI_LEN_PREFIX "l"
#define PRIdLEN PRI_LEN_PREFIX "d"
#define PRIiLEN PRI_LEN_PREFIX "i"
#define PRIoLEN PRI_LEN_PREFIX "o"
#define PRIuLEN PRI_LEN_PREFIX "u"
#define PRIxLEN PRI_LEN_PREFIX "x"
#define PRIXLEN PRI_LEN_PREFIX "X"
#define PRIdPTRDIFF PRI_PTRDIFF_PREFIX "d"
#define PRIiPTRDIFF PRI_PTRDIFF_PREFIX "i"
#define PRIuPTRDIFF PRI_PTRDIFF_PREFIX "u"
#define PRIxPTRDIFF PRI_PTRDIFF_PREFIX "x"
#define DECIMAL_SIZE_OF_BITS(n) (((n) * 3010 + 9998) / 9999)
#define DECIMAL_SIZE_OF_BYTES(n) DECIMAL_SIZE_OF_BITS((n) * CHAR_BIT)
#define DECIMAL_SIZE_OF(expr) DECIMAL_SIZE_OF_BYTES(sizeof(expr))
/* The length of a string literal, at compile time. */
#define rb_strlen_lit(str) ((sizeof(str "") / sizeof(str ""[0])) - 1)

/* CRuby's special constants (USE_FLONUM, 64-bit). */
#define RUBY_Qfalse ((VALUE)0x00)
#define RUBY_Qtrue ((VALUE)0x14)
#define RUBY_Qnil ((VALUE)0x04)
#define RUBY_Qundef ((VALUE)0x24)
#define Qfalse RUBY_Qfalse
#define Qtrue RUBY_Qtrue
#define Qnil RUBY_Qnil
#define Qundef RUBY_Qundef

#define RUBY_FIXNUM_FLAG 0x01
#define FIXNUM_FLAG RUBY_FIXNUM_FLAG
#define RUBY_FLONUM_MASK 0x03
#define RUBY_FLONUM_FLAG 0x02
#define RUBY_SYMBOL_FLAG 0x0c
#define RUBY_IMMEDIATE_MASK 0x07
#define RUBY_SPECIAL_SHIFT 8

#define RB_TEST(v) (((VALUE)(v) & (VALUE)~RUBY_Qnil) != 0)
#define RTEST(v) RB_TEST(v)
#define RB_NIL_P(v) ((VALUE)(v) == Qnil)
#define NIL_P(v) RB_NIL_P(v)
#define RB_UNDEF_P(v) ((VALUE)(v) == Qundef)
#define UNDEF_P(v) RB_UNDEF_P(v)
#define RB_NIL_OR_UNDEF_P(v) (NIL_P(v) || UNDEF_P(v))

#define RB_FIXNUM_P(v) ((((SIGNED_VALUE)(v)) & RUBY_FIXNUM_FLAG) != 0)
#define FIXNUM_P(v) RB_FIXNUM_P(v)
#define RB_FLONUM_P(v) ((((VALUE)(v)) & RUBY_FLONUM_MASK) == RUBY_FLONUM_FLAG)
#define FLONUM_P(v) RB_FLONUM_P(v)
#define RB_STATIC_SYM_P(v) ((((VALUE)(v)) & 0xff) == RUBY_SYMBOL_FLAG)
#define STATIC_SYM_P(v) RB_STATIC_SYM_P(v)
#define RB_DYNAMIC_SYM_P(v) 0
#define DYNAMIC_SYM_P(v) 0
#define RB_SYMBOL_P(v) RB_STATIC_SYM_P(v)
#define SYMBOL_P(v) RB_SYMBOL_P(v)
/* CRuby's IMMEDIATE_P: true for nil (0x04), false for false (0). */
#define RB_IMMEDIATE_P(v) ((((VALUE)(v)) & RUBY_IMMEDIATE_MASK) != 0)
#define IMMEDIATE_P(v) RB_IMMEDIATE_P(v)
/* Not a pointer to an object: an immediate (nil and Qundef included) or false. */
#define RB_SPECIAL_CONST_P(v) (RB_IMMEDIATE_P(v) || !RB_TEST(v))
#define SPECIAL_CONST_P(v) RB_SPECIAL_CONST_P(v)
static inline VALUE
rb_special_const_p(VALUE obj)
{
    return RB_SPECIAL_CONST_P(obj) ? RUBY_Qtrue : RUBY_Qfalse;
}

#define RUBY_FIXNUM_MAX (LONG_MAX >> 1)
#define RUBY_FIXNUM_MIN (LONG_MIN >> 1)
#define FIXNUM_MAX RUBY_FIXNUM_MAX
#define FIXNUM_MIN RUBY_FIXNUM_MIN
#define RB_POSFIXABLE(f) ((f) < FIXNUM_MAX + 1)
#define RB_NEGFIXABLE(f) ((f) >= FIXNUM_MIN)
#define RB_FIXABLE(f) (RB_POSFIXABLE(f) && RB_NEGFIXABLE(f))
#define POSFIXABLE(f) RB_POSFIXABLE(f)
#define NEGFIXABLE(f) RB_NEGFIXABLE(f)
#define FIXABLE(f) RB_FIXABLE(f)

#define RB_INT2FIX(i) ((VALUE)((((VALUE)(long)(i)) << 1) | RUBY_FIXNUM_FLAG))
#define INT2FIX(i) RB_INT2FIX(i)
#define LONG2FIX(i) RB_INT2FIX(i)
/* An st_index_t (a hash) as a Fixnum: the value is truncated to Fixnum
 * range, as CRuby's does. */
#define RB_ST2FIX(h) RB_INT2FIX((long)(((h) << 1) >> 1))
#define ST2FIX(h) RB_ST2FIX(h)
#define rb_fix_new(i) RB_INT2FIX(i)
#define RB_FIX2LONG(x) ((long)(((SIGNED_VALUE)(x)) >> 1))
#define FIX2LONG(x) RB_FIX2LONG(x)
#define FIX2ULONG(x) ((unsigned long)RB_FIX2LONG(x))

#define RB_ID2SYM(id) ((VALUE)((((VALUE)(id)) << RUBY_SPECIAL_SHIFT) | RUBY_SYMBOL_FLAG))
#define RB_SYM2ID(s) ((ID)(((VALUE)(s)) >> RUBY_SPECIAL_SHIFT))
#define ID2SYM(id) RB_ID2SYM(id)
#define SYM2ID(s) RB_SYM2ID(s)

/* ---- types ------------------------------------------------------------ */

enum ruby_value_type {
    RUBY_T_NONE = 0x00,
    RUBY_T_OBJECT = 0x01,
    RUBY_T_CLASS = 0x02,
    RUBY_T_MODULE = 0x03,
    RUBY_T_FLOAT = 0x04,
    RUBY_T_STRING = 0x05,
    RUBY_T_REGEXP = 0x06,
    RUBY_T_ARRAY = 0x07,
    RUBY_T_HASH = 0x08,
    RUBY_T_STRUCT = 0x09,
    RUBY_T_BIGNUM = 0x0a,
    RUBY_T_FILE = 0x0b,
    RUBY_T_DATA = 0x0c,
    RUBY_T_MATCH = 0x0d,
    RUBY_T_COMPLEX = 0x0e,
    RUBY_T_RATIONAL = 0x0f,
    RUBY_T_NIL = 0x11,
    RUBY_T_TRUE = 0x12,
    RUBY_T_FALSE = 0x13,
    RUBY_T_SYMBOL = 0x14,
    RUBY_T_FIXNUM = 0x15,
    RUBY_T_UNDEF = 0x16,
    RUBY_T_IMEMO = 0x1a,
    RUBY_T_NODE = 0x1b,
    RUBY_T_ICLASS = 0x1c,
    RUBY_T_ZOMBIE = 0x1d,
    RUBY_T_MOVED = 0x1e,
    RUBY_T_MASK = 0x1f
};

#define T_NONE RUBY_T_NONE
#define T_OBJECT RUBY_T_OBJECT
#define T_CLASS RUBY_T_CLASS
#define T_MODULE RUBY_T_MODULE
#define T_FLOAT RUBY_T_FLOAT
#define T_STRING RUBY_T_STRING
#define T_REGEXP RUBY_T_REGEXP
#define T_ARRAY RUBY_T_ARRAY
#define T_HASH RUBY_T_HASH
#define T_STRUCT RUBY_T_STRUCT
#define T_BIGNUM RUBY_T_BIGNUM
#define T_FILE RUBY_T_FILE
#define T_DATA RUBY_T_DATA
#define T_MATCH RUBY_T_MATCH
#define T_COMPLEX RUBY_T_COMPLEX
#define T_RATIONAL RUBY_T_RATIONAL
#define T_NIL RUBY_T_NIL
#define T_TRUE RUBY_T_TRUE
#define T_FALSE RUBY_T_FALSE
#define T_SYMBOL RUBY_T_SYMBOL
#define T_FIXNUM RUBY_T_FIXNUM
#define T_UNDEF RUBY_T_UNDEF
#define T_MASK RUBY_T_MASK

/* The cell header's kind byte (rvalue.rs `Metadata::ty`, an `ObjTy`). */
#define RB_MONORUBY_CELL_TYPE_OFFSET 2
#define RB_MONORUBY_CELL_BIGNUM 4
#define RB_MONORUBY_CELL_FLOAT 5
#define RB_MONORUBY_CELL_STRING 6
#define RB_MONORUBY_CELL_ARRAY 8
#define RB_MONORUBY_CELL_PROC 11
#define RB_MONORUBY_CELL_HASH 12
#define RB_MONORUBY_CELL_REGEXP 13
#define RB_MONORUBY_CELL_MATCH 22

/* The type of a heap object (a VALUE that is not SPECIAL_CONST_P). */
int rb_monoruby_heap_type(VALUE obj);

static inline enum ruby_value_type
rb_type(VALUE obj)
{
    if (obj == Qnil) return RUBY_T_NIL;
    if (obj == Qtrue) return RUBY_T_TRUE;
    if (obj == Qfalse) return RUBY_T_FALSE;
    if (obj == Qundef) return RUBY_T_UNDEF;
    if (RB_FIXNUM_P(obj)) return RUBY_T_FIXNUM;
    if (RB_FLONUM_P(obj)) return RUBY_T_FLOAT;
    if (RB_STATIC_SYM_P(obj)) return RUBY_T_SYMBOL;
    /* A heap VALUE is the interpreter's own cell pointer, and the cell's
     * kind is the byte at RB_MONORUBY_CELL_TYPE_OFFSET (the JIT reads it
     * the same way; ext.rs asserts the numbers). The kinds that map one
     * to one are read here; the rest ask the interpreter. */
    switch (((const unsigned char *)obj)[RB_MONORUBY_CELL_TYPE_OFFSET]) {
    case RB_MONORUBY_CELL_STRING: return RUBY_T_STRING;
    case RB_MONORUBY_CELL_ARRAY: return RUBY_T_ARRAY;
    case RB_MONORUBY_CELL_HASH: return RUBY_T_HASH;
    case RB_MONORUBY_CELL_FLOAT: return RUBY_T_FLOAT;
    case RB_MONORUBY_CELL_BIGNUM: return RUBY_T_BIGNUM;
    case RB_MONORUBY_CELL_REGEXP: return RUBY_T_REGEXP;
    case RB_MONORUBY_CELL_MATCH: return RUBY_T_MATCH;
    }
    return (enum ruby_value_type)rb_monoruby_heap_type(obj);
}

#define TYPE(x) ((int)rb_type((VALUE)(x)))
#define RB_TYPE_P(obj, t) (rb_type((VALUE)(obj)) == (t))
#define BUILTIN_TYPE(x) TYPE(x)
#define RB_BUILTIN_TYPE(x) TYPE(x)
#define RB_FLOAT_TYPE_P(obj) (RB_FLONUM_P(obj) || RB_TYPE_P(obj, T_FLOAT))
#define RB_INTEGER_TYPE_P(obj) (RB_FIXNUM_P(obj) || RB_TYPE_P(obj, T_BIGNUM))
#define RUBY_INTEGER_UNIFICATION 1
#define RB_BIGNUM_TYPE_P(obj) RB_TYPE_P(obj, T_BIGNUM)
#define rb_type_p RB_TYPE_P
#define RB_SYMBOL_TYPE_P(obj) RB_SYMBOL_P(obj)

void rb_check_type(VALUE v, int t);
#define Check_Type(v, t) rb_check_type((VALUE)(v), (t))

/* ---- memory ----------------------------------------------------------- */

void *ruby_xmalloc(size_t size);
void *ruby_xmalloc2(size_t n, size_t size);
void *ruby_xcalloc(size_t n, size_t size);
void *ruby_xrealloc(void *ptr, size_t size);
void *ruby_xrealloc2(void *ptr, size_t n, size_t size);
void ruby_xfree(void *ptr);
/* ArgumentError: `x * y` / `x + y` bytes would overflow. */
NORETURN(void ruby_malloc_size_overflow(size_t x, size_t y));
NORETURN(void ruby_malloc_add_size_overflow(size_t x, size_t y));
#define xmalloc ruby_xmalloc
#define xmalloc2 ruby_xmalloc2
#define xcalloc ruby_xcalloc
#define xrealloc ruby_xrealloc
#define xrealloc2 ruby_xrealloc2
#define xfree ruby_xfree

#define RB_ALLOC_N(type, n) ((type *)ruby_xmalloc2((n), sizeof(type)))
#define RB_ALLOC(type) ((type *)ruby_xmalloc(sizeof(type)))
#define RB_ZALLOC_N(type, n) ((type *)ruby_xcalloc((n), sizeof(type)))
#define RB_ZALLOC(type) (RB_ZALLOC_N(type, 1))
#define RB_REALLOC_N(var, type, n) ((var) = (type *)ruby_xrealloc2((void *)(var), (n), sizeof(type)))
#define ALLOC_N(type, n) RB_ALLOC_N(type, n)
#define ALLOC(type) RB_ALLOC(type)
#define ZALLOC_N(type, n) RB_ZALLOC_N(type, n)
#define ZALLOC(type) RB_ZALLOC(type)
#define REALLOC_N(var, type, n) RB_REALLOC_N(var, type, n)
#define ALLOCA_N(type, n) ((type *)__builtin_alloca(sizeof(type) * (n)))
#define MEMZERO(p, type, n) memset((p), 0, sizeof(type) * (size_t)(n))
#define MEMCPY(p1, p2, type, n) memcpy((p1), (p2), sizeof(type) * (size_t)(n))
#define MEMMOVE(p1, p2, type, n) memmove((p1), (p2), sizeof(type) * (size_t)(n))
#define MEMCMP(p1, p2, type, n) memcmp((p1), (p2), sizeof(type) * (size_t)(n))
NORETURN(void rb_memerror(void));

/* ---- GC --------------------------------------------------------------- */

void rb_gc_register_address(VALUE *addr);
void rb_gc_unregister_address(VALUE *addr);
void rb_global_variable(VALUE *addr);
void rb_gc_register_mark_object(VALUE obj);
void rb_gc_mark(VALUE obj);
void rb_gc_mark_maybe(VALUE obj);
void rb_gc_mark_movable(VALUE obj);
VALUE rb_gc_location(VALUE obj);
void rb_gc(void);
VALUE rb_gc_start(void);
VALUE rb_gc_enable(void);
VALUE rb_gc_disable(void);
void rb_gc_writebarrier(VALUE a, VALUE b);
void rb_gc_writebarrier_unprotect(VALUE obj);
/* No generational collector: writes need no barrier. */
#define RB_OBJ_WRITE(a, slot, b) (*(slot) = (b))
#define RB_OBJ_WRITTEN(a, oldv, b) ((void)0)
#define RB_GC_GUARD(v) (*(volatile VALUE *)&(v))

/* ---- classes and methods ---------------------------------------------- */

#ifdef __cplusplus
#define ANYARGS ...
#else
#define ANYARGS
#endif
#define RUBY_METHOD_FUNC(func) ((VALUE (*)(ANYARGS))(func))
/* CRuby's K&R-to-ANSI transition macros (ruby/backward/2/stdarg.h);
 * strscan still writes its prototypes with `_((args))`. */
#ifndef _
#define _(args) args
#endif
#ifndef __
#define __(args) args
#endif
typedef VALUE (*rb_alloc_func_t)(VALUE klass);

VALUE rb_define_class(const char *name, VALUE super);
VALUE rb_define_class_under(VALUE outer, const char *name, VALUE super);
VALUE rb_define_module(const char *name);
VALUE rb_define_module_under(VALUE outer, const char *name);
void rb_define_method(VALUE klass, const char *name, VALUE (*func)(ANYARGS), int argc);
void rb_define_private_method(VALUE klass, const char *name, VALUE (*func)(ANYARGS), int argc);
void rb_define_protected_method(VALUE klass, const char *name, VALUE (*func)(ANYARGS), int argc);
void rb_define_singleton_method(VALUE obj, const char *name, VALUE (*func)(ANYARGS), int argc);
void rb_define_module_function(VALUE mod, const char *name, VALUE (*func)(ANYARGS), int argc);
void rb_define_global_function(const char *name, VALUE (*func)(ANYARGS), int argc);
void rb_define_method_id(VALUE klass, ID mid, VALUE (*func)(ANYARGS), int argc);
/* Accept any function pointer, as CRuby's own macros do. */
#define rb_define_method(klass, name, func, argc) \
    rb_define_method((klass), (name), RUBY_METHOD_FUNC(func), (argc))
#define rb_define_private_method(klass, name, func, argc) \
    rb_define_private_method((klass), (name), RUBY_METHOD_FUNC(func), (argc))
#define rb_define_protected_method(klass, name, func, argc) \
    rb_define_protected_method((klass), (name), RUBY_METHOD_FUNC(func), (argc))
#define rb_define_singleton_method(obj, name, func, argc) \
    rb_define_singleton_method((obj), (name), RUBY_METHOD_FUNC(func), (argc))
#define rb_define_module_function(mod, name, func, argc) \
    rb_define_module_function((mod), (name), RUBY_METHOD_FUNC(func), (argc))
#define rb_define_global_function(name, func, argc) \
    rb_define_global_function((name), RUBY_METHOD_FUNC(func), (argc))
#define rb_define_method_id(klass, mid, func, argc) \
    rb_define_method_id((klass), (mid), RUBY_METHOD_FUNC(func), (argc))

void rb_define_alias(VALUE klass, const char *name1, const char *name2);
void rb_alias(VALUE klass, ID name1, ID name2);
void rb_undef_method(VALUE klass, const char *name);
void rb_undef(VALUE klass, ID id);
void rb_define_attr(VALUE klass, const char *name, int read, int write);
void rb_define_const(VALUE klass, const char *name, VALUE val);
void rb_define_global_const(const char *name, VALUE val);
VALUE rb_const_get(VALUE klass, ID id);
VALUE rb_const_get_at(VALUE klass, ID id);
int rb_const_defined(VALUE klass, ID id);
int rb_const_defined_at(VALUE klass, ID id);
void rb_deprecate_constant(VALUE mod, const char *name);
void rb_const_set(VALUE klass, ID id, VALUE val);
VALUE rb_path2class(const char *path);
VALUE rb_path_to_class(VALUE path);
void rb_include_module(VALUE klass, VALUE module);
void rb_extend_object(VALUE obj, VALUE module);
void rb_prepend_module(VALUE klass, VALUE module);
VALUE rb_class_new_instance(int argc, const VALUE *argv, VALUE klass);
VALUE rb_obj_alloc(VALUE klass);
VALUE rb_class_name(VALUE klass);
VALUE rb_class_path(VALUE klass);
VALUE rb_mod_name(VALUE mod);
const char *rb_class2name(VALUE klass);
const char *rb_obj_classname(VALUE obj);
VALUE rb_class_superclass(VALUE klass);
VALUE rb_class_real(VALUE klass);
VALUE rb_singleton_class(VALUE obj);
VALUE rb_obj_class(VALUE obj);
VALUE rb_class_of(VALUE obj);
#define CLASS_OF(v) rb_class_of((VALUE)(v))
#define RBASIC_CLASS(v) rb_class_of((VALUE)(v))
VALUE rb_obj_is_kind_of(VALUE obj, VALUE klass);
VALUE rb_obj_is_instance_of(VALUE obj, VALUE klass);
VALUE rb_class_inherited_p(VALUE mod, VALUE arg);
int rb_respond_to(VALUE obj, ID id);
int rb_obj_respond_to(VALUE obj, ID id, int priv);
VALUE rb_define_class_id(ID id, VALUE super);
VALUE rb_define_class_id_under(VALUE outer, ID id, VALUE super);
VALUE rb_define_module_id(ID id);
VALUE rb_define_module_id_under(VALUE outer, ID id);
VALUE rb_class_get_superclass(VALUE klass);
VALUE rb_class_attached_object(VALUE klass);
VALUE rb_class_subclasses(VALUE klass);
VALUE rb_class_path_cached(VALUE mod);
VALUE rb_class_instance_methods(int argc, const VALUE *argv, VALUE mod);
VALUE rb_class_public_instance_methods(int argc, const VALUE *argv, VALUE mod);
VALUE rb_class_protected_instance_methods(int argc, const VALUE *argv, VALUE mod);
VALUE rb_class_private_instance_methods(int argc, const VALUE *argv, VALUE mod);
VALUE rb_obj_singleton_methods(int argc, const VALUE *argv, VALUE obj);
VALUE rb_mod_ancestors(VALUE mod);
VALUE rb_mod_include_p(VALUE child, VALUE parent);
VALUE rb_mod_included_modules(VALUE mod);
VALUE rb_mod_constants(int argc, const VALUE *argv, VALUE mod);
VALUE rb_mod_class_variables(int argc, const VALUE *argv, VALUE mod);
VALUE rb_mod_remove_const(VALUE space, VALUE name);
VALUE rb_const_remove(VALUE space, ID name);
VALUE rb_mod_remove_cvar(VALUE mod, VALUE name);
VALUE rb_const_get_from(VALUE space, ID name);
int rb_const_defined_from(VALUE space, ID name);
VALUE rb_obj_remove_instance_variable(VALUE obj, VALUE name);
void rb_free_generic_ivar(VALUE obj);
int rb_method_boundp(VALUE klass, ID id, int ex);
VALUE rb_obj_method(VALUE recv, VALUE mid);
int rb_obj_method_arity(VALUE obj, ID mid);
int rb_mod_method_arity(VALUE mod, ID mid);

/* ---- objects ---------------------------------------------------------- */

VALUE rb_obj_freeze(VALUE obj);
VALUE rb_obj_frozen_p(VALUE obj);
void rb_check_frozen(VALUE obj);
VALUE rb_obj_init_copy(VALUE obj, VALUE orig);
#define OBJ_INIT_COPY(obj, orig) ((obj) != (orig) && (rb_obj_init_copy((obj), (orig)), 1))
#define rb_check_frozen_inline(obj) rb_check_frozen(obj)
#define OBJ_FROZEN(obj) RTEST(rb_obj_frozen_p((VALUE)(obj)))
#define RB_OBJ_FROZEN(obj) OBJ_FROZEN(obj)
#define OBJ_FREEZE(obj) ((void)rb_obj_freeze((VALUE)(obj)))
#define RB_OBJ_FREEZE(obj) OBJ_FREEZE(obj)

/* Object flags (rb_monoruby_rbasic in capi.c). monoruby keeps no CRuby
 * flag word: on a Data / TypedData object, RBASIC(obj)->flags holds the
 * FL_USER* bits the extension itself set; on any other object it is a
 * read-only scratch copy. FL_FREEZE reads (and FL_SET writes) the frozen
 * state everywhere; every other bit of a non-Data object reads as 0. */
#define RUBY_FL_FREEZE ((VALUE)1 << 11)
#define RUBY_FL_USHIFT 12
#define RUBY_FL_USER_N(n) ((VALUE)1 << (RUBY_FL_USHIFT + (n)))
#define RUBY_FL_USER0 RUBY_FL_USER_N(0)
#define RUBY_FL_USER1 RUBY_FL_USER_N(1)
#define RUBY_FL_USER2 RUBY_FL_USER_N(2)
#define RUBY_FL_USER3 RUBY_FL_USER_N(3)
#define RUBY_FL_USER4 RUBY_FL_USER_N(4)
#define RUBY_FL_USER5 RUBY_FL_USER_N(5)
#define RUBY_FL_USER6 RUBY_FL_USER_N(6)
#define RUBY_FL_USER7 RUBY_FL_USER_N(7)
#define RUBY_FL_USER8 RUBY_FL_USER_N(8)
#define RUBY_FL_USER9 RUBY_FL_USER_N(9)
#define RUBY_FL_USER10 RUBY_FL_USER_N(10)
#define RUBY_FL_USER11 RUBY_FL_USER_N(11)
#define RUBY_FL_USER12 RUBY_FL_USER_N(12)
#define RUBY_FL_USER13 RUBY_FL_USER_N(13)
#define RUBY_FL_USER14 RUBY_FL_USER_N(14)
#define RUBY_FL_USER15 RUBY_FL_USER_N(15)
#define RUBY_FL_USER16 RUBY_FL_USER_N(16)
#define RUBY_FL_USER17 RUBY_FL_USER_N(17)
#define RUBY_FL_USER18 RUBY_FL_USER_N(18)
#define RUBY_FL_USER19 RUBY_FL_USER_N(19)
#define FL_FREEZE RUBY_FL_FREEZE
#define FL_USHIFT RUBY_FL_USHIFT
#define FL_USER0 RUBY_FL_USER0
#define FL_USER1 RUBY_FL_USER1
#define FL_USER2 RUBY_FL_USER2
#define FL_USER3 RUBY_FL_USER3
#define FL_USER4 RUBY_FL_USER4
#define FL_USER5 RUBY_FL_USER5
#define FL_USER6 RUBY_FL_USER6
#define FL_USER7 RUBY_FL_USER7
#define FL_USER8 RUBY_FL_USER8
#define FL_USER9 RUBY_FL_USER9
#define FL_USER10 RUBY_FL_USER10
#define FL_USER11 RUBY_FL_USER11
#define FL_USER12 RUBY_FL_USER12
#define FL_USER13 RUBY_FL_USER13
#define FL_USER14 RUBY_FL_USER14
#define FL_USER15 RUBY_FL_USER15
#define FL_USER16 RUBY_FL_USER16
#define FL_USER17 RUBY_FL_USER17
#define FL_USER18 RUBY_FL_USER18
#define FL_USER19 RUBY_FL_USER19
struct RBasic {
    VALUE flags;
    VALUE klass;
};
struct RBasic *rb_monoruby_rbasic(VALUE obj);
VALUE rb_monoruby_fl_test(VALUE obj, VALUE flags);
void rb_monoruby_fl_set(VALUE obj, VALUE flags);
void rb_monoruby_fl_unset(VALUE obj, VALUE flags);
#define RBASIC(obj) (rb_monoruby_rbasic((VALUE)(obj)))
#define RB_FL_ABLE(x) (!RB_SPECIAL_CONST_P(x))
#define FL_ABLE(x) RB_FL_ABLE(x)
#define RB_FL_TEST(x, f) rb_monoruby_fl_test((VALUE)(x), (VALUE)(f))
#define RB_FL_TEST_RAW(x, f) RB_FL_TEST(x, f)
#define RB_FL_ANY(x, f) (RB_FL_TEST(x, f) != 0)
#define RB_FL_ANY_RAW(x, f) RB_FL_ANY(x, f)
#define RB_FL_ALL(x, f) (RB_FL_TEST(x, f) == (VALUE)(f))
#define RB_FL_ALL_RAW(x, f) RB_FL_ALL(x, f)
#define RB_FL_SET(x, f) rb_monoruby_fl_set((VALUE)(x), (VALUE)(f))
#define RB_FL_SET_RAW(x, f) RB_FL_SET(x, f)
#define RB_FL_UNSET(x, f) rb_monoruby_fl_unset((VALUE)(x), (VALUE)(f))
#define RB_FL_UNSET_RAW(x, f) RB_FL_UNSET(x, f)
#define FL_TEST(x, f) RB_FL_TEST(x, f)
#define FL_TEST_RAW(x, f) RB_FL_TEST_RAW(x, f)
#define FL_ANY(x, f) RB_FL_ANY(x, f)
#define FL_ANY_RAW(x, f) RB_FL_ANY_RAW(x, f)
#define FL_ALL(x, f) RB_FL_ALL(x, f)
#define FL_ALL_RAW(x, f) RB_FL_ALL_RAW(x, f)
#define FL_SET(x, f) RB_FL_SET(x, f)
#define FL_SET_RAW(x, f) RB_FL_SET_RAW(x, f)
#define FL_UNSET(x, f) RB_FL_UNSET(x, f)
#define FL_UNSET_RAW(x, f) RB_FL_UNSET_RAW(x, f)
#define OBJ_FROZEN_RAW(x) OBJ_FROZEN(x)

VALUE rb_obj_dup(VALUE obj);
VALUE rb_obj_clone(VALUE obj);
VALUE rb_obj_id(VALUE obj);
VALUE rb_obj_hide(VALUE obj);
VALUE rb_obj_reveal(VALUE obj, VALUE klass);
VALUE rb_equal(VALUE a, VALUE b);
int rb_eql(VALUE a, VALUE b);
VALUE rb_hash(VALUE obj);
VALUE rb_inspect(VALUE obj);
VALUE rb_obj_as_string(VALUE obj);
VALUE rb_any_to_s(VALUE obj);
void rb_p(VALUE obj);
VALUE rb_eval_string(const char *str);
VALUE rb_eval_string_protect(const char *str, int *state);
VALUE rb_require(const char *feature);
VALUE rb_f_require(VALUE self, VALUE feature);
VALUE rb_obj_instance_variables(VALUE obj);
/* argc == 0 is the block form, with the running C method's block. */
VALUE rb_obj_instance_eval(int argc, const VALUE *argv, VALUE self);
VALUE rb_obj_instance_exec(int argc, const VALUE *argv, VALUE self);
VALUE rb_mod_module_eval(int argc, const VALUE *argv, VALUE mod);
VALUE rb_mod_module_exec(int argc, const VALUE *argv, VALUE mod);
VALUE rb_ivar_get(VALUE obj, ID id);
VALUE rb_ivar_set(VALUE obj, ID id, VALUE val);
VALUE rb_ivar_defined(VALUE obj, ID id);
VALUE rb_iv_get(VALUE obj, const char *name);
VALUE rb_iv_set(VALUE obj, const char *name, VALUE val);
VALUE rb_attr_get(VALUE obj, ID id);
void rb_attr(VALUE klass, ID name, int need_reader, int need_writer, int honour_visibility);
VALUE rb_cvar_get(VALUE klass, ID id);
void rb_cvar_set(VALUE klass, ID id, VALUE val);
VALUE rb_cvar_defined(VALUE klass, ID id);
void rb_define_class_variable(VALUE klass, const char *name, VALUE val);
VALUE rb_f_global_variables(void);
VALUE rb_cv_get(VALUE klass, const char *name);
void rb_cv_set(VALUE klass, const char *name, VALUE val);
VALUE rb_gv_get(const char *name);
VALUE rb_gv_set(const char *name, VALUE val);
/* Global variables backed by C: the getter and setter get the ID and the
 * `var` given at definition (CRuby's ruby/internal/variable.h). */
typedef VALUE rb_gvar_getter_t(ID id, VALUE *data);
typedef void rb_gvar_setter_t(VALUE val, ID id, VALUE *data);
typedef void rb_gvar_marker_t(VALUE *var);
rb_gvar_getter_t rb_gvar_undef_getter;
rb_gvar_setter_t rb_gvar_undef_setter;
rb_gvar_marker_t rb_gvar_undef_marker;
rb_gvar_getter_t rb_gvar_val_getter;
rb_gvar_setter_t rb_gvar_val_setter;
rb_gvar_marker_t rb_gvar_val_marker;
rb_gvar_getter_t rb_gvar_var_getter;
rb_gvar_setter_t rb_gvar_var_setter;
rb_gvar_marker_t rb_gvar_var_marker;
NORETURN(rb_gvar_setter_t rb_gvar_readonly_setter);
void rb_define_variable(const char *name, VALUE *var);
void rb_define_virtual_variable(const char *name, rb_gvar_getter_t *getter, rb_gvar_setter_t *setter);
void rb_define_hooked_variable(const char *name, VALUE *var, rb_gvar_getter_t *getter, rb_gvar_setter_t *setter);
void rb_define_readonly_variable(const char *name, const VALUE *var);
VALUE rb_Integer(VALUE v);
VALUE rb_Float(VALUE v);
VALUE rb_String(VALUE v);
/* Kernel#Complex / Kernel#Rational and the constructors; in CRuby the
 * numbered forms are macros over the two-argument ones. */
VALUE rb_Complex(VALUE real, VALUE imag);
VALUE rb_complex_new(VALUE real, VALUE imag);
VALUE rb_Rational(VALUE num, VALUE den);
VALUE rb_rational_new(VALUE num, VALUE den);
#define rb_Complex1(x) rb_Complex((x), INT2FIX(0))
#define rb_Complex2(x, y) rb_Complex((x), (y))
#define rb_complex_new1(x) rb_complex_new((x), INT2FIX(0))
#define rb_complex_new2(x, y) rb_complex_new((x), (y))
#define rb_Rational1(x) rb_Rational((x), INT2FIX(1))
#define rb_Rational2(x, y) rb_Rational((x), (y))
#define rb_rational_new1(x) rb_rational_new((x), INT2FIX(1))
#define rb_rational_new2(x, y) rb_rational_new((x), (y))
/* "raw" is the same constructor here: the value is reduced as
 * Kernel#Rational does. */
VALUE rb_rational_raw(VALUE num, VALUE den);
#define rb_rational_raw1(x) rb_rational_raw((x), INT2FIX(1))
#define rb_rational_raw2(x, y) rb_rational_raw((x), (y))
VALUE rb_rational_num(VALUE rat);
VALUE rb_rational_den(VALUE rat);
/* The coerce protocol: `y.coerce(x)`, then `x' <func> y'`. `_bin` raises
 * TypeError when `y` cannot be coerced, `_cmp` answers nil, `_relop`
 * raises ArgumentError ("comparison of X with Y failed"). */
VALUE rb_num_coerce_bin(VALUE x, VALUE y, ID func);
VALUE rb_num_coerce_cmp(VALUE x, VALUE y, ID func);
VALUE rb_num_coerce_relop(VALUE x, VALUE y, ID func);
VALUE rb_cstr_to_inum(const char *str, int base, int badcheck);
VALUE rb_int_positive_pow(long x, unsigned long y);
VALUE rb_marshal_dump(VALUE obj, VALUE port);
VALUE rb_marshal_load(VALUE port);
/* `$~` of the Ruby frame the running method was called from, which the
 * method's own matching shares (so an extension saves and restores it). */
VALUE rb_backref_get(void);
void rb_backref_set(VALUE md);
/* Copy `obj`'s instance variables onto `clone`. */
void rb_copy_generic_ivar(VALUE clone, VALUE obj);
/* File.path-style coercion of a path argument, in place. */
VALUE rb_get_path(VALUE obj);
#define FilePathValue(v) (RB_GC_GUARD(v) = rb_get_path(v))
VALUE rb_Array(VALUE v);
VALUE rb_Hash(VALUE v);
VALUE rb_to_int(VALUE v);
VALUE rb_to_float(VALUE v);
VALUE rb_check_to_integer(VALUE v, const char *method);
VALUE rb_convert_type(VALUE v, int type, const char *tname, const char *method);
VALUE rb_check_convert_type(VALUE v, int type, const char *tname, const char *method);
int rb_cmpint(VALUE val, VALUE a, VALUE b);
VALUE rb_obj_is_proc(VALUE obj);
VALUE rb_obj_is_method(VALUE obj);

/* ---- calling Ruby ----------------------------------------------------- */

VALUE rb_funcall(VALUE recv, ID mid, int n, ...);
VALUE rb_funcallv(VALUE recv, ID mid, int argc, const VALUE *argv);
VALUE rb_funcallv_public(VALUE recv, ID mid, int argc, const VALUE *argv);
VALUE rb_funcall2(VALUE recv, ID mid, int argc, const VALUE *argv);
VALUE rb_funcall3(VALUE recv, ID mid, int argc, const VALUE *argv);
VALUE rb_funcall_passing_block(VALUE recv, ID mid, int argc, const VALUE *argv);
/* Qundef when `recv` does not respond to `mid` (private methods included). */
VALUE rb_check_funcall(VALUE recv, ID mid, int argc, const VALUE *argv);
VALUE rb_funcall_with_block(VALUE recv, ID mid, int argc, const VALUE *argv, VALUE procval);
VALUE rb_apply(VALUE recv, ID mid, VALUE args);
VALUE rb_yield(VALUE val);
VALUE rb_yield_values(int n, ...);
VALUE rb_yield_values2(int argc, const VALUE *argv);
VALUE rb_yield_splat(VALUE args);
int rb_block_given_p(void);
void rb_need_block(void);
VALUE rb_block_proc(void);
VALUE rb_block_lambda(void);
VALUE rb_proc_call(VALUE proc, VALUE args);
VALUE rb_proc_call_with_block(VALUE proc, int argc, const VALUE *argv, VALUE passed_proc);
int rb_keyword_given_p(void);
/* The method the running C function was defined as (0 outside one). */
ID rb_frame_this_func(void);
ID rb_frame_callee(void);
/* `obj.to_enum(meth, *argv)`; the size function is accepted and not
 * used (the enumerator's `size` is nil). */
typedef VALUE rb_enumerator_size_func(VALUE, VALUE, VALUE);
VALUE rb_enumeratorize(VALUE obj, VALUE meth, int argc, const VALUE *argv);
/* CRuby's ruby/internal/intern/enumerator.h. */
typedef struct {
    VALUE begin;
    VALUE end;
    VALUE step;
    int exclude_end;
} rb_arithmetic_sequence_components_t;
int rb_arithmetic_sequence_extract(VALUE as, rb_arithmetic_sequence_components_t *buf);
VALUE rb_arithmetic_sequence_beg_len_step(VALUE as, long *begp, long *lenp, long *stepp, long len,
                                          int err);
VALUE rb_enumeratorize_with_size(VALUE obj, VALUE meth, int argc, const VALUE *argv,
                                 rb_enumerator_size_func *size_fn);
VALUE rb_enumeratorize_with_size_kw(VALUE obj, VALUE meth, int argc, const VALUE *argv,
                                    rb_enumerator_size_func *size_fn, int kw_splat);
#define SIZED_ENUMERATOR(obj, argc, argv, size_fn) \
    rb_enumeratorize_with_size_kw((obj), ID2SYM(rb_frame_this_func()), (argc), (argv), (size_fn), rb_keyword_given_p())
#define SIZED_ENUMERATOR_KW(obj, argc, argv, size_fn, kw_splat) \
    rb_enumeratorize_with_size_kw((obj), ID2SYM(rb_frame_this_func()), (argc), (argv), (size_fn), (kw_splat))
#define RETURN_SIZED_ENUMERATOR(obj, argc, argv, size_fn) do { \
        if (!rb_block_given_p()) \
            return SIZED_ENUMERATOR(obj, argc, argv, size_fn); \
    } while (0)
#define RETURN_SIZED_ENUMERATOR_KW(obj, argc, argv, size_fn, kw_splat) do { \
        if (!rb_block_given_p()) \
            return SIZED_ENUMERATOR_KW(obj, argc, argv, size_fn, kw_splat); \
    } while (0)
#define RETURN_ENUMERATOR(obj, argc, argv) RETURN_SIZED_ENUMERATOR(obj, argc, argv, 0)
#define RETURN_ENUMERATOR_KW(obj, argc, argv, kw_splat) RETURN_SIZED_ENUMERATOR_KW(obj, argc, argv, 0, kw_splat)

/* Time */
VALUE rb_time_new(time_t sec, long usec);
VALUE rb_time_nano_new(time_t sec, long nsec);
VALUE rb_time_timespec_new(const struct timespec *ts, int offset);
VALUE rb_time_num_new(VALUE timev, VALUE off);
struct timeval rb_time_interval(VALUE num);
struct timeval rb_time_timeval(VALUE time);
struct timespec rb_time_timespec(VALUE time);
struct timespec rb_time_timespec_interval(VALUE num);
VALUE rb_time_utc_offset(VALUE time);
void rb_timespec_now(struct timespec *ts);
#define RB_BLOCK_CALL_FUNC_ARGLIST(yielded_arg, callback_arg) \
    VALUE yielded_arg, VALUE callback_arg, int argc, const VALUE *argv, VALUE blockarg

/* ---- exceptions ------------------------------------------------------- */

#define TAG_RETURN 0x1
#define TAG_BREAK 0x2
#define TAG_NEXT 0x3
#define TAG_RETRY 0x4
#define TAG_REDO 0x5
#define TAG_RAISE 0x6
#define TAG_THROW 0x7
#define TAG_FATAL 0x8

NORETURN(void rb_raise(VALUE exc, const char *fmt, ...));
NORETURN(void rb_exc_raise(VALUE exc));
NORETURN(void rb_fatal(const char *fmt, ...));
NORETURN(void rb_bug(const char *fmt, ...));
NORETURN(void rb_sys_fail(const char *msg));
NORETURN(void rb_sys_fail_str(VALUE msg));
NORETURN(void rb_syserr_fail(int err, const char *msg));
NORETURN(void rb_syserr_fail_str(int err, VALUE msg));
NORETURN(void rb_notimplement(void));
/* A method defined with this body raises NotImplementedError. */
VALUE rb_f_notimplement(int argc, const VALUE *argv, VALUE obj, VALUE marker);

/* Thread::Mutex. */
VALUE rb_mutex_new(void);
VALUE rb_mutex_locked_p(VALUE mutex);
VALUE rb_mutex_trylock(VALUE mutex);
VALUE rb_mutex_lock(VALUE mutex);
VALUE rb_mutex_unlock(VALUE mutex);
VALUE rb_mutex_sleep(VALUE mutex, VALUE timeout);
VALUE rb_mutex_synchronize(VALUE mutex, VALUE (*func)(VALUE arg), VALUE arg);

/* File.open(fname, modestr). */
VALUE rb_file_open(const char *fname, const char *modestr);
VALUE rb_file_open_str(VALUE fname, const char *modestr);
NORETURN(void rb_error_arity(int argc, int min, int max));
NORETURN(void rb_jump_tag(int state));
NORETURN(void rb_iter_break(void));
NORETURN(void rb_iter_break_value(VALUE val));
VALUE rb_exc_new(VALUE klass, const char *ptr, long len);
VALUE rb_exc_new_cstr(VALUE klass, const char *ptr);
VALUE rb_exc_new_str(VALUE klass, VALUE str);
#define rb_exc_new2 rb_exc_new_cstr
#define rb_exc_new3 rb_exc_new_str
VALUE rb_syserr_new(int err, const char *msg);
void rb_warn(const char *fmt, ...);
void rb_warning(const char *fmt, ...);
/* CRuby's ruby/internal/error.h. */
typedef enum {
    RB_WARN_CATEGORY_NONE,
    RB_WARN_CATEGORY_DEPRECATED,
    RB_WARN_CATEGORY_EXPERIMENTAL,
    RB_WARN_CATEGORY_PERFORMANCE,
    RB_WARN_CATEGORY_STRICT_UNUSED_BLOCK,
    RB_WARN_CATEGORY_DEFAULT_BITS = ((1U << RB_WARN_CATEGORY_DEPRECATED) |
                                     (1U << RB_WARN_CATEGORY_EXPERIMENTAL) | 0),
    RB_WARN_CATEGORY_ALL_BITS = ((1U << RB_WARN_CATEGORY_DEPRECATED) |
                                 (1U << RB_WARN_CATEGORY_EXPERIMENTAL) |
                                 (1U << RB_WARN_CATEGORY_PERFORMANCE) |
                                 (1U << RB_WARN_CATEGORY_STRICT_UNUSED_BLOCK) | 0)
} rb_warning_category_t;
void rb_category_warn(rb_warning_category_t category, const char *fmt, ...);
void rb_category_warning(rb_warning_category_t category, const char *fmt, ...);
void rb_compile_warn(const char *file, int line, const char *fmt, ...);
void rb_compile_warning(const char *file, int line, const char *fmt, ...);
void rb_sys_warning(const char *fmt, ...);
VALUE rb_exec_recursive(VALUE (*f)(VALUE obj, VALUE arg, int recursive), VALUE obj, VALUE arg);
VALUE rb_exec_recursive_paired(VALUE (*f)(VALUE obj, VALUE arg, int recursive), VALUE obj,
                               VALUE paired_obj, VALUE arg);
VALUE rb_exec_recursive_outer(VALUE (*f)(VALUE obj, VALUE arg, int recursive), VALUE obj, VALUE arg);
VALUE rb_exec_recursive_paired_outer(VALUE (*f)(VALUE obj, VALUE arg, int recursive), VALUE obj,
                                     VALUE paired_obj, VALUE arg);
VALUE rb_make_backtrace(void);
void rb_backtrace(void);
void rb_set_end_proc(void (*func)(VALUE arg), VALUE arg);
/* `$VERBOSE` / `$DEBUG`, read through a pointer as CRuby's are. The
 * pointee is refreshed from the global on every call, and a store
 * through it does not reach the global. */
VALUE *rb_ruby_verbose_ptr(void);
VALUE *rb_ruby_debug_ptr(void);
#define ruby_verbose (*rb_ruby_verbose_ptr())
#define ruby_debug   (*rb_ruby_debug_ptr())
VALUE rb_protect(VALUE (*func)(VALUE), VALUE arg, int *state);
VALUE rb_ensure(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*e_proc)(VALUE), VALUE data2);
VALUE rb_rescue(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*r_proc)(VALUE, VALUE), VALUE data2);
VALUE rb_rescue2(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*r_proc)(VALUE, VALUE), VALUE data2, ...);
VALUE rb_vrescue2(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*r_proc)(VALUE, VALUE), VALUE data2, va_list args);
VALUE rb_errinfo(void);
void rb_set_errinfo(VALUE err);

#define UNLIMITED_ARGUMENTS (-1)
static inline int
rb_check_arity(int argc, int min, int max)
{
    if (argc < min || (max != UNLIMITED_ARGUMENTS && argc > max))
        rb_error_arity(argc, min, max);
    return argc;
}
#define rb_check_arity rb_check_arity

/* The `kw_splat` argument of the *_kw calls: whether the last argument
 * is passed as keywords. */
#define RB_NO_KEYWORDS 0
#define RB_PASS_KEYWORDS 1
#define RB_PASS_CALLED_KEYWORDS rb_keyword_given_p()
VALUE rb_funcallv_kw(VALUE recv, ID mid, int argc, const VALUE *argv, int kw_splat);
VALUE rb_funcall_passing_block_kw(VALUE recv, ID mid, int argc, const VALUE *argv, int kw_splat);
VALUE rb_funcall_with_block_kw(VALUE recv, ID mid, int argc, const VALUE *argv, VALUE procval, int kw_splat);
VALUE rb_class_new_instance_kw(int argc, const VALUE *argv, VALUE klass, int kw_splat);
VALUE rb_class_new_instance_pass_kw(int argc, const VALUE *argv, VALUE klass);

int rb_scan_args(int argc, const VALUE *argv, const char *fmt, ...);
/* rb_scan_args_kw: how the trailing Hash is read. PASS_CALLED_KEYWORDS
 * asks the call site (rb_keyword_given_p), KEYWORDS always takes it,
 * EMPTY_KEYWORDS never, LAST_HASH_KEYWORDS takes a Hash in last position. */
#define RB_SCAN_ARGS_PASS_CALLED_KEYWORDS 0
#define RB_SCAN_ARGS_KEYWORDS 1
#define RB_SCAN_ARGS_EMPTY_KEYWORDS 2
#define RB_SCAN_ARGS_LAST_HASH_KEYWORDS 3
int rb_scan_args_kw(int kw_flag, int argc, const VALUE *argv, const char *fmt, ...);
int rb_get_kwargs(VALUE keyword_hash, const ID *table, int required, int optional, VALUE *values);
VALUE rb_extract_keywords(VALUE *orighash);

/* ---- numbers ---------------------------------------------------------- */

VALUE rb_int2inum(intptr_t n);
VALUE rb_uint2inum(uintptr_t n);
VALUE rb_ll2inum(long long n);
VALUE rb_ull2inum(unsigned long long n);
VALUE rb_int2big(intptr_t n);
VALUE rb_uint2big(uintptr_t n);
long rb_num2long(VALUE v);
unsigned long rb_num2ulong(VALUE v);
long rb_num2int(VALUE v);
int rb_long2int(long n);
/* re.c: the byte offset of x[0..m] in y[0..n], or -1 (enc is unused:
 * the search is on bytes, as CRuby's is for every ASCII-compatible
 * encoding). */
struct OnigEncodingTypeST; /* rb_encoding, ruby/encoding.h */
long rb_memsearch(const void *x, long m, const void *y, long n, struct OnigEncodingTypeST *enc);
unsigned long rb_num2uint(VALUE v);
long rb_fix2int(VALUE v);
unsigned long rb_fix2uint(VALUE v);
short rb_num2short(VALUE v);
unsigned short rb_num2ushort(VALUE v);
long long rb_num2ll(VALUE v);
unsigned long long rb_num2ull(VALUE v);
double rb_num2dbl(VALUE v);
VALUE rb_float_new(double d);
VALUE rb_float_new_in_heap(double d);
double rb_float_value(VALUE v);
char rb_num2chr(VALUE v);

static inline VALUE
rb_long2num_inline(long v)
{
    return RB_FIXABLE(v) ? RB_INT2FIX(v) : rb_int2inum(v);
}
static inline VALUE
rb_ulong2num_inline(unsigned long v)
{
    return RB_POSFIXABLE(v) ? RB_INT2FIX(v) : rb_uint2inum(v);
}
static inline long
rb_num2long_inline(VALUE v)
{
    return RB_FIXNUM_P(v) ? RB_FIX2LONG(v) : rb_num2long(v);
}

#define LONG2NUM(v) rb_long2num_inline((long)(v))
#define ULONG2NUM(v) rb_ulong2num_inline((unsigned long)(v))
#define INT2NUM(v) RB_INT2FIX((int)(v))
#define UINT2NUM(v) RB_INT2FIX((unsigned int)(v))
#define LL2NUM(v) rb_ll2inum(v)
#define ULL2NUM(v) rb_ull2inum(v)
#define SIZET2NUM(v) ULONG2NUM(v)
#define SSIZET2NUM(v) LONG2NUM(v)
#define RB_SSIZE2NUM(v) SSIZET2NUM(v)
#define RB_SIZE2NUM(v) SIZET2NUM(v)
#define RB_INT2NUM(v) INT2NUM(v)
#define RB_UINT2NUM(v) UINT2NUM(v)
#define RB_LONG2NUM(v) LONG2NUM(v)
#define RB_ULONG2NUM(v) ULONG2NUM(v)
#define RB_NUM2INT(x) NUM2INT(x)
#define RB_NUM2UINT(x) NUM2UINT(x)
#define RB_NUM2LONG(x) NUM2LONG(x)
#define RB_NUM2ULONG(x) NUM2ULONG(x)
#define RB_NUM2LL(x) NUM2LL(x)
#define RB_NUM2ULL(x) NUM2ULL(x)
#define RB_LL2NUM(v) LL2NUM(v)
#define RB_ULL2NUM(v) ULL2NUM(v)
#define RB_NUM2DBL(x) NUM2DBL(x)
/* PIDT2NUM, OFFT2NUM, NUM2MODET and the other conversions of a system
 * type are ruby/config.h's, as in CRuby. */
#define USHORT2NUM(v) RB_INT2FIX((unsigned short)(v))
#define CHR2FIX(x) RB_INT2FIX((long)((x) & 0xff))
#define NUM2LONG(x) rb_num2long_inline((VALUE)(x))
#define NUM2ULONG(x) rb_num2ulong((VALUE)(x))
#define NUM2INT(x) ((int)rb_num2int((VALUE)(x)))
#define NUM2UINT(x) ((unsigned int)rb_num2uint((VALUE)(x)))
#define FIX2INT(x) ((int)rb_fix2int((VALUE)(x)))
#define FIX2UINT(x) ((unsigned int)rb_fix2uint((VALUE)(x)))
#define NUM2SHORT(x) rb_num2short((VALUE)(x))
#define NUM2USHORT(x) rb_num2ushort((VALUE)(x))
/* CRuby 4.1's conversions of an rb_len_t (ruby/internal/arithmetic/len_t.h). */
#define RB_LEN2NUM(v) RB_LONG2NUM(v)
#define RB_NUM2LEN(x) RB_NUM2LONG(x)
#define RB_ULEN2NUM(v) RB_ULONG2NUM(v)
#define RB_NUM2ULEN(x) RB_NUM2ULONG(x)
#define RB_LEN2FIX(i) RB_INT2FIX(i)
#define RB_FIX2LEN(x) RB_FIX2LONG(x)
#define RB_FIX2ULEN(x) FIX2ULONG(x)
#define LEN2NUM(v) RB_LEN2NUM(v)
#define NUM2LEN(x) RB_NUM2LEN(x)
#define ULEN2NUM(v) RB_ULEN2NUM(v)
#define NUM2ULEN(x) RB_NUM2ULEN(x)
#define LEN2FIX(i) RB_LEN2FIX(i)
#define FIX2LEN(x) RB_FIX2LEN(x)
#define FIX2ULEN(x) RB_FIX2ULEN(x)
#define NUM2LL(x) rb_num2ll((VALUE)(x))
#define NUM2ULL(x) rb_num2ull((VALUE)(x))
#define NUM2SIZET(x) ((size_t)NUM2ULONG(x))
#define NUM2SSIZET(x) ((ssize_t)NUM2LONG(x))
#define NUM2DBL(x) rb_num2dbl((VALUE)(x))
#define NUM2CHR(x) rb_num2chr((VALUE)(x))
#define DBL2NUM(d) rb_float_new(d)
#define RFLOAT_VALUE(v) rb_float_value((VALUE)(v))
#define rb_int_new(v) rb_int2inum(v)
#define rb_uint_new(v) rb_uint2inum(v)

/* ---- strings ---------------------------------------------------------- */

VALUE rb_str_new(const char *ptr, long len);
VALUE rb_str_tmp_new(long len);
VALUE rb_str_new_cstr(const char *ptr);
VALUE rb_str_new_static(const char *ptr, long len);
VALUE rb_str_new_frozen(VALUE str);
VALUE rb_str_buf_new(long capa);
VALUE rb_usascii_str_new(const char *ptr, long len);
VALUE rb_usascii_str_new_cstr(const char *ptr);
VALUE rb_utf8_str_new(const char *ptr, long len);
VALUE rb_utf8_str_new_cstr(const char *ptr);
VALUE rb_utf8_str_new_static(const char *ptr, long len);
VALUE rb_external_str_new(const char *ptr, long len);
VALUE rb_external_str_new_cstr(const char *ptr);
VALUE rb_locale_str_new(const char *ptr, long len);
VALUE rb_locale_str_new_cstr(const char *ptr);
VALUE rb_filesystem_str_new(const char *ptr, long len);
VALUE rb_filesystem_str_new_cstr(const char *ptr);
#define rb_str_new2 rb_str_new_cstr
#define rb_str_new3 rb_str_new_shared
#define rb_str_new4 rb_str_new_frozen
#define rb_str_dup_frozen rb_str_new_frozen
#define rb_str_new5 rb_str_new_with_class
#define rb_str_buf_new2 rb_str_buf_new_cstr
#define rb_usascii_str_new2 rb_usascii_str_new_cstr
#define rb_str_new_lit(s) rb_str_new_static((s), (long)(sizeof(s) - 1))
#define rb_str_new_literal(s) rb_str_new_lit(s)
#define rb_usascii_str_new_lit(s) rb_usascii_str_new((s), (long)(sizeof(s) - 1))
#define rb_utf8_str_new_lit(s) rb_utf8_str_new((s), (long)(sizeof(s) - 1))
#define rb_utf8_str_new_literal(s) rb_utf8_str_new_lit(s)
VALUE rb_str_new_shared(VALUE str);
VALUE rb_str_new_with_class(VALUE obj, const char *ptr, long len);
VALUE rb_str_buf_new_cstr(const char *ptr);
VALUE rb_str_cat(VALUE str, const char *ptr, long len);
VALUE rb_str_cat_cstr(VALUE str, const char *ptr);
#define rb_str_cat2 rb_str_cat_cstr
#define rb_str_buf_cat rb_str_cat
#define rb_str_buf_cat2 rb_str_cat_cstr
VALUE rb_str_buf_cat_ascii(VALUE str, const char *ptr);
#define rb_str_cat_lit(str, s) rb_str_cat((str), (s), (long)(sizeof(s) - 1))
VALUE rb_str_buf_append(VALUE str, VALUE str2);
VALUE rb_str_append(VALUE str, VALUE str2);
VALUE rb_str_concat(VALUE str, VALUE obj);
VALUE rb_str_plus(VALUE a, VALUE b);
VALUE rb_str_times(VALUE str, VALUE times);
VALUE rb_str_dup(VALUE str);
VALUE rb_str_resurrect(VALUE str);
VALUE rb_str_freeze(VALUE str);
VALUE rb_str_length(VALUE str);
long rb_str_strlen(VALUE str);
VALUE rb_str_substr(VALUE str, long beg, long len);
VALUE rb_str_subseq(VALUE str, long beg, long len);
VALUE rb_str_equal(VALUE a, VALUE b);
int rb_str_cmp(VALUE a, VALUE b);
st_index_t rb_str_hash(VALUE str);
st_index_t rb_memhash(const void *ptr, long len);
VALUE rb_str_inspect(VALUE str);
VALUE rb_str_dump(VALUE str);
VALUE rb_str_split(VALUE str, const char *sep);
VALUE rb_str_intern(VALUE str);
VALUE rb_str_to_str(VALUE obj);
VALUE rb_string_value(volatile VALUE *ptr);
char *rb_string_value_ptr(volatile VALUE *ptr);
char *rb_string_value_cstr(volatile VALUE *ptr);
VALUE rb_check_string_type(VALUE obj);
VALUE rb_str_resize(VALUE str, long len);
VALUE rb_str_drop_bytes(VALUE str, long len);
void rb_str_set_len(VALUE str, long len);
void rb_str_modify(VALUE str);
void rb_str_modify_expand(VALUE str, long expand);
size_t rb_str_capacity(VALUE str);
/* CRuby forbids changing a locked String's buffer; the layer hands the
 * buffer out as it is and checks nothing. */
VALUE rb_str_locktmp(VALUE str);
VALUE rb_str_unlocktmp(VALUE str);
/* CRuby 4.1's: a frozen String with the bytes of `orig`, whose buffer may be
 * read without the GVL until it is released. */
VALUE rb_str_no_gvl_safe_acquire(VALUE orig);
void rb_str_no_gvl_safe_release(VALUE orig, VALUE tmp);
VALUE rb_str_to_inum(VALUE str, int base, int badcheck);
VALUE rb_cstr2inum(const char *str, int base);
VALUE rb_str2inum(VALUE str, int base);
double rb_str_to_dbl(VALUE str, int badcheck);
double rb_cstr_to_dbl(const char *p, int badcheck);
VALUE rb_sprintf(const char *fmt, ...);
VALUE rb_vsprintf(const char *fmt, va_list ap);
VALUE rb_str_catf(VALUE str, const char *fmt, ...);
VALUE rb_str_vcatf(VALUE str, const char *fmt, va_list ap);
VALUE rb_str_format(int argc, const VALUE *argv, VALUE fmt);
VALUE rb_f_sprintf(int argc, const VALUE *argv);

#define StringValue(v) rb_string_value(&(v))
#define StringValuePtr(v) rb_string_value_ptr(&(v))
#define StringValueCStr(v) rb_string_value_cstr(&(v))
#define SafeStringValue(v) StringValue(v)
#define ExportStringValue(v) StringValue(v)

char *rb_monoruby_rstring_ptr(VALUE str);
long rb_monoruby_rstring_len(VALUE str);

/*
 * A String cell's bytes (string.rs `StringContent`, at the cell's
 * `kind`): word 0 is the SmallVec capacity, which is the length while
 * the bytes are inline (at word 1, up to RB_MONORUBY_STR_INLINE_CAP of
 * them); past that the bytes are on the heap, pointer at word 1 and
 * length at word 2. A shared view keeps its pointer and length in the
 * same two words, RB_MONORUBY_STR_SHARED_TAG in word 0 and the String
 * cell that owns the buffer in word 3 (its root: never a view and always
 * on the heap, so its words 0 to 2 are capacity, pointer and length).
 * string.rs asserts the numbers. Anything that is not a String cell, and
 * the cases that need the interpreter (a buffer with no room for the
 * terminating NUL, a view that does not end where its root does), go
 * through the functions.
 */
#define RB_MONORUBY_CELL_KIND_OFFSET 16
#define RB_MONORUBY_STR_INLINE_CAP 32
#define RB_MONORUBY_STR_SHARED_TAG ((uintptr_t)INTPTR_MAX)
#define RB_MONORUBY_STR_TERM_OFFSET 60

static inline const uintptr_t *
rb_monoruby_str_words(VALUE str)
{
    if (RB_SPECIAL_CONST_P(str) ||
        ((const unsigned char *)str)[RB_MONORUBY_CELL_TYPE_OFFSET] != RB_MONORUBY_CELL_STRING)
        return 0;
    return (const uintptr_t *)((const char *)str + RB_MONORUBY_CELL_KIND_OFFSET);
}

static inline long
rb_monoruby_rstring_len_fast(VALUE str)
{
    const uintptr_t *w = rb_monoruby_str_words(str);
    if (!w)
        return rb_monoruby_rstring_len(str);
    return (long)(w[0] <= RB_MONORUBY_STR_INLINE_CAP ? w[0] : w[2]);
}

/* NUL-terminated as the interpreter's `c_str_ptr_read` leaves it: the
 * byte past the end is written when the buffer has room for it, once per
 * length (`RStringInner::c_term`): what the extension writes there
 * afterwards is for rb_str_set_len to take in (#3201). A
 * shared view is handed out in place when it ends where its root's bytes
 * end: the root keeps a NUL in the spare byte after them (string.rs
 * `terminate_root`), and its buffer never moves (#2398). */
static inline char *
rb_monoruby_rstring_ptr_fast(VALUE str)
{
    uintptr_t *w = (uintptr_t *)rb_monoruby_str_words(str);
    if (w) {
        uintptr_t cap = w[0];
        if (cap == RB_MONORUBY_STR_SHARED_TAG) {
            const uintptr_t *r = (const uintptr_t *)((const char *)w[3] + RB_MONORUBY_CELL_KIND_OFFSET);
            if (r[2] < r[0] && w[1] + w[2] == r[1] + r[2])
                return (char *)w[1];
            return rb_monoruby_rstring_ptr(str);
        }
        uint32_t *term = (uint32_t *)((char *)str + RB_MONORUBY_STR_TERM_OFFSET);
        if (cap < RB_MONORUBY_STR_INLINE_CAP) {
            char *p = (char *)(w + 1);
            if (*term != cap + 1) {
                p[cap] = 0;
                *term = (uint32_t)(cap + 1);
            }
            return p;
        }
        if (cap > RB_MONORUBY_STR_INLINE_CAP && w[2] < cap) {
            char *p = (char *)w[1];
            if (*term != w[2] + 1) {
                p[w[2]] = 0;
                *term = w[2] < UINT32_MAX ? (uint32_t)(w[2] + 1) : 0;
            }
            return p;
        }
    }
    return rb_monoruby_rstring_ptr(str);
}

#define RSTRING_PTR(str) rb_monoruby_rstring_ptr_fast((VALUE)(str))
#define RSTRING_LEN(str) rb_monoruby_rstring_len_fast((VALUE)(str))
#define RSTRING_END(str) (RSTRING_PTR(str) + RSTRING_LEN(str))
#define RSTRING_LENINT(str) ((int)RSTRING_LEN(str))
#define RSTRING_GETMEM(str, ptrvar, lenvar) \
    ((ptrvar) = RSTRING_PTR(str), (lenvar) = RSTRING_LEN(str))

/* ---- symbols and IDs -------------------------------------------------- */

ID rb_intern(const char *name);
/* As CRuby's own header does: a literal name is interned once per call
 * site (IDs are process-wide, so the cache never goes stale). */
#if defined(__GNUC__) && !defined(__cplusplus)
#define rb_intern(str) \
    (__builtin_constant_p(str) \
         ? __extension__({ \
               static ID rb_intern_id_cache; \
               if (!rb_intern_id_cache) \
                   rb_intern_id_cache = rb_intern2((str), (long)strlen(str)); \
               rb_intern_id_cache; \
           }) \
         : (rb_intern)(str))
#endif
ID rb_intern2(const char *name, long len);
ID rb_intern_str(VALUE str);
const char *rb_id2name(ID id);
VALUE rb_id2sym(ID id);
ID rb_sym2id(VALUE sym);
VALUE rb_id2str(ID id);
VALUE rb_sym2str(VALUE sym);
ID rb_to_id(VALUE name);
VALUE rb_to_symbol(VALUE name);
ID rb_check_id(volatile VALUE *namep);
VALUE rb_check_symbol(volatile VALUE *namep);
VALUE rb_sym_to_s(VALUE sym);
#define rb_intern_const(str) rb_intern(str)
#define CONST_ID(var, str) \
    do { static ID rbimpl_id; if (!rbimpl_id) rbimpl_id = rb_intern(str); (var) = rbimpl_id; } while (0)

/* ---- arrays ----------------------------------------------------------- */

VALUE rb_ary_new(void);
VALUE rb_ary_new_capa(long capa);
VALUE rb_ary_new_from_args(long n, ...);
VALUE rb_ary_new_from_values(long n, const VALUE *elts);
VALUE rb_ary_tmp_new(long capa);
#define rb_ary_new2 rb_ary_new_capa
#define rb_ary_new3 rb_ary_new_from_args
#define rb_ary_new4 rb_ary_new_from_values
#define rb_assoc_new(car, cdr) rb_ary_new_from_args(2, (car), (cdr))
VALUE rb_ary_push(VALUE ary, VALUE item);
VALUE rb_ary_pop(VALUE ary);
VALUE rb_ary_shift(VALUE ary);
VALUE rb_ary_unshift(VALUE ary, VALUE item);
VALUE rb_ary_cat(VALUE ary, const VALUE *train, long len);
void rb_ary_store(VALUE ary, long idx, VALUE val);
VALUE rb_ary_entry(VALUE ary, long offset);
VALUE rb_ary_aref(int argc, const VALUE *argv, VALUE ary);
VALUE rb_ary_dup(VALUE ary);
VALUE rb_ary_clear(VALUE ary);
VALUE rb_ary_concat(VALUE x, VALUE y);
VALUE rb_ary_plus(VALUE x, VALUE y);
VALUE rb_ary_join(VALUE ary, VALUE sep);
VALUE rb_ary_reverse(VALUE ary);
VALUE rb_ary_sort(VALUE ary);
VALUE rb_ary_sort_bang(VALUE ary);
VALUE rb_ary_includes(VALUE ary, VALUE item);
VALUE rb_ary_delete(VALUE ary, VALUE item);
VALUE rb_ary_delete_at(VALUE ary, long pos);
VALUE rb_ary_subseq(VALUE ary, long beg, long len);
VALUE rb_ary_to_ary(VALUE obj);
VALUE rb_ary_to_s(VALUE ary);
VALUE rb_ary_freeze(VALUE ary);
VALUE rb_ary_resize(VALUE ary, long len);
VALUE rb_ary_assoc(VALUE ary, VALUE key);
VALUE rb_check_array_type(VALUE obj);
long rb_array_len(VALUE ary);
const VALUE *rb_array_const_ptr(VALUE ary);
#define RARRAY_LEN(a) rb_array_len((VALUE)(a))
#define RARRAY_LENINT(a) ((int)RARRAY_LEN(a))
#define RARRAY_CONST_PTR(a) rb_array_const_ptr((VALUE)(a))
/* Read-only in monoruby: write elements with rb_ary_store / RARRAY_ASET. */
#define RARRAY_PTR(a) ((VALUE *)RARRAY_CONST_PTR(a))
#define RARRAY_AREF(a, i) rb_ary_entry((VALUE)(a), (long)(i))
#define RARRAY_ASET(a, i, v) rb_ary_store((VALUE)(a), (long)(i), (v))
#define RARRAY_PTR_USE(ary, ptr_name, expr) \
    do { const VALUE *ptr_name = RARRAY_CONST_PTR(ary); expr; } while (0)

/* ---- hashes ----------------------------------------------------------- */

/* `enum st_retval` (ST_CONTINUE, ST_STOP, ST_DELETE, ...) comes from ruby/st.h, included below. */
VALUE rb_hash_new(void);
VALUE rb_hash_new_capa(long capa);
VALUE rb_hash_aset(VALUE hash, VALUE key, VALUE val);
VALUE rb_hash_aref(VALUE hash, VALUE key);
VALUE rb_hash_lookup(VALUE hash, VALUE key);
VALUE rb_hash_lookup2(VALUE hash, VALUE key, VALUE def);
VALUE rb_hash_fetch(VALUE hash, VALUE key);
VALUE rb_hash_delete(VALUE hash, VALUE key);
VALUE rb_hash_clear(VALUE hash);
VALUE rb_hash_size(VALUE hash);
size_t rb_hash_size_num(VALUE hash);
VALUE rb_hash_dup(VALUE hash);
VALUE rb_hash_freeze(VALUE hash);
VALUE rb_hash_keys(VALUE hash);
VALUE rb_hash_values(VALUE hash);
VALUE rb_hash_has_key(VALUE hash, VALUE key);
VALUE rb_hash_set_ifnone(VALUE hash, VALUE ifnone);
#define RHASH_SET_IFNONE(h, ifnone) rb_hash_set_ifnone((VALUE)(h), (ifnone))
VALUE rb_check_hash_type(VALUE obj);
void rb_hash_foreach(VALUE hash, int (*func)(VALUE key, VALUE val, VALUE arg), VALUE arg);
#define rb_hash_foreach(hash, func, arg) \
    rb_hash_foreach((hash), (int (*)(VALUE, VALUE, VALUE))(func), (arg))
#define RHASH_SIZE(h) rb_hash_size_num((VALUE)(h))
#define RHASH_EMPTY_P(h) (RHASH_SIZE(h) == 0)

/* ---- ranges, procs ---------------------------------------------------- */

VALUE rb_range_new(VALUE beg, VALUE end, int exclude_end);
int rb_range_values(VALUE range, VALUE *begp, VALUE *endp, int *exclp);
VALUE rb_range_beg_len(VALUE range, long *begp, long *lenp, long len, int err);

/* ---- global classes, filled in when the extension is loaded ------------ */

RUBY_EXTERN VALUE rb_mKernel, rb_mComparable, rb_mEnumerable, rb_mErrno,
    rb_mMath, rb_mProcess, rb_mGC, rb_mFileTest;
RUBY_EXTERN VALUE rb_cBasicObject, rb_cObject, rb_cArray, rb_cClass,
    rb_cComplex, rb_cDir, rb_cEncoding, rb_cEnumerator, rb_cFalseClass,
    rb_cFile, rb_cFloat, rb_cHash, rb_cIO, rb_cInteger, rb_cMatch,
    rb_cMethod, rb_cModule, rb_cNilClass, rb_cNumeric, rb_cProc,
    rb_cRandom, rb_cRange, rb_cRational, rb_cRegexp, rb_cSet, rb_cStat,
    rb_cString, rb_cStruct, rb_cSymbol, rb_cThread, rb_cTime,
    rb_cTrueClass, rb_cUnboundMethod, rb_cBinding, rb_cRefinement;
RUBY_EXTERN VALUE rb_eException, rb_eStandardError, rb_eSystemExit,
    rb_eInterrupt, rb_eSignal, rb_eFatal, rb_eArgError, rb_eEOFError,
    rb_eIndexError, rb_eStopIteration, rb_eKeyError, rb_eRangeError,
    rb_eIOError, rb_eRuntimeError, rb_eFrozenError, rb_eSecurityError,
    rb_eSystemCallError, rb_eThreadError, rb_eTypeError, rb_eZeroDivError,
    rb_eNotImpError, rb_eNoMemError, rb_eNoMethodError, rb_eFloatDomainError,
    rb_eLocalJumpError, rb_eSysStackError, rb_eRegexpError, rb_eEncodingError,
    rb_eEncCompatError, rb_eNoMatchingPatternError,
    rb_eNoMatchingPatternKeyError, rb_eScriptError, rb_eNameError,
    rb_eSyntaxError, rb_eLoadError, rb_eMathDomainError;
RUBY_EXTERN VALUE rb_mWaitReadable, rb_mWaitWritable;
/* CRuby's are the variables behind `$stdin` / `$stdout` / `$stderr`, so
 * they follow a reassignment of those; here each reads the global. */
VALUE rb_monoruby_stdin(void);
VALUE rb_monoruby_stdout(void);
VALUE rb_monoruby_stderr(void);
#define rb_stdin (rb_monoruby_stdin())
#define rb_stdout (rb_monoruby_stdout())
#define rb_stderr (rb_monoruby_stderr())

/* ---- allocators, Data and TypedData ----------------------------------- */

/* Announced as CRuby's headers announce it: SWIG-generated wrappers
 * define `new` by hand (dropping keyword arguments on the way to
 * `initialize`) unless they see it. */
#define HAVE_RB_DEFINE_ALLOC_FUNC 1
void rb_define_alloc_func(VALUE klass, rb_alloc_func_t func);
void rb_undef_alloc_func(VALUE klass);
rb_alloc_func_t rb_get_alloc_func(VALUE klass);
void rb_obj_call_init(VALUE obj, int argc, const VALUE *argv);
void rb_obj_call_init_kw(VALUE obj, int argc, const VALUE *argv, int kw_splat);
VALUE rb_class_new(VALUE super);
VALUE rb_module_new(void);
VALUE rb_call_super(int argc, const VALUE *argv);
VALUE rb_call_super_kw(int argc, const VALUE *argv, int kw_splat);

typedef void (*RUBY_DATA_FUNC)(void *);
#define RUBY_DEFAULT_FREE ((RUBY_DATA_FUNC)-1)
#define RUBY_NEVER_FREE ((RUBY_DATA_FUNC)0)
#define RUBY_UNTYPED_DATA_FUNC(func) func
#define RUBY_UNTYPED_DATA_WARNING 0

struct rb_data_type_struct {
    const char *wrap_struct_name;
    struct {
        RUBY_DATA_FUNC dmark;
        RUBY_DATA_FUNC dfree;
        size_t (*dsize)(const void *);
        RUBY_DATA_FUNC dcompact;
        void *reserved[1];
    } function;
    const struct rb_data_type_struct *parent;
    void *data;
    VALUE flags;
};
typedef struct rb_data_type_struct rb_data_type_t;

#define RUBY_TYPED_DEFAULT_FREE RUBY_DEFAULT_FREE
#define RUBY_TYPED_NEVER_FREE RUBY_NEVER_FREE
/* All of these are accepted and none changes anything: the collector is
 * neither generational nor moving, and every payload is freed at sweep. */
#define RUBY_TYPED_FREE_IMMEDIATELY 1
#define RUBY_TYPED_THREAD_SAFE_FREE 0 /* CRuby 4.1's */
#define RUBY_TYPED_WB_PROTECTED 0
#define RUBY_TYPED_FROZEN_SHAREABLE 0
#define RUBY_TYPED_EMBEDDABLE 0
#define RUBY_TYPED_PROMOTED1 0

/* The Data / TypedData payload as the extension sees it: `RDATA(obj)->data`
 * and `RTYPEDDATA(obj)->type` are the fields CRuby code reads. The
 * objects themselves have no struct; both are views of the layer's own
 * record behind the native payload. */
struct RData {
    void *data;
    RUBY_DATA_FUNC dmark;
    RUBY_DATA_FUNC dfree;
    const rb_data_type_t *type;
};
struct RTypedData {
    void *data;
    RUBY_DATA_FUNC dmark;
    RUBY_DATA_FUNC dfree;
    const rb_data_type_t *type;
};

VALUE rb_data_object_wrap(VALUE klass, void *datap, RUBY_DATA_FUNC dmark, RUBY_DATA_FUNC dfree);
VALUE rb_data_object_zalloc(VALUE klass, size_t size, RUBY_DATA_FUNC dmark, RUBY_DATA_FUNC dfree);
VALUE rb_data_object_make(VALUE klass, RUBY_DATA_FUNC dmark, RUBY_DATA_FUNC dfree, void **datap, size_t size);
void *rb_data_object_get(VALUE obj);
VALUE rb_data_typed_object_wrap(VALUE klass, void *datap, const rb_data_type_t *type);
VALUE rb_data_typed_object_zalloc(VALUE klass, size_t size, const rb_data_type_t *type);
VALUE rb_data_typed_object_make(VALUE klass, const rb_data_type_t *type, void **datap, size_t size);
void *rb_check_typeddata(VALUE obj, const rb_data_type_t *type);
int rb_typeddata_is_kind_of(VALUE obj, const rb_data_type_t *type);
int rb_typeddata_inherited_p(const rb_data_type_t *child, const rb_data_type_t *parent);
void *rb_monoruby_rdata(VALUE obj);
int rb_monoruby_typeddata_p(VALUE obj);
#define RDATA(obj) ((struct RData *)rb_monoruby_rdata((VALUE)(obj)))
#define RTYPEDDATA(obj) ((struct RTypedData *)rb_monoruby_rdata((VALUE)(obj)))
#define DATA_PTR(obj) (RDATA(obj)->data)
#define RTYPEDDATA_DATA(obj) (RTYPEDDATA(obj)->data)
#define RTYPEDDATA_GET_DATA(obj) RTYPEDDATA_DATA(obj)
#define RTYPEDDATA_TYPE(obj) (RTYPEDDATA(obj)->type)
#define RTYPEDDATA_P(obj) rb_monoruby_typeddata_p((VALUE)(obj))
#define RTYPEDDATA_EMBEDDED_P(obj) 0
#define Data_Wrap_Struct(klass, mark, free, sval) \
    rb_data_object_wrap((klass), (sval), (RUBY_DATA_FUNC)(mark), (RUBY_DATA_FUNC)(free))
#define Data_Make_Struct(klass, type, mark, free, sval) \
    rb_data_object_make((klass), (RUBY_DATA_FUNC)(mark), (RUBY_DATA_FUNC)(free), (void **)&(sval), sizeof(type))
#define Data_Get_Struct(obj, type, sval) ((sval) = (type *)rb_data_object_get((VALUE)(obj)))
#define TypedData_Wrap_Struct(klass, data_type, sval) rb_data_typed_object_wrap((klass), (sval), (data_type))
#define TypedData_Make_Struct(klass, type, data_type, sval) \
    rb_data_typed_object_make((klass), (data_type), (void **)&(sval), sizeof(type))
#define TypedData_Get_Struct(obj, type, data_type, sval) \
    ((sval) = (type *)rb_check_typeddata((VALUE)(obj), (data_type)))

/* ---- blocks from C ----------------------------------------------------- */

typedef VALUE rb_block_call_func(VALUE yielded_arg, VALUE callback_arg, int argc, const VALUE *argv, VALUE blockarg);
typedef rb_block_call_func *rb_block_call_func_t;
VALUE rb_block_call(VALUE obj, ID mid, int argc, const VALUE *argv, rb_block_call_func_t bl_proc, VALUE data2);
VALUE rb_block_call_kw(VALUE obj, ID mid, int argc, const VALUE *argv, rb_block_call_func_t bl_proc, VALUE data2, int kw_splat);
VALUE rb_iterate(VALUE (*it_proc)(VALUE), VALUE data1, rb_block_call_func_t bl_proc, VALUE data2);
VALUE rb_each(VALUE obj);
VALUE rb_proc_new(rb_block_call_func_t func, VALUE callback_arg);
VALUE rb_catch_obj(VALUE tag, rb_block_call_func_t func, VALUE data);
VALUE rb_catch(const char *tag, rb_block_call_func_t func, VALUE data);
NORETURN(void rb_throw_obj(VALUE tag, VALUE val));
NORETURN(void rb_throw(const char *tag, VALUE val));
void rb_gc_mark_locations(const VALUE *start, const VALUE *end);

/* ---- Struct ----------------------------------------------------------- */

VALUE rb_struct_define(const char *name, ...);
VALUE rb_struct_define_under(VALUE outer, const char *name, ...);
VALUE rb_struct_new(VALUE klass, ...);
VALUE rb_struct_alloc(VALUE klass, VALUE values);
VALUE rb_struct_initialize(VALUE self, VALUE values);
VALUE rb_struct_aref(VALUE st, VALUE idx);
VALUE rb_struct_aset(VALUE st, VALUE idx, VALUE val);
VALUE rb_struct_getmember(VALUE st, ID id);
VALUE rb_struct_members(VALUE st);
VALUE rb_struct_s_members(VALUE klass);
VALUE rb_struct_size(VALUE st);
#define RSTRUCT_LEN(st) NUM2LONG(rb_struct_size((VALUE)(st)))
#define RSTRUCT_GET(st, i) rb_struct_aref((VALUE)(st), LONG2NUM(i))
#define RSTRUCT_SET(st, i, v) rb_struct_aset((VALUE)(st), LONG2NUM(i), (v))

/* ---- interpreter ------------------------------------------------------ */

const char *rb_monoruby_ruby_version(void);
void ruby_init(void);
int ruby_native_thread_p(void);
int rb_during_gc(void);
VALUE rb_thread_current(void);
/* Deliver pending interrupts (Thread#raise, Thread#kill, signal traps). */
void rb_thread_check_ints(void);
/* `func(arg)` with fork(2) held off; nothing to hold off here. */
void *rb_thread_prevent_fork(void *(*func)(void *), void *arg);
void rb_thread_register_exiting(void);

/* CRuby's resizable fd_set (`rb_fd_*`), and select(2) with the interpreter
 * released. */
typedef struct {
    int maxfd;
    fd_set *fdset;
} rb_fdset_t;
void rb_fd_init(rb_fdset_t *fds);
void rb_fd_term(rb_fdset_t *fds);
void rb_fd_zero(rb_fdset_t *fds);
void rb_fd_set(int fd, rb_fdset_t *fds);
void rb_fd_clr(int fd, rb_fdset_t *fds);
int rb_fd_isset(int fd, const rb_fdset_t *fds);
void rb_fd_copy(rb_fdset_t *dst, const fd_set *src, int max);
void rb_fd_dup(rb_fdset_t *dst, const rb_fdset_t *src);
#define rb_fd_ptr(f) ((f)->fdset)
#define rb_fd_max(f) ((f)->maxfd)
int rb_thread_fd_select(int max, rb_fdset_t *read, rb_fdset_t *write, rb_fdset_t *except, struct timeval *timeout);
VALUE rb_thread_local_aref(VALUE thread, ID key);
VALUE rb_thread_local_aset(VALUE thread, ID key, VALUE val);
void rb_thread_schedule(void);
/* Ractors are threads under one GVL here, so every extension is safe to use
 * in one: the declaration is accepted and ignored. */
#define HAVE_RB_EXT_RACTOR_SAFE 1
void rb_ext_ractor_safe(bool flag);
#define RB_EXT_RACTOR_SAFE(f) rb_ext_ractor_safe(f)

/* ---- Bignum ----------------------------------------------------------- */

/* The integer API above (`rb_num2ll`, `NUM2ULL`, ...) already takes a
 * Bignum; these are the names C sources use once they know they hold
 * one. The sign macros take any Integer. */
long long rb_big2ll(VALUE big);
unsigned long long rb_big2ull(VALUE big);
long rb_big2long(VALUE big);
unsigned long rb_big2ulong(VALUE big);
double rb_big2dbl(VALUE big);
VALUE rb_big2str(VALUE big, int base);
VALUE rb_dbl2big(double d);
VALUE rb_big_cmp(VALUE x, VALUE y);
VALUE rb_big_eq(VALUE x, VALUE y);
VALUE rb_big_plus(VALUE x, VALUE y);
VALUE rb_big_minus(VALUE x, VALUE y);
VALUE rb_big_mul(VALUE x, VALUE y);
VALUE rb_big_div(VALUE x, VALUE y);
VALUE rb_big_modulo(VALUE x, VALUE y);

/* bignum.c's word packing. Only nails == 0 is supported. */
#define INTEGER_PACK_MSWORD_FIRST 0x01
#define INTEGER_PACK_LSWORD_FIRST 0x02
#define INTEGER_PACK_MSBYTE_FIRST 0x10
#define INTEGER_PACK_LSBYTE_FIRST 0x20
#define INTEGER_PACK_NATIVE_BYTE_ORDER 0x40
#define INTEGER_PACK_2COMP 0x80
#define INTEGER_PACK_FORCE_BIGNUM 0x100
#define INTEGER_PACK_NEGATIVE 0x200
#define INTEGER_PACK_FORCE_GENERIC_IMPLEMENTATION 0x400
#define INTEGER_PACK_BIG_ENDIAN (INTEGER_PACK_MSWORD_FIRST | INTEGER_PACK_MSBYTE_FIRST)
#define INTEGER_PACK_LITTLE_ENDIAN (INTEGER_PACK_LSWORD_FIRST | INTEGER_PACK_LSBYTE_FIRST)
int rb_integer_pack(VALUE val, void *words, size_t numwords, size_t wordsize, size_t nails, int flags);
VALUE rb_big_pow(VALUE x, VALUE y);
VALUE rb_big_and(VALUE x, VALUE y);
VALUE rb_big_or(VALUE x, VALUE y);
VALUE rb_big_xor(VALUE x, VALUE y);
VALUE rb_big_lshift(VALUE x, VALUE y);
VALUE rb_big_rshift(VALUE x, VALUE y);
VALUE rb_big_norm(VALUE x);
int rb_monoruby_integer_positive_p(VALUE i);
#define RBIGNUM_POSITIVE_P(b) rb_monoruby_integer_positive_p((VALUE)(b))
#define RBIGNUM_NEGATIVE_P(b) (!rb_monoruby_integer_positive_p((VALUE)(b)))
#define RBIGNUM_SIGN(b) RBIGNUM_POSITIVE_P(b)
#define BIGNUM_POSITIVE_P(b) RBIGNUM_POSITIVE_P(b)
#define BIGNUM_NEGATIVE_P(b) RBIGNUM_NEGATIVE_P(b)
/* Bytes needed for |val|; `*nlz_bits_ret` gets the leading zero bits of
 * its top byte (CRuby's rb_absint_size). */
size_t rb_absint_size(VALUE val, int *nlz_bits_ret);
int rb_absint_singlebit_p(VALUE val);
/* ---- ALLOCV: a temporary buffer the caller frees with ALLOCV_END ------ */

/* CRuby keeps the buffer in a hidden object stored in `v` so the GC
 * frees it on a longjmp; here it is plain malloc, so a raise between
 * ALLOCV and ALLOCV_END leaks it. */
void *rb_alloc_tmp_buffer(volatile VALUE *store, long len);
void *rb_alloc_tmp_buffer_with_count(volatile VALUE *store, size_t len, size_t count);
void rb_free_tmp_buffer(volatile VALUE *store);
#define RB_ALLOCV(v, n) rb_alloc_tmp_buffer(&(v), (long)(n))
#define RB_ALLOCV_N(type, v, n) ((type *)rb_alloc_tmp_buffer_with_count(&(v), sizeof(type) * (size_t)(n), (size_t)(n)))
#define RB_ALLOCV_END(v) rb_free_tmp_buffer(&(v))
#define ALLOCV(v, n) RB_ALLOCV(v, n)
#define ALLOCV_N(type, v, n) RB_ALLOCV_N(type, v, n)
#define ALLOCV_END(v) RB_ALLOCV_END(v)

/* ---- Proc / IO -------------------------------------------------------- */

int rb_proc_arity(VALUE proc);
VALUE rb_proc_lambda_p(VALUE proc);
VALUE rb_io_write(VALUE io, VALUE str);
VALUE rb_io_flush(VALUE io);
VALUE rb_io_puts(int argc, const VALUE *argv, VALUE io);
VALUE rb_io_print(int argc, const VALUE *argv, VALUE io);
VALUE rb_io_gets(VALUE io);
VALUE rb_io_getbyte(VALUE io);
VALUE rb_io_close(VALUE io);
VALUE rb_io_eof(VALUE io);
VALUE rb_io_binmode(VALUE io);
VALUE rb_io_addstr(VALUE io, VALUE str);
VALUE rb_io_printf(int argc, const VALUE *argv, VALUE io);
VALUE rb_io_get_io(VALUE io);
VALUE rb_io_check_io(VALUE io);
VALUE rb_io_taint_check(VALUE io);
NORETURN(void rb_eof_error(void));
VALUE rb_lastline_get(void);
void rb_lastline_set(VALUE val);
/* CRuby's variables; read from `$/`, `$\`, `$;` at each use here. */
VALUE rb_monoruby_rs(void);
VALUE rb_monoruby_output_rs(void);
VALUE rb_monoruby_fs(void);
VALUE rb_monoruby_default_rs(void);
#define rb_rs (rb_monoruby_rs())
#define rb_output_rs (rb_monoruby_output_rs())
#define rb_fs (rb_monoruby_fs())
#define rb_default_rs (rb_monoruby_default_rs())
VALUE rb_monoruby_output_fs(void);
#define rb_output_fs (rb_monoruby_output_fs())
/* CRuby's `rb_defout` is `rb_stdout`, and `rb_argv` is `ARGV`. */
#define rb_defout rb_stdout
VALUE rb_get_argv(void);
#define rb_argv rb_get_argv()
VALUE rb_str_replace(VALUE str, VALUE str2);
VALUE rb_str_to_interned_str(VALUE str);
#define RB_OBJ_FROZEN_RAW(x) RB_OBJ_FROZEN(x)

/* ---- ctype (ASCII only, as CRuby's rb_is*) ---------------------------- */

static inline int rb_isascii(int c) { return '\0' <= c && c <= '\x7f'; }
static inline int rb_isupper(int c) { return 'A' <= c && c <= 'Z'; }
static inline int rb_islower(int c) { return 'a' <= c && c <= 'z'; }
static inline int rb_isalpha(int c) { return rb_isupper(c) || rb_islower(c); }
static inline int rb_isdigit(int c) { return '0' <= c && c <= '9'; }
static inline int rb_isalnum(int c) { return rb_isalpha(c) || rb_isdigit(c); }
static inline int rb_isxdigit(int c) { return rb_isdigit(c) || ('A' <= c && c <= 'F') || ('a' <= c && c <= 'f'); }
static inline int rb_isblank(int c) { return c == ' ' || c == '\t'; }
static inline int rb_isspace(int c) { return c == ' ' || ('\t' <= c && c <= '\r'); }
static inline int rb_iscntrl(int c) { return ('\0' <= c && c < ' ') || c == '\x7f'; }
static inline int rb_isprint(int c) { return ' ' <= c && c <= '\x7e'; }
static inline int rb_ispunct(int c) { return !rb_isalnum(c) && rb_isprint(c) && c != ' '; }
static inline int rb_isgraph(int c) { return '!' <= c && c <= '\x7e'; }
static inline int rb_tolower(int c) { return rb_isupper(c) ? (c | 0x20) : c; }
static inline int rb_toupper(int c) { return rb_islower(c) ? (c & ~0x20) : c; }
#define ISASCII(c) rb_isascii((unsigned char)(c))
#define ISUPPER(c) rb_isupper((unsigned char)(c))
#define ISLOWER(c) rb_islower((unsigned char)(c))
#define ISALPHA(c) rb_isalpha((unsigned char)(c))
#define ISDIGIT(c) rb_isdigit((unsigned char)(c))
#define ISALNUM(c) rb_isalnum((unsigned char)(c))
#define ISXDIGIT(c) rb_isxdigit((unsigned char)(c))
#define ISBLANK(c) rb_isblank((unsigned char)(c))
#define ISSPACE(c) rb_isspace((unsigned char)(c))
#define ISCNTRL(c) rb_iscntrl((unsigned char)(c))
#define ISPRINT(c) rb_isprint((unsigned char)(c))
#define ISPUNCT(c) rb_ispunct((unsigned char)(c))
#define ISGRAPH(c) rb_isgraph((unsigned char)(c))
#define TOLOWER(c) rb_tolower((unsigned char)(c))
#define TOUPPER(c) rb_toupper((unsigned char)(c))
/* ruby/internal/ctype.h's locale-independent string helpers. */
int st_locale_insensitive_strcasecmp(const char *s1, const char *s2);
int st_locale_insensitive_strncasecmp(const char *s1, const char *s2, size_t n);
unsigned long ruby_strtoul(const char *str, char **endptr, int base);
#define STRCASECMP st_locale_insensitive_strcasecmp
#define STRNCASECMP st_locale_insensitive_strncasecmp
#define STRTOUL ruby_strtoul

/* ruby/missing.h: the layer defines these for a C library without them
 * (glibc before 2.38). A glibc that has them declares them with its
 * exception specification (__THROW), which a redeclaration in C++ has
 * to repeat. Apple's C library has them as fortification macros, which
 * would rewrite a declaration, so there nothing is declared. */
#ifndef __APPLE__
#ifdef __THROW
size_t strlcpy(char *dst, const char *src, size_t size) __THROW;
size_t strlcat(char *dst, const char *src, size_t size) __THROW;
#else
size_t strlcpy(char *dst, const char *src, size_t size);
size_t strlcat(char *dst, const char *src, size_t size);
#endif
#endif

#ifdef __cplusplus
}
#endif

/* CRuby's ruby.h brings st.h in; so do the extensions that use an
 * st_table without including it themselves. */
#include "ruby/st.h"

#ifdef __cplusplus
extern "C" {
#endif
/* The instance variables #instance_variables lists, each handed to
 * `func` with `arg` until it returns ST_STOP. */
void rb_ivar_foreach(VALUE obj, int (*func)(ID name, VALUE val, st_data_t arg), st_data_t arg);
st_index_t rb_ivar_count(VALUE obj);

/* Strings (string.c) */
char *rb_str_subpos(VALUE str, long beg, long *len);
long rb_str_sublen(VALUE str, long pos);
long rb_str_offset(VALUE str, long pos);
void rb_str_update(VALUE dst, long beg, long len, VALUE src);
VALUE rb_str_export(VALUE obj);
VALUE rb_str_export_locale(VALUE obj);
VALUE rb_str_encode_ospath(VALUE path);
void rb_str_free(VALUE str);
int rb_str_comparable(VALUE str1, VALUE str2);
int rb_str_hash_cmp(VALUE str1, VALUE str2);
VALUE rb_str_ellipsize(VALUE str, long len);
VALUE rb_str_scrub(VALUE str, VALUE repl);
VALUE rb_str_succ(VALUE orig);
VALUE rb_usascii_str_new_static(const char *ptr, long len);
VALUE rb_interned_str(const char *ptr, long len);
VALUE rb_interned_str_cstr(const char *ptr);
void rb_invalid_str(const char *str, const char *type);
int rb_uv_to_utf8(char buf[6], unsigned long uv);
int rb_memcicmp(const void *s1, const void *s2, long n);

/* Arrays (array.c) */
void rb_mem_clear(VALUE *buf, long len);
void rb_ary_modify(VALUE ary);
void rb_ary_free(VALUE ary);
VALUE rb_ary_resurrect(VALUE ary);
VALUE rb_ary_rotate(VALUE ary, long rot);
VALUE rb_ary_cmp(VALUE lhs, VALUE rhs);
VALUE rb_ary_replace(VALUE copy, VALUE orig);
VALUE rb_ary_rassoc(VALUE alist, VALUE key);
VALUE rb_ary_each(VALUE ary);

/* Hashes (hash.c) */
typedef VALUE rb_hash_update_func(VALUE newkey, VALUE oldkey, VALUE value);
void rb_hash_bulk_insert(long argc, const VALUE *argv, VALUE hash);
VALUE rb_hash_delete_if(VALUE hash);
VALUE rb_hash_update_by(VALUE hash1, VALUE hash2, rb_hash_update_func *func);

/* Sets (set.c, Ruby 4.0) */
void rb_set_foreach(VALUE set, int (*func)(VALUE element, VALUE arg), VALUE arg);
VALUE rb_set_new(void);
VALUE rb_set_new_capa(size_t capa);
bool rb_set_lookup(VALUE set, VALUE element);
bool rb_set_add(VALUE set, VALUE element);
VALUE rb_set_clear(VALUE set);
bool rb_set_delete(VALUE set, VALUE element);
size_t rb_set_size(VALUE set);

/* Struct / Data (struct.c) */
VALUE rb_struct_alloc_noinit(VALUE klass);
VALUE rb_struct_define_without_accessor(const char *name, VALUE super, rb_alloc_func_t func, ...);
VALUE rb_struct_define_without_accessor_under(VALUE outer, const char *class_name, VALUE super,
                                              rb_alloc_func_t alloc, ...);
VALUE rb_data_define(VALUE super, ...);

/* Numbers (numeric.c, bignum.c, complex.c, rational.c) */
void rb_num_zerodiv(void);
void rb_out_of_int(SIGNED_VALUE num);
void rb_cmperr(VALUE a, VALUE b);
VALUE rb_num_coerce_bit(VALUE lhs, VALUE rhs, ID op);
VALUE rb_num2fix(VALUE val);
short rb_fix2short(VALUE num);
unsigned short rb_fix2ushort(VALUE num);
VALUE rb_fix2str(VALUE val, int base);
VALUE rb_dbl_cmp(double lhs, double rhs);
VALUE rb_check_to_int(VALUE val);
VALUE rb_check_to_float(VALUE val);
int rb_big_sign(VALUE num);
int rb_bigzero_p(VALUE x);
VALUE rb_big_clone(VALUE num);
VALUE rb_big_eql(VALUE lhs, VALUE rhs);
VALUE rb_big_idiv(VALUE x, VALUE y);
VALUE rb_big_divmod(VALUE x, VALUE y);
void rb_big_pack(VALUE val, unsigned long *buf, long num_longs);
VALUE rb_big_unpack(unsigned long *buf, long num_longs);
size_t rb_absint_numwords(VALUE val, size_t word_numbits, size_t *nlz_bits_ret);
VALUE rb_integer_unpack(const void *words, size_t numwords, size_t wordsize, size_t nails, int flags);
VALUE rb_flt_rationalize_with_prec(VALUE flt, VALUE prec);
VALUE rb_flt_rationalize(VALUE flt);
VALUE rb_complex_raw(VALUE real, VALUE imag);
VALUE rb_complex_new_polar(VALUE abs, VALUE arg);
VALUE rb_complex_polar(VALUE abs, VALUE arg);
VALUE rb_complex_real(VALUE z);
VALUE rb_complex_imag(VALUE z);
VALUE rb_complex_plus(VALUE x, VALUE y);
VALUE rb_complex_minus(VALUE x, VALUE y);
VALUE rb_complex_mul(VALUE x, VALUE y);
VALUE rb_complex_div(VALUE x, VALUE y);
VALUE rb_complex_uminus(VALUE z);
VALUE rb_complex_conjugate(VALUE z);
VALUE rb_complex_abs(VALUE z);
VALUE rb_complex_arg(VALUE z);
VALUE rb_complex_pow(VALUE base, VALUE exp);
VALUE rb_dbl_complex_new(double real, double imag);

/* Symbols and IDs (symbol.c) */
int rb_is_const_id(ID id);
int rb_is_global_id(ID id);
int rb_is_instance_id(ID id);
int rb_is_attrset_id(ID id);
int rb_is_class_id(ID id);
int rb_is_local_id(ID id);
int rb_is_junk_id(ID id);
ID rb_id_attrset(ID id);
int rb_symname_p(const char *str);
VALUE rb_sym_all_symbols(void);
void rb_name_error(ID name, const char *fmt, ...);
void rb_name_error_str(VALUE name, const char *fmt, ...);

/* Procs, fibers, threads, exceptions, IO, GC, processes (doc/c_api.md
 * §3.28). */
VALUE rb_proc_call_kw(VALUE proc, VALUE args, int kw_splat);
VALUE rb_proc_call_with_block_kw(VALUE proc, int argc, const VALUE *argv, VALUE passed_proc, int kw_splat);
VALUE rb_method_call(int argc, const VALUE *argv, VALUE method);
VALUE rb_method_call_kw(int argc, const VALUE *argv, VALUE method, int kw_splat);
VALUE rb_method_call_with_block(int argc, const VALUE *argv, VALUE method, VALUE passed_proc);
VALUE rb_method_call_with_block_kw(int argc, const VALUE *argv, VALUE method, VALUE passed_proc, int kw_splat);
VALUE rb_yield_values_kw(int argc, const VALUE *argv, int kw_splat);
VALUE rb_yield_splat_kw(VALUE args, int kw_splat);
VALUE rb_yield_block(RB_BLOCK_CALL_FUNC_ARGLIST(yielded_arg, callback_arg));
VALUE rb_funcallv_public_kw(VALUE recv, ID mid, int argc, const VALUE *argv, int kw_splat);
VALUE rb_eval_cmd_kw(VALUE cmd, VALUE arg, int kw_splat);
int rb_method_basic_definition_p(VALUE klass, ID mid);
VALUE rb_fiber_new(rb_block_call_func_t func, VALUE callback_obj);
VALUE rb_fiber_new_storage(rb_block_call_func_t func, VALUE callback_obj, VALUE storage);
VALUE rb_fiber_current(void);
VALUE rb_fiber_alive_p(VALUE fiber);
VALUE rb_fiber_resume(VALUE fiber, int argc, const VALUE *argv);
VALUE rb_fiber_resume_kw(VALUE fiber, int argc, const VALUE *argv, int kw_splat);
VALUE rb_fiber_yield(int argc, const VALUE *argv);
VALUE rb_fiber_yield_kw(int argc, const VALUE *argv, int kw_splat);
VALUE rb_fiber_transfer(VALUE fiber, int argc, const VALUE *argv);
VALUE rb_fiber_transfer_kw(VALUE fiber, int argc, const VALUE *argv, int kw_splat);
VALUE rb_fiber_raise(VALUE fiber, int argc, const VALUE *argv);
VALUE rb_thread_create(VALUE (*fn)(void *), void *arg);
VALUE rb_thread_main(void);
int rb_thread_alone(void);
VALUE rb_thread_wakeup(VALUE thread);
VALUE rb_thread_wakeup_alive(VALUE thread);
VALUE rb_thread_run(VALUE thread);
VALUE rb_thread_kill(VALUE thread);
VALUE rb_thread_stop(void);
void rb_thread_sleep(int sec);
void rb_thread_sleep_forever(void);
void rb_thread_sleep_deadly(void);
void rb_thread_wait_for(struct timeval time);
int rb_thread_interrupted(VALUE thread);
void rb_thread_fd_close(int fd);
int ruby_thread_has_gvl_p(void);
VALUE rb_make_exception(int argc, const VALUE *argv);
VALUE rb_syserr_new_str(int n, VALUE arg);
NORETURN(void rb_error_frozen(const char *what));
NORETURN(void rb_error_frozen_object(VALUE frozen_obj));
NORETURN(void rb_frozen_error_raise(VALUE frozen_obj, const char *fmt, ...));
NORETURN(void rb_exc_fatal(VALUE mesg));
int rb_errno(void);
int *rb_errno_ptr(void);
void rb_errno_set(int err);
NORETURN(void rb_bug_errno(const char *mesg, int errno_arg));
NORETURN(void rb_interrupt(void));
NORETURN(void rb_exit(int status));
VALUE rb_f_exit(int argc, const VALUE *argv);
VALUE rb_f_abort(int argc, const VALUE *argv);
VALUE rb_f_exec(int argc, const VALUE *argv);
VALUE rb_f_kill(int argc, const VALUE *argv);
VALUE rb_io_closed_p(VALUE io);
VALUE rb_io_ungetc(VALUE io, VALUE c);
VALUE rb_io_ungetbyte(VALUE io, VALUE b);
ssize_t rb_io_bufwrite(VALUE io, const void *buf, size_t size);
int rb_pipe(int *pipes);
FILE *rb_fdopen(int fd, const char *modestr);
size_t rb_gc_count(void);
size_t rb_gc_stat(VALUE key_or_buf);
VALUE rb_gc_latest_gc_info(VALUE key_or_buf);
void rb_gc_adjust_memory_usage(ssize_t diff);
VALUE rb_gc_disable_no_rest(void);
void rb_gc_force_recycle(VALUE obj);
VALUE rb_define_finalizer(VALUE obj, VALUE block);
VALUE rb_undefine_finalizer(VALUE obj);
rb_pid_t rb_waitpid(rb_pid_t pid, int *status, int flags);
void rb_syswait(rb_pid_t pid);
VALUE rb_detach_process(rb_pid_t pid);
rb_pid_t rb_spawn(int argc, const VALUE *argv);
VALUE rb_proc_times(VALUE obj);
VALUE rb_last_status_get(void);
VALUE rb_file_expand_path(VALUE fname, VALUE dname);
VALUE rb_file_absolute_path(VALUE fname, VALUE dname);
VALUE rb_file_s_expand_path(int argc, const VALUE *argv);
VALUE rb_file_s_absolute_path(int argc, const VALUE *argv);
VALUE rb_file_dirname(VALUE fname);
VALUE rb_file_directory_p(VALUE obj, VALUE fname);
VALUE rb_file_size(VALUE file);
const char *ruby_signal_name(int signo);
const char *rb_sourcefile(void);
int rb_sourceline(void);
int rb_frame_method_id_and_class(ID *idp, VALUE *klassp);
void rb_check_inheritable(VALUE super);
#ifdef __cplusplus
}
#endif

/* CRuby's ruby/internal/event.h: the events of TracePoint and of the
 * hooks of ruby/debug.h, with CRuby's bit values. What monoruby raises of
 * them is in doc/tracepoint.md; a TracePoint asking for another is
 * refused when it is enabled (NotImplementedError). */
#define RUBY_EVENT_NONE 0x0000
#define RUBY_EVENT_LINE 0x0001
#define RUBY_EVENT_CLASS 0x0002
#define RUBY_EVENT_END 0x0004
#define RUBY_EVENT_CALL 0x0008
#define RUBY_EVENT_RETURN 0x0010
#define RUBY_EVENT_C_CALL 0x0020
#define RUBY_EVENT_C_RETURN 0x0040
#define RUBY_EVENT_RAISE 0x0080
#define RUBY_EVENT_ALL 0x00ff
#define RUBY_EVENT_A_CALL \
    (RUBY_EVENT_CALL | RUBY_EVENT_B_CALL | RUBY_EVENT_C_CALL)
#define RUBY_EVENT_A_RETURN \
    (RUBY_EVENT_RETURN | RUBY_EVENT_B_RETURN | RUBY_EVENT_C_RETURN)
#define RUBY_EVENT_B_CALL 0x0100
#define RUBY_EVENT_B_RETURN 0x0200
#define RUBY_EVENT_THREAD_BEGIN 0x0400
#define RUBY_EVENT_THREAD_END 0x0800
#define RUBY_EVENT_FIBER_SWITCH 0x1000
#define RUBY_EVENT_SCRIPT_COMPILED 0x2000
#define RUBY_EVENT_RESCUE 0x4000
#define RUBY_EVENT_TRACEPOINT_ALL 0xffff
#define RUBY_EVENT_RESERVED_FOR_INTERNAL_USE 0x030000
#define RUBY_INTERNAL_EVENT_SWITCH 0x040000
#define RUBY_EVENT_SWITCH 0x040000
#define RUBY_INTERNAL_EVENT_NEWOBJ 0x100000
#define RUBY_INTERNAL_EVENT_FREEOBJ 0x200000
#define RUBY_INTERNAL_EVENT_GC_START 0x400000
#define RUBY_INTERNAL_EVENT_GC_END_MARK 0x800000
#define RUBY_INTERNAL_EVENT_GC_END_SWEEP 0x1000000
#define RUBY_INTERNAL_EVENT_GC_ENTER 0x2000000
#define RUBY_INTERNAL_EVENT_GC_EXIT 0x4000000
#define RUBY_INTERNAL_EVENT_OBJSPACE_MASK 0x7f00000
#define RUBY_INTERNAL_EVENT_MASK 0xffff0000
typedef uint32_t rb_event_flag_t;
typedef void (*rb_event_hook_func_t)(rb_event_flag_t evflag, VALUE data,
                                     VALUE self, ID mid, VALUE klass);

/* The overloads a C++ extension needs to pass function pointers cast to
 * CRuby's ANYARGS types, as CRuby's ruby.h provides them. */
#ifdef __cplusplus
#include "ruby/backward/cxxanyargs.hpp"
#endif

/* CRuby's ruby/ruby.h: an extension's Init_<name> calls InitVM(name) to
 * run its InitVM_<name> (io-console's Init_console does). */
#define InitVM(ext) {void InitVM_##ext(void);InitVM_##ext();}

#include "ruby/subst.h"

#endif /* MONORUBY_CAPI_RUBY_RUBY_H */
