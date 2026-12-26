#ifndef RUBY_ATOMIC_H
#define RUBY_ATOMIC_H 1
/* CRuby's ruby/atomic.h: atomic operations on a `rb_atomic_t`, a size_t, a
 * pointer or a VALUE. Every compiler the layer builds with (gcc, clang) has
 * the __atomic builtins, so this is that branch of CRuby's header alone, with
 * its sequentially consistent ordering.
 *
 * They are inline functions, as in CRuby, so that an operand is converted to
 * the type of the variable and evaluated once. */
#include <stddef.h>
#include "ruby/ruby.h"

typedef unsigned int rb_atomic_t;

#define RBIMPL_ATOMIC_RELAXED __ATOMIC_RELAXED
#define RBIMPL_ATOMIC_ACQUIRE __ATOMIC_ACQUIRE
#define RBIMPL_ATOMIC_RELEASE __ATOMIC_RELEASE
#define RBIMPL_ATOMIC_ACQ_REL __ATOMIC_ACQ_REL
#define RBIMPL_ATOMIC_SEQ_CST __ATOMIC_SEQ_CST

/* The operations on `type`, as rbimpl_<name>_{fetch_add,load,...}. */
#define RBIMPL_ATOMIC_DEFINE(name, type) \
    static inline type \
    rbimpl_##name##_exchange(volatile type *ptr, type val) \
    { \
        return __atomic_exchange_n(ptr, val, __ATOMIC_SEQ_CST); \
    } \
    static inline type \
    rbimpl_##name##_load(volatile type *ptr) \
    { \
        return __atomic_load_n(ptr, __ATOMIC_SEQ_CST); \
    } \
    static inline void \
    rbimpl_##name##_store(volatile type *ptr, type val) \
    { \
        __atomic_store_n(ptr, val, __ATOMIC_SEQ_CST); \
    } \
    /* What was there before, whether or not it was replaced. */ \
    static inline type \
    rbimpl_##name##_cas(volatile type *ptr, type oldval, type newval) \
    { \
        __atomic_compare_exchange_n(ptr, &oldval, newval, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST); \
        return oldval; \
    }

#define RBIMPL_ATOMIC_DEFINE_ARITH(name, type) \
    static inline type \
    rbimpl_##name##_fetch_add(volatile type *ptr, type val) \
    { \
        return __atomic_fetch_add(ptr, val, __ATOMIC_SEQ_CST); \
    } \
    static inline type \
    rbimpl_##name##_fetch_sub(volatile type *ptr, type val) \
    { \
        return __atomic_fetch_sub(ptr, val, __ATOMIC_SEQ_CST); \
    }

typedef void *rbimpl_atomic_voidp;

RBIMPL_ATOMIC_DEFINE(atomic, rb_atomic_t)
RBIMPL_ATOMIC_DEFINE_ARITH(atomic, rb_atomic_t)
RBIMPL_ATOMIC_DEFINE(atomic_size, size_t)
RBIMPL_ATOMIC_DEFINE_ARITH(atomic_size, size_t)
RBIMPL_ATOMIC_DEFINE(atomic_value, VALUE)
RBIMPL_ATOMIC_DEFINE(atomic_ptr, rbimpl_atomic_voidp)

static inline void
rbimpl_atomic_or(volatile rb_atomic_t *ptr, rb_atomic_t val)
{
    __atomic_or_fetch(ptr, val, __ATOMIC_SEQ_CST);
}

#undef RBIMPL_ATOMIC_DEFINE
#undef RBIMPL_ATOMIC_DEFINE_ARITH

/* The operations that answer nothing in CRuby answer nothing here. */
#define RUBY_ATOMIC_FETCH_ADD(var, val) rbimpl_atomic_fetch_add(&(var), (val))
#define RUBY_ATOMIC_FETCH_SUB(var, val) rbimpl_atomic_fetch_sub(&(var), (val))
#define RUBY_ATOMIC_OR(var, val) rbimpl_atomic_or(&(var), (val))
#define RUBY_ATOMIC_EXCHANGE(var, val) rbimpl_atomic_exchange(&(var), (val))
#define RUBY_ATOMIC_CAS(var, oldval, newval) rbimpl_atomic_cas(&(var), (oldval), (newval))
#define RUBY_ATOMIC_LOAD(var) rbimpl_atomic_load(&(var))
#define RUBY_ATOMIC_SET(var, val) rbimpl_atomic_store(&(var), (val))
#define RUBY_ATOMIC_ADD(var, val) ((void)rbimpl_atomic_fetch_add(&(var), (val)))
#define RUBY_ATOMIC_SUB(var, val) ((void)rbimpl_atomic_fetch_sub(&(var), (val)))
#define RUBY_ATOMIC_INC(var) RUBY_ATOMIC_ADD(var, 1)
#define RUBY_ATOMIC_DEC(var) RUBY_ATOMIC_SUB(var, 1)

#define RUBY_ATOMIC_SIZE_FETCH_ADD(var, val) rbimpl_atomic_size_fetch_add(&(var), (val))
#define RUBY_ATOMIC_SIZE_EXCHANGE(var, val) rbimpl_atomic_size_exchange(&(var), (val))
#define RUBY_ATOMIC_SIZE_CAS(var, oldval, newval) rbimpl_atomic_size_cas(&(var), (oldval), (newval))
#define RUBY_ATOMIC_SIZE_ADD(var, val) ((void)rbimpl_atomic_size_fetch_add(&(var), (val)))
#define RUBY_ATOMIC_SIZE_SUB(var, val) ((void)rbimpl_atomic_size_fetch_sub(&(var), (val)))
#define RUBY_ATOMIC_SIZE_INC(var) RUBY_ATOMIC_SIZE_ADD(var, 1)
#define RUBY_ATOMIC_SIZE_DEC(var) RUBY_ATOMIC_SIZE_SUB(var, 1)
/* CRuby 4.1's. */
#define RUBY_ATOMIC_SIZE_LOAD(var) rbimpl_atomic_size_load(&(var))

/* `var` is a pointer of any type; the answers are `void *`. */
#define RUBY_ATOMIC_PTR_EXCHANGE(var, val) \
    rbimpl_atomic_ptr_exchange((void *volatile *)&(var), (void *)(val))
#define RUBY_ATOMIC_PTR_LOAD(var) rbimpl_atomic_ptr_load((void *volatile *)&(var))
#define RUBY_ATOMIC_PTR_SET(var, val) \
    rbimpl_atomic_ptr_store((void *volatile *)&(var), (void *)(val))
#define RUBY_ATOMIC_PTR_CAS(var, oldval, newval) \
    rbimpl_atomic_ptr_cas((void *volatile *)&(var), (void *)(oldval), (void *)(newval))

#define RUBY_ATOMIC_VALUE_SET(var, val) rbimpl_atomic_value_store(&(var), (val))
#define RUBY_ATOMIC_VALUE_EXCHANGE(var, val) rbimpl_atomic_value_exchange(&(var), (val))
#define RUBY_ATOMIC_VALUE_CAS(var, oldval, newval) \
    rbimpl_atomic_value_cas(&(var), (oldval), (newval))
#endif
