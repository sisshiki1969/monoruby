/*
 * ruby/ractor.h — Ractor-local storage, and what an extension asks about
 * shareable objects.
 *
 * monoruby's Ractors are threads under one GVL and isolate nothing
 * (builtins/ractor.rb), but each has storage of its own.
 */
#ifndef MONORUBY_CAPI_RUBY_RACTOR_H
#define MONORUBY_CAPI_RUBY_RACTOR_H 1

#include "ruby/ruby.h"

#ifdef __cplusplus
extern "C" {
#endif

/* What a pointer in the storage is: `mark` marks the objects it refers to,
 * `free` is called with it when its Ractor is collected (not for the main
 * one, which lives as long as the process). Either may be NULL. */
struct rb_ractor_local_storage_type {
    void (*mark)(void *ptr);
    void (*free)(void *ptr);
};

typedef struct rb_ractor_local_key_struct *rb_ractor_local_key_t;

/* A pointer to free with `ruby_xfree`. */
extern const struct rb_ractor_local_storage_type rb_ractor_local_storage_type_free;
#define RB_RACTOR_LOCAL_STORAGE_TYPE_FREE (&rb_ractor_local_storage_type_free)

/* A key for a VALUE: nil until it is set. */
rb_ractor_local_key_t rb_ractor_local_storage_value_newkey(void);
VALUE rb_ractor_local_storage_value(rb_ractor_local_key_t key);
bool rb_ractor_local_storage_value_lookup(rb_ractor_local_key_t key, VALUE *val);
void rb_ractor_local_storage_value_set(rb_ractor_local_key_t key, VALUE val);

/* A key for a pointer: NULL until it is set. */
rb_ractor_local_key_t rb_ractor_local_storage_ptr_newkey(const struct rb_ractor_local_storage_type *type);
void *rb_ractor_local_storage_ptr(rb_ractor_local_key_t key);
void rb_ractor_local_storage_ptr_set(rb_ractor_local_key_t key, void *ptr);

/* The class, loaded by its first use: an expression, not a variable. */
#define rb_cRactor rb_path2class("Ractor")

/* $stdin, $stdout and $stderr, which all Ractors share. */
VALUE rb_ractor_stdin(void);
VALUE rb_ractor_stdout(void);
VALUE rb_ractor_stderr(void);
void rb_ractor_stdin_set(VALUE io);
void rb_ractor_stdout_set(VALUE io);
void rb_ractor_stderr_set(VALUE io);

/* Ractor.make_shareable(obj), and with `copy: true`. */
VALUE rb_ractor_make_shareable(VALUE obj);
VALUE rb_ractor_make_shareable_copy(VALUE obj);
bool rb_ractor_shareable_p_continue(VALUE obj);

static inline bool
rb_ractor_shareable_p(VALUE obj)
{
    return RB_SPECIAL_CONST_P(obj) || rb_ractor_shareable_p_continue(obj);
}

/* There is no flag for it: what is shareable is found by looking, and
 * declaring an object shareable does nothing. */
#define RB_OBJ_SHAREABLE_P(obj) rb_ractor_shareable_p(obj)
#define RB_OBJ_SET_SHAREABLE(obj) (obj)
#define RB_OBJ_SET_FROZEN_SHAREABLE(obj) rb_obj_freeze(obj)

#ifdef __cplusplus
}
#endif

#endif /* MONORUBY_CAPI_RUBY_RACTOR_H */
