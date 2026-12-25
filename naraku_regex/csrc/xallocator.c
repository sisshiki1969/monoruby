/* See naraku_xallocator.h. */
#include "naraku_xallocator.h"
#include "xallocator.h"

#include <stdlib.h>

/* (GCC's and Clang's builtins: C99 has no <stdatomic.h>.) */
static ptrdiff_t heap_bytes = 0;
static void (*heap_hook)(ptrdiff_t delta) = NULL;

/* What this thread allocated, less what it freed. */
static __thread ptrdiff_t thread_bytes = 0;

static void account(ptrdiff_t delta) {
  if (delta == 0) return;
  thread_bytes += delta;
  __atomic_fetch_add(&heap_bytes, delta, __ATOMIC_RELAXED);
  void (*hook)(ptrdiff_t) = __atomic_load_n(&heap_hook, __ATOMIC_RELAXED);
  if (hook != NULL) hook(delta);
}

void* naraku_regex_xmalloc(size_t size) {
  void* ptr = malloc(size);
  if (ptr != NULL) account((ptrdiff_t)size);
  return ptr;
}

void* naraku_regex_xrealloc(void* ptr, size_t new_size, size_t old_size) {
  if (ptr == NULL) old_size = 0;
  void* out = realloc(ptr, new_size);
  /* A failed realloc leaves the old block as it was. */
  if (out != NULL || new_size == 0) account((ptrdiff_t)new_size - (ptrdiff_t)old_size);
  return out;
}

void naraku_regex_xfree(void* ptr, size_t size) {
  if (ptr == NULL) return;
  free(ptr);
  account(-(ptrdiff_t)size);
}

size_t naraku_regex_heap_bytes(void) {
  ptrdiff_t bytes = __atomic_load_n(&heap_bytes, __ATOMIC_RELAXED);
  return bytes < 0 ? 0 : (size_t)bytes;
}

ptrdiff_t naraku_regex_thread_heap_bytes(void) {
  return thread_bytes;
}

size_t naraku_regex_set_heap_hook(void (*hook)(ptrdiff_t delta)) {
  __atomic_store_n(&heap_hook, hook, __ATOMIC_RELAXED);
  return naraku_regex_heap_bytes();
}
