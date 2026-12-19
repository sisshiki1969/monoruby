/* See naraku_onigmo_xcheck.h. */
#define _POSIX_C_SOURCE 199309L
#include "naraku_onigmo_xcheck.h"

#include <stddef.h>
#include <time.h>

/* Set once from Rust before any matching; NULL checks nothing. */
bool (*naraku_regex_interrupt_hook)(void* user_data) = NULL;

uint64_t naraku_regex_clock(void* user_data) {
  (void)user_data;
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec * 1000000000ull + (uint64_t)t.tv_nsec;
}

bool naraku_regex_interrupt(void* user_data) {
  bool (*hook)(void*) = naraku_regex_interrupt_hook;
  return hook != NULL && hook(user_data);
}

#include <naraku/engine.h>

/*
 * The default options of a pattern, `nk_pattern_options_default()`, which is
 * a static inline function bindgen cannot bind: Rust takes them from here, so
 * that they follow naraku's header.
 */
void naraku_regex_pattern_options_default(nk_pattern_options_t* out) {
  *out = nk_pattern_options_default();
}
