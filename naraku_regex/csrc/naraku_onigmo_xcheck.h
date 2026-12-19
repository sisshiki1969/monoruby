/*
 * The host hooks of naraku's Onigmo-compatible API (src/onigmo/api.c, built
 * with -DNARAKU_ONIGMO_XCHECK): the clock of a `(*timeout=...)` switch, and
 * the interrupt check every matching through that API calls, which is how
 * `Regexp.timeout` reaches a match a C extension started (`rb_reg_prepare_re`
 * + `onig_search`). The check is `naraku_regex_interrupt_hook`, set from Rust
 * (`timeout.rs`) to the same thread-local deadline test the native matchings
 * use.
 */
#ifndef NARAKU_ONIGMO_XCHECK_H
#define NARAKU_ONIGMO_XCHECK_H
#include <stdbool.h>
#include <stdint.h>
uint64_t naraku_regex_clock(void* user_data);
bool naraku_regex_interrupt(void* user_data);
#define NARAKU_ONIGMO_XCLOCK naraku_regex_clock
#define NARAKU_ONIGMO_XINTERRUPT_CHECK naraku_regex_interrupt
#define NARAKU_ONIGMO_XTIMEOUT_NS 0
#endif
