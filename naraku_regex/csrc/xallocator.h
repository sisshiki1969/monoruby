/* What Rust reads of csrc/xallocator.c: see naraku_xallocator.h. */
#ifndef NARAKU_REGEX_XALLOCATOR_H
#define NARAKU_REGEX_XALLOCATOR_H
#include <stddef.h>
/* The bytes naraku holds on the C heap, process-wide. */
size_t naraku_regex_heap_bytes(void);
/* What the calling thread has allocated of them, less what it has freed. */
ptrdiff_t naraku_regex_thread_heap_bytes(void);
/*
 * Report every change of that count to `hook` from now on: the bytes
 * allocated, or freed as a negative number. It is called on the thread
 * that allocates or frees, with nothing of naraku's locked. Returns the
 * count the hook starts from.
 */
size_t naraku_regex_set_heap_hook(void (*hook)(ptrdiff_t delta));
#endif
