/*
 * naraku's allocator hooks (every `src/` file is built with
 * -DNARAKU_XALLOCATOR): libc's allocator, with the bytes counted.
 *
 * A compiled pattern is a few kilobytes of C heap the host's allocator
 * never sees, so a garbage collector that decides when to run from the
 * memory its objects hold would count a Regexp as nothing. The count is
 * kept here (`naraku_regex_heap_bytes`) and each change is reported to a
 * hook the host sets (`naraku_regex_set_heap_hook`). naraku passes the size
 * of a block to every free and realloc, so the count needs no allocator
 * introspection. The blocks are still libc's own: a C extension that frees
 * a region's arrays itself frees what `malloc` returned.
 */
#ifndef NARAKU_XALLOCATOR_H
#define NARAKU_XALLOCATOR_H
#include <stddef.h>
void* naraku_regex_xmalloc(size_t size);
void* naraku_regex_xrealloc(void* ptr, size_t new_size, size_t old_size);
void naraku_regex_xfree(void* ptr, size_t size);
#define NARAKU_XMALLOC(size) naraku_regex_xmalloc(size)
#define NARAKU_XREALLOC_SIZED(ptr, new_size, old_size) naraku_regex_xrealloc((ptr), (new_size), (old_size))
#define NARAKU_XFREE_SIZED(ptr, size) naraku_regex_xfree((ptr), (size))
/* naraku calls only the sized forms; these are what its header requires. */
#define NARAKU_XREALLOC(ptr, size) naraku_regex_xrealloc((ptr), (size), 0)
#define NARAKU_XFREE(ptr) naraku_regex_xfree((ptr), 0)
#endif
