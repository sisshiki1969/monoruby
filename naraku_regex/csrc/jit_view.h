/*
 * A flat view of a naraku program body for monoruby's regexp JIT
 * (naraku_regex/src/jit/): the instructions the JIT knows, renumbered
 * into an enum of its own, and their tables copied out, so that the Rust
 * side needs none of naraku's internal headers.
 */
#ifndef NARAKU_REGEX_JIT_VIEW_H
#define NARAKU_REGEX_JIT_VIEW_H

#include <stddef.h>
#include <stdbool.h>
#include <stdint.h>

#include "naraku.h"

typedef enum {
  NARAKU_JIT_MATCH = 1,
  NARAKU_JIT_FAIL,
  /* a = target */
  NARAKU_JIT_JUMP,
  /* a = target */
  NARAKU_JIT_PUSH,
  /* a = set, b = peek */
  NARAKU_JIT_LOOP_SET,
  /* a = target, b = peek */
  NARAKU_JIT_SPLIT_PEEK,
  /* a = target, b = peek */
  NARAKU_JIT_LOOP_PEEK,
  NARAKU_JIT_NOP,
  /* a = str */
  NARAKU_JIT_STR,
  /* a = set */
  NARAKU_JIT_SET,
  NARAKU_JIT_ANY,
  NARAKU_JIT_ANY_BUT_NEWLINE,
  NARAKU_JIT_BEGIN_LINE,
  NARAKU_JIT_END_LINE,
  NARAKU_JIT_BEGIN_STRING,
  NARAKU_JIT_END_STRING,
  NARAKU_JIT_END_STRING_LOOSE,
  NARAKU_JIT_END_PREVIOUS_MATCH,
  /* a = peek */
  NARAKU_JIT_PEEK,
  /* a = set (the word characters) */
  NARAKU_JIT_WORD_BOUNDARY,
  NARAKU_JIT_NOT_WORD_BOUNDARY,
  /* a = group */
  NARAKU_JIT_CAPTURE_BEGIN,
  NARAKU_JIT_CAPTURE_END,
} naraku_regex_jit_op;

typedef struct {
  uint32_t op;
  uint32_t a;
  uint32_t b;
} naraku_regex_jit_insn;

typedef struct {
  /* The number of instructions; targets are indices into them. */
  size_t num_insns;
  /* Not counting the whole match. */
  size_t num_captures;
  /* Whether the body is the fast compile (the tier before the DFA). */
  bool fast_compile;
  /* A single-byte encoding; otherwise UTF-8 or a kin of it, whose bytes
     0x80..0xBF continue a character. */
  bool single_byte;
} naraku_regex_jit_info;

/*
 * Describes the program's current body: `info`, and the instructions into
 * `out` when it has room for `info->num_insns` of them (call it with
 * `cap` 0 first to learn the count). Returns NULL on success, or a short
 * reason why the body cannot be compiled: an instruction outside the set
 * above, an encoding where a byte < 0x80 may be part of a character, ...
 */
const char* naraku_regex_jit_view(const nk_program_t* prog, naraku_regex_jit_info* info,
                                  naraku_regex_jit_insn* out, size_t cap);
/* Set `set` of the current body as one byte (0 or 1) per ASCII character. */
void naraku_regex_jit_set(const nk_program_t* prog, uint32_t set, uint8_t out[128]);
/* Peek table `str` of the current body: the ways for each byte, then the end. */
void naraku_regex_jit_peek(const nk_program_t* prog, uint32_t str, uint8_t out[257]);
/* String `str` of the current body. */
const uint8_t* naraku_regex_jit_str(const nk_program_t* prog, uint32_t str, size_t* len);

/* Results of the prefilter bridge. */
enum {
  /* The body's search mode cannot be driven from outside naraku. */
  NARAKU_REGEX_JIT_PF_UNSUPPORTED = -2,
  /* Hand the call to naraku from the original start. */
  NARAKU_REGEX_JIT_PF_BAIL = -1,
  NARAKU_REGEX_JIT_PF_NONE = 0,
  NARAKU_REGEX_JIT_PF_FOUND = 1,
};

/*
 * The first position at or after `from` (a character boundary) that the
 * current body's prefilter lets a search from `start` try: FOUND with
 * *pos, NONE when no position can begin a match. No position before it
 * can. Caller holds the program lock.
 */
int naraku_regex_jit_prefilter_first(const nk_program_t* prog, const uint8_t* str,
    size_t len, size_t start, size_t from, size_t* pos);

/*
 * Search with the current body's prefilter and a compiled anchored entry,
 * from `from` (a character boundary at or after `start`; the positions
 * before it are the caller's). Caller holds the program lock. ctx is
 * initialized once for the original search start and its budget is shared
 * across the tries; *tries is how many anchored tries are left, and runs
 * out into BAIL. FOUND means a match at *matched_at.
 *
 * We intentionally do not start a naraku match state or use its memo
 * table. This is a bounded speculation, not a replacement for the DFA.
 */
typedef int64_t (*naraku_regex_jit_entry)(void* ctx, const uint8_t* str,
                                          size_t len, size_t at, size_t* captures);
int naraku_regex_jit_prefilter_search(const nk_program_t* prog,
    naraku_regex_jit_entry entry, void* ctx, const uint8_t* str,
    size_t len, size_t start, size_t from, size_t* tries,
    size_t* captures, size_t* matched_at);

#endif
