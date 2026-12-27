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
  /* a = fold_str, b = fold */
  NARAKU_JIT_STR_FOLD,
  /* a = atomic */
  NARAKU_JIT_ATOMIC_BEGIN,
  NARAKU_JIT_ATOMIC_END,
  /* a = look */
  NARAKU_JIT_LOOK_BEGIN,
  NARAKU_JIT_LOOK_END,
  /* a = target (after the lookaround), b = look */
  NARAKU_JIT_NEG_LOOK_BEGIN,
  /* a = look */
  NARAKU_JIT_NEG_LOOK_END,
  /* a = str */
  NARAKU_JIT_STR_BACK,
  /* a = set */
  NARAKU_JIT_SET_BACK,
  NARAKU_JIT_ANY_BACK,
  NARAKU_JIT_ANY_BUT_NEWLINE_BACK,
  /* a = fold_str, b = fold */
  NARAKU_JIT_STR_FOLD_BACK,
  /* a = group */
  NARAKU_JIT_CAPTURE_END_BACK,
  /* a = groups */
  NARAKU_JIT_BACK_REF,
  /* a = group, b = target */
  NARAKU_JIT_JUMP_IF_SET,
  /* a = repeat */
  NARAKU_JIT_REPEAT_INIT,
  /* a = repeat, b = exit; the body is the second instruction after */
  NARAKU_JIT_REPEAT_GREEDY,
  /* a = repeat, b = exit */
  NARAKU_JIT_REPEAT_RELUCTANT,
  /* a = repeat */
  NARAKU_JIT_LOOP_ENTER,
  /* a = repeat, b = head */
  NARAKU_JIT_REPEAT_END,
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
  /* The body, if every match has the needle of its prefilter (what
     naraku_regex_jit_needle_find looks for), or NULL. Not a fast compile:
     a full one is not replaced, and lives as long as the program. */
  const void* needle_body;
  /* The string of the needle (`a` of the STR that reads it), or
     UINT32_MAX if it is not one literal. */
  uint32_t needle_str;
  /* The most bytes between where a match begins and a needle in it, or
     UINT32_MAX for no bound. */
  uint32_t needle_max_distance;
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
/* The sorted ranges `[first, last]` of set `set` of the current body,
   `*len` of them. */
const uint32_t* naraku_regex_jit_set_ranges(const nk_program_t* prog, uint32_t set, size_t* len);
/* Whether set `set` of the current body has a character >= 0x80. */
bool naraku_regex_jit_set_high(const nk_program_t* prog, uint32_t set);
/* Whether the current body's prefilter is a search of several literals
   (Teddy), which costs 20 ns and more for each candidate it stops at. A
   search of one literal or of sets is asked even among close candidates. */
bool naraku_regex_jit_prefilter_literals(const nk_program_t* prog);

/* Whether that search is slow where its literals' first bytes are
   frequent (more literals than Teddy has buckets, one byte of
   fingerprint). */
bool naraku_regex_jit_prefilter_weak(const nk_program_t* prog);
/* The first position at or after `from` where the needle of `body` (the
   `needle_body` of naraku_regex_jit_info) is, or SIZE_MAX. It reads only
   what does not change in a full body, so the caller needs no lock. */
size_t naraku_regex_jit_needle_find(const void* body, const uint8_t* str, size_t len, size_t from);
/* Peek table `str` of the current body: the ways for each byte, then the end. */
void naraku_regex_jit_peek(const nk_program_t* prog, uint32_t str, uint8_t out[257]);
/* String `str` of the current body. */
const uint8_t* naraku_regex_jit_str(const nk_program_t* prog, uint32_t str, size_t* len);

/* Folded string `str` of the current body (STR_FOLD): the codes the case
   foldings of the characters read must make, joined. */
const uint32_t* naraku_regex_jit_fold_str(const nk_program_t* prog, uint32_t str, size_t* len);
/* Case folding `fold` of the current body for each ASCII character (one
   code each: a body with a folding that is not is not compiled). */
void naraku_regex_jit_fold_ascii(const nk_program_t* prog, uint32_t fold, uint32_t out[128]);

/* The atomic groups, the lookarounds and the counted repetitions a
   compiled body may have. */
#define NARAKU_REGEX_JIT_MAX_ATOMICS 8
#define NARAKU_REGEX_JIT_MAX_LOOKS 8
#define NARAKU_REGEX_JIT_MAX_REPEATS 8

/* Group list `groups` of the current body (BACK_REF): the groups a back
   reference may read, tried in this order. */
const uint32_t* naraku_regex_jit_groups(const nk_program_t* prog, uint32_t groups, size_t* len);
/* Repetition `repeat` of the current body: its bounds (`max` UINT32_MAX
   for none) and whether it checks its iterations for an empty one. */
void naraku_regex_jit_repeat(const nk_program_t* prog, uint32_t repeat, uint32_t* min, uint32_t* max,
                             bool* checks_empty);

/* Results of the prefilter bridge. */
enum {
  /* The body's search mode cannot be driven from outside naraku. */
  NARAKU_REGEX_JIT_PF_UNSUPPORTED = -2,
  /* Hand the call to naraku from the original start. */
  NARAKU_REGEX_JIT_PF_BAIL = -1,
  NARAKU_REGEX_JIT_PF_NONE = 0,
  NARAKU_REGEX_JIT_PF_FOUND = 1,
  /* The next candidate is close to the last try: *matched_at is that
     candidate, not tried yet. */
  NARAKU_REGEX_JIT_PF_DENSE = 2,
};

/*
 * The first position at or after `from` (a character boundary) that the
 * current body's prefilter lets a search from `start` try: FOUND with
 * *pos, NONE when no position can begin a match. No position before it
 * can. Caller holds the program lock.
 *
 * `table` (may be NULL) is the caller's byte filter, 257 flags. A body
 * whose prefilter is slow where its literals' first bytes are frequent
 * (Teddy with more literals than buckets: every such byte is verified
 * against several literals, 50 ns each) is not asked when the filter
 * passes a byte of the next NARAKU_REGEX_JIT_SCOUT ones: DENSE with
 * *pos == from, and the caller's filter picks the candidates.
 */
#define NARAKU_REGEX_JIT_SCOUT 16
int naraku_regex_jit_prefilter_first(const nk_program_t* prog, const uint8_t* str,
    size_t len, size_t start, size_t from, const uint8_t* table, size_t* pos);

/*
 * Search with the current body's prefilter and a compiled anchored entry,
 * from `from` (a character boundary at or after `start`; the positions
 * before it are the caller's). Caller holds the program lock. ctx is
 * initialized once for the original search start and its budget is shared
 * across the tries. FOUND means a match at *matched_at. A candidate less
 * than `near` bytes after where the search resumed (`from`, or the end of
 * the character of the last failed try) is not tried: DENSE with
 * *matched_at the candidate, before which no position can begin a match.
 * The prefilter searches its needle again after each failed try, so the
 * caller's byte filter picks close candidates for less. `dense` says that
 * the caller's filter passed one byte in 64 or more just before `from`:
 * a body whose prefilter is slow there (see above) answers DENSE with
 * *matched_at == from at once.
 *
 * We intentionally do not start a naraku match state or use its memo
 * table. This is a bounded speculation, not a replacement for the DFA.
 */
typedef int64_t (*naraku_regex_jit_entry)(void* ctx, const uint8_t* str,
                                          size_t len, size_t at, size_t* captures);
int naraku_regex_jit_prefilter_search(const nk_program_t* prog,
    naraku_regex_jit_entry entry, void* ctx, const uint8_t* str,
    size_t len, size_t start, size_t from, size_t near, bool dense,
    size_t* captures, size_t* matched_at);

#endif
