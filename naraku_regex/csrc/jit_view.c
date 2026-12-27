/* See jit_view.h. */
#include "jit_view.h"

#include <stdlib.h>

#include <naraku/internal/engine/engine.h>
#include <naraku/internal/engine/insns.h>
#include <naraku/internal/engine/prefilter.h>

static const uint8_t UNITS[] = {
#define N(NAME, name, n, units, k0, k1, k2, s0, s1, s2) units,
  INK_INSNS(N)
#undef N
};

#define NUM_OPS (sizeof(UNITS) / sizeof(UNITS[0]))

/* naraku's program counters are in units of `ink_insn_t`, and an
   instruction takes one or more of them; the view numbers instructions. */
static size_t index_of(const uint32_t* index, size_t pc) { return index[pc]; }

const char* naraku_regex_jit_view(const nk_program_t* prog, naraku_regex_jit_info* info,
                                  naraku_regex_jit_insn* out, size_t cap) {
  /* A native naraku limit must not be bypassed by compiled code.
     The hybrid prefix may return before it ever calls the C prefilter. */
  nk_match_limits_t defaults = nk_match_limits_default();
  if (prog->match_limits.match_timeout_ns != defaults.match_timeout_ns ||
      prog->match_limits.max_match_stack_size != defaults.max_match_stack_size ||
      prog->match_limits.max_memo_table_size != defaults.max_memo_table_size)
    return "limits";
  const ink_program_body_t* b = prog->body;
  const ink_insn_t* in = b->insns;
  /* A byte < 0x80 must be a whole character, so that the code may read
     the subject byte by byte until a byte >= 0x80: a single-byte
     encoding, or UTF-8 and its kin (CESU-8, WTF-8). Shift_JIS, Big5, GBK,
     GB18030 put ASCII bytes inside characters, and EUC finds the head of a
     character only from the start. */
  nk_scheme_flag_t flags = b->scheme_flags;
  if ((flags & NK_SCHEME_FLAG_ASCII_COMPATIBLE) == 0 || (flags & NK_SCHEME_FLAG_SELF_SYNC) == 0 ||
      (flags & (NK_SCHEME_FLAG_FIXED_WIDTH | NK_SCHEME_FLAG_UNICODE_CODES)) == 0)
    return "encoding";
  info->single_byte = (flags & NK_SCHEME_FLAG_FIXED_WIDTH) != 0;
  if (b->has_levels) return "levels";
  if (b->num_atomics > NARAKU_REGEX_JIT_MAX_ATOMICS || b->num_looks > NARAKU_REGEX_JIT_MAX_LOOKS) return "op";
  if (b->num_repeats > NARAKU_REGEX_JIT_MAX_REPEATS) return "op";
  for (size_t k = 0; k < b->num_repeats; k++)
    if (b->repeats[k].max != INK_REPEAT_INFINITE && b->repeats[k].max >= UINT32_MAX) return "op";
  info->num_captures = b->num_captures;
  info->fast_compile = b->fast_compile;
  /* Several literals or sets right at the start of a match tell little
     more than the table of the bytes a match begins with. */
  const ink_prefilter_t* pf = &b->prefilter;
  bool needle = !b->fast_compile && (pf->kind == INK_PREFILTER_LITERAL ||
                                     ((pf->kind == INK_PREFILTER_SETS || pf->kind == INK_PREFILTER_LITERALS) &&
                                      pf->max_distance != 0));
  info->needle_body = needle ? b : NULL;
  info->needle_str = pf->kind == INK_PREFILTER_LITERAL ? pf->str : UINT32_MAX;
  info->needle_max_distance = pf->max_distance;
  size_t n = 0;
  for (size_t pc = 0; pc < b->num_insns;) {
    uint32_t op = ink_insn_op(&in[pc]);
    if (op >= NUM_OPS || UNITS[op] == 0) return "op";
    switch (op) {
      case INK_OP_MATCH: case INK_OP_FAIL: case INK_OP_JUMP: case INK_OP_PUSH: case INK_OP_LOOP_SET:
      case INK_OP_SPLIT_PEEK: case INK_OP_LOOP_PEEK: case INK_OP_MEMO: case INK_OP_STR: case INK_OP_SET:
      case INK_OP_ANY: case INK_OP_ANY_BUT_NEWLINE: case INK_OP_BEGIN_LINE: case INK_OP_END_LINE:
      case INK_OP_BEGIN_STRING: case INK_OP_END_STRING: case INK_OP_END_STRING_LOOSE:
      case INK_OP_END_PREVIOUS_MATCH: case INK_OP_PEEK: case INK_OP_WORD_BOUNDARY: case INK_OP_NOT_WORD_BOUNDARY:
      case INK_OP_CAPTURE_BEGIN: case INK_OP_CAPTURE_END:
      case INK_OP_ATOMIC_BEGIN: case INK_OP_ATOMIC_END: case INK_OP_LOOK_BEGIN: case INK_OP_LOOK_END:
      case INK_OP_NEG_LOOK_BEGIN: case INK_OP_NEG_LOOK_END:
      case INK_OP_SET_BACK: case INK_OP_ANY_BACK: case INK_OP_ANY_BUT_NEWLINE_BACK:
      case INK_OP_CAPTURE_END_BACK: case INK_OP_BACK_REF: case INK_OP_JUMP_IF_SET:
      case INK_OP_REPEAT_INIT: case INK_OP_REPEAT_RELUCTANT: case INK_OP_LOOP_ENTER:
        break;
      case INK_OP_REPEAT_GREEDY:
        /* The body is found as the second instruction after. */
        if (pc + UNITS[op] >= b->num_insns || ink_insn_op(&in[pc + UNITS[op]]) != INK_OP_LOOP_ENTER) return "op";
        break;
      case INK_OP_REPEAT_END: {
        /* An iteration that ends where it began ends the repetition
           only if the groups are as they were when it began (the VM
           reads its trail back). The code takes that for granted, which
           holds when no group is set in the body. */
        if (!b->repeats[ink_insn_slot(&in[pc], INK_ARG_REPEAT_END_REPEAT)].checks_empty) break;
        size_t head = ink_insn_slot(&in[pc], INK_ARG_REPEAT_END_HEAD);
        if (head > pc) return "op";
        for (size_t q = head; q < pc; q += UNITS[ink_insn_op(&in[q])]) {
          uint32_t inner = ink_insn_op(&in[q]);
          if (inner >= NUM_OPS || UNITS[inner] == 0) return "op";
          if (inner == INK_OP_CAPTURE_BEGIN || inner == INK_OP_CAPTURE_END || inner == INK_OP_CAPTURE_END_BACK)
            return "op";
        }
        break;
      }
      case INK_OP_STR_BACK: {
        /* The VM checks that the string read backward begins at the
           head of a character. The position is at the end of one, so
           bytes equal to the literal are whole characters once its
           first byte is not one that continues a character. */
        uint32_t str = ink_insn_slot(&in[pc], INK_ARG_STR_BACK_STR);
        const uint8_t* bytes = ink_str_bytes(b, str);
        if (!info->single_byte && b->strs[str].len != 0 && (bytes[0] & 0xc0) == 0x80) return "op";
        break;
      }
      case INK_OP_STR_FOLD: case INK_OP_STR_FOLD_BACK: {
        /* The code folds a byte < 0x80 by itself, to one code, and each
           code of the literal that a byte < 0x80 folds to is a letter's:
           its two cases and no other byte (naraku splits a literal at
           the characters without case). */
        const uint32_t* ascii = b->folds[ink_insn_slot(&in[pc], INK_ARG_STR_FOLD_FOLD)].ascii;
        if (ascii == NULL) return "op";
        for (int ch = 0; ch < 128; ch++)
          if (ascii[ch] == INK_FOLD_MULTI) return "op";
        const ink_codes_t* fs = &b->fold_strs[ink_insn_slot(&in[pc], INK_ARG_STR_FOLD_STR)];
        for (size_t k = 0; k < fs->len; k++) {
          int first = -1, count = 0;
          for (int ch = 0; ch < 128; ch++) {
            if (ascii[ch] != fs->codes[k]) continue;
            if (count++ == 0) first = ch;
            else if ((first | 0x20) != ch) return "op";
          }
          if (count == 1) return "op";
        }
        break;
      }
      default:
        return "op";
    }
    pc += UNITS[op];
    n++;
  }
  info->num_insns = n;
  if (cap < n) return NULL;
  /* pc -> index, for the targets. */
  uint32_t* index = malloc((b->num_insns + 1) * sizeof(uint32_t));
  if (index == NULL) return "memory";
  n = 0;
  for (size_t pc = 0; pc < b->num_insns; pc += UNITS[ink_insn_op(&in[pc])]) index[pc] = (uint32_t)n++;
  index[b->num_insns] = (uint32_t)n;
  n = 0;
  for (size_t pc = 0; pc < b->num_insns; pc += UNITS[ink_insn_op(&in[pc])]) {
    const ink_insn_t* x = &in[pc];
    naraku_regex_jit_insn* o = &out[n++];
    o->a = o->b = 0;
    switch (ink_insn_op(x)) {
      case INK_OP_MATCH: o->op = NARAKU_JIT_MATCH; break;
      case INK_OP_FAIL: o->op = NARAKU_JIT_FAIL; break;
      case INK_OP_JUMP:
        o->op = NARAKU_JIT_JUMP;
        o->a = (uint32_t)index_of(index, ink_insn_slot(x, INK_ARG_JUMP_TARGET));
        break;
      case INK_OP_PUSH:
        o->op = NARAKU_JIT_PUSH;
        o->a = (uint32_t)index_of(index, ink_insn_slot(x, INK_ARG_PUSH_TARGET));
        break;
      case INK_OP_LOOP_SET:
        o->op = NARAKU_JIT_LOOP_SET;
        o->a = ink_insn_slot(x, INK_ARG_LOOP_SET_SET);
        o->b = ink_insn_slot(x, INK_ARG_LOOP_SET_PEEK);
        break;
      case INK_OP_SPLIT_PEEK:
        o->op = NARAKU_JIT_SPLIT_PEEK;
        o->a = (uint32_t)index_of(index, ink_insn_slot(x, INK_ARG_SPLIT_PEEK_TARGET));
        o->b = ink_insn_slot(x, INK_ARG_SPLIT_PEEK_PEEK);
        break;
      case INK_OP_LOOP_PEEK:
        o->op = NARAKU_JIT_LOOP_PEEK;
        o->a = (uint32_t)index_of(index, ink_insn_slot(x, INK_ARG_LOOP_PEEK_TARGET));
        o->b = ink_insn_slot(x, INK_ARG_LOOP_PEEK_PEEK);
        break;
      case INK_OP_MEMO: o->op = NARAKU_JIT_NOP; break;
      case INK_OP_STR:
        o->op = NARAKU_JIT_STR;
        o->a = ink_insn_slot(x, INK_ARG_STR_STR);
        break;
      case INK_OP_ATOMIC_BEGIN:
        o->op = NARAKU_JIT_ATOMIC_BEGIN;
        o->a = ink_insn_slot(x, INK_ARG_ATOMIC_BEGIN_ATOMIC);
        break;
      case INK_OP_ATOMIC_END:
        o->op = NARAKU_JIT_ATOMIC_END;
        o->a = ink_insn_slot(x, INK_ARG_ATOMIC_END_ATOMIC);
        break;
      case INK_OP_LOOK_BEGIN:
        o->op = NARAKU_JIT_LOOK_BEGIN;
        o->a = ink_insn_slot(x, INK_ARG_LOOK_BEGIN_LOOK);
        break;
      case INK_OP_LOOK_END:
        o->op = NARAKU_JIT_LOOK_END;
        o->a = ink_insn_slot(x, INK_ARG_LOOK_END_LOOK);
        break;
      case INK_OP_NEG_LOOK_BEGIN:
        o->op = NARAKU_JIT_NEG_LOOK_BEGIN;
        o->a = (uint32_t)index_of(index, ink_insn_slot(x, INK_ARG_NEG_LOOK_BEGIN_AFTER));
        o->b = ink_insn_slot(x, INK_ARG_NEG_LOOK_BEGIN_LOOK);
        break;
      case INK_OP_NEG_LOOK_END:
        o->op = NARAKU_JIT_NEG_LOOK_END;
        o->a = ink_insn_slot(x, INK_ARG_NEG_LOOK_END_LOOK);
        break;
      case INK_OP_STR_BACK:
        o->op = NARAKU_JIT_STR_BACK;
        o->a = ink_insn_slot(x, INK_ARG_STR_BACK_STR);
        break;
      case INK_OP_SET_BACK:
        o->op = NARAKU_JIT_SET_BACK;
        o->a = ink_insn_slot(x, INK_ARG_SET_BACK_SET);
        break;
      case INK_OP_ANY_BACK: o->op = NARAKU_JIT_ANY_BACK; break;
      case INK_OP_ANY_BUT_NEWLINE_BACK: o->op = NARAKU_JIT_ANY_BUT_NEWLINE_BACK; break;
      case INK_OP_STR_FOLD_BACK:
        o->op = NARAKU_JIT_STR_FOLD_BACK;
        o->a = ink_insn_slot(x, INK_ARG_STR_FOLD_BACK_STR);
        o->b = ink_insn_slot(x, INK_ARG_STR_FOLD_BACK_FOLD);
        break;
      case INK_OP_CAPTURE_END_BACK:
        o->op = NARAKU_JIT_CAPTURE_END_BACK;
        o->a = ink_insn_slot(x, INK_ARG_CAPTURE_END_BACK_GROUP);
        break;
      case INK_OP_BACK_REF:
        o->op = NARAKU_JIT_BACK_REF;
        o->a = ink_insn_slot(x, INK_ARG_BACK_REF_GROUPS);
        break;
      case INK_OP_JUMP_IF_SET:
        o->op = NARAKU_JIT_JUMP_IF_SET;
        o->a = ink_insn_slot(x, INK_ARG_JUMP_IF_SET_GROUP);
        o->b = (uint32_t)index_of(index, ink_insn_slot(x, INK_ARG_JUMP_IF_SET_TARGET));
        break;
      case INK_OP_REPEAT_INIT:
        o->op = NARAKU_JIT_REPEAT_INIT;
        o->a = ink_insn_slot(x, INK_ARG_REPEAT_INIT_REPEAT);
        break;
      case INK_OP_REPEAT_GREEDY:
        o->op = NARAKU_JIT_REPEAT_GREEDY;
        o->a = ink_insn_slot(x, INK_ARG_REPEAT_GREEDY_REPEAT);
        o->b = (uint32_t)index_of(index, b->repeats[o->a].exit);
        break;
      case INK_OP_REPEAT_RELUCTANT:
        o->op = NARAKU_JIT_REPEAT_RELUCTANT;
        o->a = ink_insn_slot(x, INK_ARG_REPEAT_RELUCTANT_REPEAT);
        o->b = (uint32_t)index_of(index, b->repeats[o->a].exit);
        break;
      case INK_OP_LOOP_ENTER:
        o->op = NARAKU_JIT_LOOP_ENTER;
        o->a = ink_insn_slot(x, INK_ARG_LOOP_ENTER_REPEAT);
        break;
      case INK_OP_REPEAT_END:
        o->op = NARAKU_JIT_REPEAT_END;
        o->a = ink_insn_slot(x, INK_ARG_REPEAT_END_REPEAT);
        o->b = (uint32_t)index_of(index, ink_insn_slot(x, INK_ARG_REPEAT_END_HEAD));
        break;
      case INK_OP_STR_FOLD:
        o->op = NARAKU_JIT_STR_FOLD;
        o->a = ink_insn_slot(x, INK_ARG_STR_FOLD_STR);
        o->b = ink_insn_slot(x, INK_ARG_STR_FOLD_FOLD);
        break;
      case INK_OP_SET:
        o->op = NARAKU_JIT_SET;
        o->a = ink_insn_slot(x, INK_ARG_SET_SET);
        break;
      case INK_OP_ANY: o->op = NARAKU_JIT_ANY; break;
      case INK_OP_ANY_BUT_NEWLINE: o->op = NARAKU_JIT_ANY_BUT_NEWLINE; break;
      case INK_OP_BEGIN_LINE: o->op = NARAKU_JIT_BEGIN_LINE; break;
      case INK_OP_END_LINE: o->op = NARAKU_JIT_END_LINE; break;
      case INK_OP_BEGIN_STRING: o->op = NARAKU_JIT_BEGIN_STRING; break;
      case INK_OP_END_STRING: o->op = NARAKU_JIT_END_STRING; break;
      case INK_OP_END_STRING_LOOSE: o->op = NARAKU_JIT_END_STRING_LOOSE; break;
      case INK_OP_END_PREVIOUS_MATCH: o->op = NARAKU_JIT_END_PREVIOUS_MATCH; break;
      case INK_OP_PEEK:
        o->op = NARAKU_JIT_PEEK;
        o->a = ink_insn_slot(x, INK_ARG_PEEK_PEEK);
        break;
      case INK_OP_WORD_BOUNDARY:
        o->op = NARAKU_JIT_WORD_BOUNDARY;
        o->a = ink_insn_slot(x, INK_ARG_WORD_BOUNDARY_WORD);
        break;
      case INK_OP_NOT_WORD_BOUNDARY:
        o->op = NARAKU_JIT_NOT_WORD_BOUNDARY;
        o->a = ink_insn_slot(x, INK_ARG_NOT_WORD_BOUNDARY_WORD);
        break;
      case INK_OP_CAPTURE_BEGIN:
        o->op = NARAKU_JIT_CAPTURE_BEGIN;
        o->a = ink_insn_slot(x, INK_ARG_CAPTURE_BEGIN_GROUP);
        break;
      case INK_OP_CAPTURE_END:
        o->op = NARAKU_JIT_CAPTURE_END;
        o->a = ink_insn_slot(x, INK_ARG_CAPTURE_END_GROUP);
        break;
    }
  }
  free(index);
  return NULL;
}

void naraku_regex_jit_set(const nk_program_t* prog, uint32_t set, uint8_t out[128]) {
  const ink_code_set_t* s = &prog->body->sets[set];
  for (int c = 0; c < 128; c++) out[c] = (s->ascii[c >> 5] >> (c & 31)) & 1;
}

const uint32_t* naraku_regex_jit_set_ranges(const nk_program_t* prog, uint32_t set, size_t* len) {
  const ink_code_set_t* s = &prog->body->sets[set];
  *len = s->num_ranges;
  return s->ranges;
}

bool naraku_regex_jit_set_high(const nk_program_t* prog, uint32_t set) {
  const ink_code_set_t* s = &prog->body->sets[set];
  /* The ranges are sorted `[first, last]` pairs. */
  return s->num_ranges != 0 && s->ranges[2 * s->num_ranges - 1] >= 0x80;
}

void naraku_regex_jit_peek(const nk_program_t* prog, uint32_t str, uint8_t out[257]) {
  const uint8_t* t = ink_str_bytes(prog->body, str);
  for (int c = 0; c < INK_PEEK_SIZE; c++) out[c] = t[c];
}

const uint32_t* naraku_regex_jit_fold_str(const nk_program_t* prog, uint32_t str, size_t* len) {
  *len = prog->body->fold_strs[str].len;
  return prog->body->fold_strs[str].codes;
}

void naraku_regex_jit_fold_ascii(const nk_program_t* prog, uint32_t fold, uint32_t out[128]) {
  const uint32_t* ascii = prog->body->folds[fold].ascii;
  for (int c = 0; c < 128; c++) out[c] = ascii[c];
}

const uint32_t* naraku_regex_jit_groups(const nk_program_t* prog, uint32_t groups, size_t* len) {
  *len = prog->body->group_lists[groups].len;
  return prog->body->group_lists[groups].nums;
}

void naraku_regex_jit_repeat(const nk_program_t* prog, uint32_t repeat, uint32_t* min, uint32_t* max,
                             bool* checks_empty) {
  const ink_repeat_t* rep = &prog->body->repeats[repeat];
  *min = rep->min;
  *max = rep->max == INK_REPEAT_INFINITE ? UINT32_MAX : (uint32_t)rep->max;
  *checks_empty = rep->checks_empty;
}

const uint8_t* naraku_regex_jit_str(const nk_program_t* prog, uint32_t str, size_t* len) {
  *len = prog->body->strs[str].len;
  return ink_str_bytes(prog->body, str);
}

/* Long searches benefit from naraku's needle search (including Teddy),
 * character boundaries and cached cursor, instead of Rust's byte loop.
 * Close candidates go back to the Rust caller's byte filter. A failed or unsupported speculation
 * is retried with naraku's original start, which retains its memoization
 * and DFA guarantees. */

/* Whether this body's search can be driven from outside the engine:
   SKIP has its own candidate progression. Naraku already handles literals
   (including ASCII sets and runs) and graphemes without a matching engine.
   Do not speculate under a native timeout (the Rust caller checks Ruby's
   scoped timeout). The decision is stable for the lifetime of the body. */
static bool prefilter_supported(const nk_program_t* prog, const ink_program_body_t* b) {
  return !(b->try_next == INK_TRY_NEXT_SKIP || b->match_method == INK_MATCH_LITERAL ||
           b->match_method == INK_MATCH_GRAPHEME || prog->match_limits.match_timeout_ns != 0);
}

/* Sets up the cursor and finds the first candidate at or after `from`.
   Returns NARAKU_REGEX_JIT_PF_* (FOUND with *pos). */
static int prefilter_start(const nk_program_t* prog, const ink_program_body_t* b,
    const uint8_t* str, size_t len, size_t start, size_t from,
    ink_interrupt_state_t* interrupt, ink_prefilter_cursor_t* cur, size_t* pos) {
  if (start > len || from > len) return NARAKU_REGEX_JIT_PF_NONE;
  if (!prefilter_supported(prog, b)) return NARAKU_REGEX_JIT_PF_UNSUPPORTED;
  if (!ink_prefilter_begin(b, len, len, interrupt, cur))
    return NARAKU_REGEX_JIT_PF_NONE;
  nk_scheme_t scheme = b->enc->scheme;
  bool ascii = (b->scheme_flags & NK_SCHEME_FLAG_ASCII_COMPATIBLE) != 0;
  *pos = ink_prefilter_next(b, scheme, ascii, str, len, from, start, cur);
  if (cur->err != NK_SUCCESS) return NARAKU_REGEX_JIT_PF_BAIL;
  if (*pos == SIZE_MAX) return NARAKU_REGEX_JIT_PF_NONE;
  return NARAKU_REGEX_JIT_PF_FOUND;
}

/* Teddy verifies each position whose bytes are in its masks against the
   literals of the buckets hit. With more literals than buckets the masks
   are unions and a bucket holds several literals: with a fingerprint of
   one byte, where first bytes are frequent (`\s+\d` in a text) the search
   runs at 12 ns a byte. A longer fingerprint (`(?:abc|def)[0-9]+` has
   three bytes) keeps it selective. */
static bool prefilter_slow_when_dense(const ink_program_body_t* b) {
  if (b->prefilter.kind != INK_PREFILTER_LITERALS) return false;
  const ink_teddy_t* t = b->prefilter_needle.teddy;
  return t != NULL && !t->single_bytes && t->num_masks == 1 &&
         t->begins[INK_TEDDY_BUCKETS] > INK_TEDDY_BUCKETS;
}

bool naraku_regex_jit_prefilter_literals(const nk_program_t* prog) {
  return ink_program_body(prog)->prefilter.kind == INK_PREFILTER_LITERALS;
}

bool naraku_regex_jit_prefilter_weak(const nk_program_t* prog) {
  return prefilter_slow_when_dense(ink_program_body(prog));
}

size_t naraku_regex_jit_needle_find(const void* body, const uint8_t* str, size_t len, size_t from) {
  /* No interrupt point: the scan is shorter than this. */
  ink_prefilter_cursor_t cur = {.scan_left = SIZE_MAX};
  return ink_needle_find(body, &cur, str, len, from);
}

int naraku_regex_jit_prefilter_first(const nk_program_t* prog, const uint8_t* str,
    size_t len, size_t start, size_t from, const uint8_t* table, size_t* pos) {
  const ink_program_body_t* b = ink_program_body(prog);
  if (table != NULL && from <= len && prefilter_slow_when_dense(b) &&
      prefilter_supported(prog, b)) {
    size_t end = len - from > NARAKU_REGEX_JIT_SCOUT ? from + NARAKU_REGEX_JIT_SCOUT : len;
    /* No early exit: 16 loads cost less than a branch that is hard to
       predict. */
    unsigned hit = 0;
    for (size_t i = from; i < end; i++) hit |= table[str[i]];
    if (hit) {
      *pos = from;
      return NARAKU_REGEX_JIT_PF_DENSE;
    }
  }
  ink_interrupt_state_t interrupt = {0};
  ink_prefilter_cursor_t cur;
  return prefilter_start(prog, b, str, len, start, from, &interrupt, &cur, pos);
}

int naraku_regex_jit_prefilter_search(const nk_program_t* prog,
    naraku_regex_jit_entry entry, void* ctx, const uint8_t* str,
    size_t len, size_t start, size_t from, size_t near, bool dense,
    size_t* captures, size_t* matched_at) {
  const ink_program_body_t* b = ink_program_body(prog);
  if (dense && from <= len && prefilter_slow_when_dense(b) && prefilter_supported(prog, b)) {
    *matched_at = from;
    return NARAKU_REGEX_JIT_PF_DENSE;
  }
  ink_interrupt_state_t interrupt = {0};
  ink_prefilter_cursor_t cur;
  size_t pos;
  int r = prefilter_start(prog, b, str, len, start, from, &interrupt, &cur, &pos);
  if (r != NARAKU_REGEX_JIT_PF_FOUND) return r;
  nk_scheme_t scheme = b->enc->scheme;
  bool ascii = (b->scheme_flags & NK_SCHEME_FLAG_ASCII_COMPATIBLE) != 0;
  size_t resumed = from;
  for (;;) {
    if (cur.err != NK_SUCCESS) return NARAKU_REGEX_JIT_PF_BAIL;
    if (pos == SIZE_MAX) return NARAKU_REGEX_JIT_PF_NONE;
    if (pos - resumed < near) {
      *matched_at = pos;
      return NARAKU_REGEX_JIT_PF_DENSE;
    }
    int64_t result = entry(ctx, str, len, pos, captures);
    if (result == 1) {
      *matched_at = pos;
      return NARAKU_REGEX_JIT_PF_FOUND;
    }
    if (result != 0) return NARAKU_REGEX_JIT_PF_BAIL;
    if (ink_prefilter_only_try(b, &cur, pos, start) || pos >= len)
      return NARAKU_REGEX_JIT_PF_NONE;
    /* Just like VM TRY_NEXT: advance by a character, not a byte,
       then keep using the same cursor and its cached needle. */
    size_t next = ink_char_end(scheme, ascii, str, len, pos);
    if (next <= pos || next > len) return NARAKU_REGEX_JIT_PF_BAIL;
    resumed = next;
    pos = ink_prefilter_next_try(b, scheme, ascii, str, len, next, start, &cur);
  }
}
