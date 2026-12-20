/* See jit_view.h. */
#include "jit_view.h"

#include <stdlib.h>

#include <naraku/internal/engine/engine.h>
#include <naraku/internal/engine/insns.h>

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
  info->num_captures = b->num_captures;
  info->fast_compile = b->fast_compile;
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
        break;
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

void naraku_regex_jit_peek(const nk_program_t* prog, uint32_t str, uint8_t out[257]) {
  const uint8_t* t = ink_str_bytes(prog->body, str);
  for (int c = 0; c < INK_PEEK_SIZE; c++) out[c] = t[c];
}

const uint8_t* naraku_regex_jit_str(const nk_program_t* prog, uint32_t str, size_t* len) {
  *len = prog->body->strs[str].len;
  return ink_str_bytes(prog->body, str);
}
