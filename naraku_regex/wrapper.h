/* What bindgen reads: naraku's native API and its Onigmo-compatible API. */
#include "naraku.h"
#include "naraku_onigmo.h"
#include "jit_view.h"
#include "xallocator.h"

extern bool (*naraku_regex_interrupt_hook)(void* user_data);
void naraku_regex_pattern_options_default(nk_pattern_options_t* out);
