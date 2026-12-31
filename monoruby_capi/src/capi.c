/*
 * capi.c — CRuby's C API over monoruby's extension ABI.
 *
 * Linked into every extension built against monoruby_capi/include. The
 * interpreter finds `monoruby_capi_init` in the loaded library, hands it
 * a context and the extension's `Init_<name>`, and from then on every
 * method the extension defines is entered through `capi_dispatch`.
 *
 * Three pieces of state make the CRuby model work on top of an ABI whose
 * functions take an explicit context and return errors:
 *
 *   - The current frame (`capi_cur`, per OS thread, in `struct
 *     capi_thread`): the context of the
 *     Ruby call that entered C, the block it was given, and a jmp_buf.
 *     Every Ruby->C entry (`capi_dispatch`, `monoruby_capi_init`) and
 *     every `rb_protect` pushes one. A function that calls back into
 *     Ruby clears `capi_cur` for the call and restores it afterwards
 *     (`frame_leave`, `frame_return`): what runs meanwhile may be another
 *     fiber, or a C function of this extension called through a pointer.
 *   - Exceptions: an API call that fails leaves the error pending in the
 *     interpreter and `capi_unwind` longjmps to the innermost frame. Only
 *     frames of C code are crossed; `capi_dispatch` then
 *     returns MR_UNDEF with the error still pending, and `rb_protect`
 *     takes it as an exception object.
 *   - Rooting: every heap VALUE the layer hands to C is pushed on the
 *     interpreter's temp stack, which the interpreter truncates when the
 *     extension method returns. That keeps alive whatever C holds in
 *     locals — CRuby gets the same from scanning the C stack.
 *
 * And one representation rule: a VALUE in C has CRuby's bit layout
 * (ruby/ruby.h), an MrValue the interpreter's. The two agree on Fixnums,
 * flonums and heap pointers and differ on nil / true / false / undef and
 * on static Symbols, so every value crossing the ABI goes through `M()`
 * (to the interpreter) or `R()` (from it): the arguments and results of
 * every `api->` call, the arguments and result of every C function the
 * interpreter calls (`capi_dispatch`, `block_dispatch`, the native
 * `mark`s), and the elements behind `RARRAY_CONST_PTR`, which are a
 * converted copy owned by the current Ruby call. Only MrValues the layer
 * never shows to C (block handles, native-object ids) stay as they are.
 */
/* This file calls libc's snprintf / vsnprintf itself (ruby/subst.h). */
#define RUBY_DONT_SUBST 1
#include "ruby.h"
#include "ruby/encoding.h"
#include "ruby/io.h"
#include "ruby/ractor.h"
#include "ruby/thread.h"
#include "ruby/util.h"
#include "ruby/vm.h"
#include "monoruby_ext.h"

#include <errno.h>
#include <math.h>
#include <pthread.h>
#include <setjmp.h>
#include <string.h>
#include <stdio.h>

/* The header's convenience macros would rename the definitions below. */
#undef rb_define_method
#undef rb_define_private_method
#undef rb_define_protected_method
#undef rb_define_singleton_method
#undef rb_define_module_function
#undef rb_define_global_function
#undef rb_define_method_id
#undef rb_hash_foreach
#undef rb_check_arity

#define CAPI_NORETURN __attribute__((__noreturn__))

/* ---------------------------------------------------------------------
 * State
 * --------------------------------------------------------------------- */

static const MrApi *api;

/* Whether the running monoruby fills the appended table entry `member`
 * (entries are only ever appended; `size` says how far the table goes). */
#define HAVE_API(member) (api->size >= offsetof(MrApi, member) + sizeof(api->member))

/* The builtin calls (builtin_block_kw, below). */
static VALUE builtin_block_kw(VALUE owner, ID mid, VALUE recv, int argc, const VALUE *argv,
                              MrValue block, int kw_splat);
static VALUE builtin_callv(VALUE owner, ID mid, VALUE recv, int argc, const VALUE *argv);
static VALUE builtin_call(VALUE owner, ID mid, VALUE recv, int n, ...);
static VALUE builtin_calls(ID mid, VALUE recv, int n, ...);
static VALUE builtin_callc(ID mid, VALUE recv, int n, ...);
/* The ID of a literal name, interned once. */
#define CID(name) __extension__({ static ID cid_; if (!cid_) cid_ = rb_intern(name); cid_; })
/* `rb_funcall(recv, rb_intern(name), n, ...)`, as the builtin `owner`
 * defines (builtin_block_kw). */
#define BCALL(owner, name, recv, ...) builtin_call((owner), CID(name), (recv), __VA_ARGS__)
#define BCALLV(owner, name, recv, argc, argv) builtin_callv((owner), CID(name), (recv), (argc), (argv))
#define BCALLS(name, recv, ...) builtin_calls(CID(name), (recv), __VA_ARGS__)
#define BCALLVS(name, recv, argc, argv) builtin_callv((recv), CID(name), (recv), (argc), (argv))
#define BCALLC(name, recv, ...) builtin_callc(CID(name), (recv), __VA_ARGS__)
#define BCALLVC(name, recv, argc, argv) builtin_callv(rb_obj_class(recv), CID(name), (recv), (argc), (argv))
/* With a block (MR_UNDEF: none) and keywords (rb_funcallv_kw's kw_splat). */
#define BCALLK(owner, name, recv, argc, argv, block, kw_splat) \
    builtin_block_kw((owner), CID(name), (recv), (argc), (argv), (block), (kw_splat))
/* A proc as a block argument: nil passes none. */
#define PROC_BLOCK(procval) (NIL_P(procval) ? MR_UNDEF : M(procval))

struct capi_buf {
    struct capi_buf *next;
    char data[];
};

/*
 * The elements of an Array as VALUEs, for RARRAY_CONST_PTR: a converted
 * copy, refreshed on every request and owned by the Ruby call. A call
 * holds up to CAPI_ARY_SLOTS such copies at once (one per distinct
 * Array, least recently taken replaced), so pointers into a few Arrays
 * can be live together, as they are in CRuby.
 */
#define CAPI_ARY_SLOTS 8
struct capi_ary_slot {
    MrValue ary;
    VALUE *buf;
    size_t cap;
    /* How many of buf's entries hold values from an earlier fill: each
     * of those was rooted then, in the owning call's temp stack, which
     * outlives the slot. */
    size_t len;
};

struct capi_method;

struct capi_frame {
    MrContext *ctx;
    MrValue block;
    struct capi_frame *prev;
    /* The method a dispatch frame runs (`rb_frame_this_func`); NULL for
     * the other frames. */
    const struct capi_method *method;
    /* The frame of the Ruby call this one belongs to (itself for a
     * dispatch frame); it owns the C strings and the Array copies
     * handed out during the call. */
    struct capi_frame *owner;
    /* A dispatch frame's receiver and its Data record, once data_of has
     * looked it up: self is alive for the whole call, so the record
     * cannot change under it. */
    VALUE self_val;
    struct capi_data *self_data;
    struct capi_buf *bufs;
    /* Only ary[0 .. ary_init) is initialized: most calls hand out no
     * Array pointer, and the frame is set up on every dispatch. */
    struct capi_ary_slot ary[CAPI_ARY_SLOTS];
    unsigned ary_init;
    unsigned ary_next;
    jmp_buf jb;
};

/*
 * The layer's state of one OS thread. All of it is behind `capi_tp`, the
 * only `__thread` variable of the layer, so that an extension's TLS block
 * is one pointer: glibc gives the modules it `dlopen`s 512 bytes of static
 * TLS between them (`glibc.rtld.optional_static_tls`), and a module whose
 * block does not fit in what is left has *every* `__thread` access
 * resolved by `_dl_tlsdesc_dynamic` (18 instructions) instead of
 * `_dl_tlsdesc_return` (3). Each extension links its own copy of this
 * file; with the 144 bytes the variables took one by one, only the first
 * three extensions a process loaded were on the fast path, and a call
 * into any later one was ~5% slower (#2623). At 8 bytes, 64 are.
 *
 * `capi_tp` starts out pointing at `capi_thread_none`, the state of a
 * thread that has not entered the layer, shared and read-only: reading a
 * field needs no test for "no state yet". A thread gets a state of its
 * own (`capi_own`) where it may first write one: at the entries from the
 * interpreter, which set `cur`, in `ambient_frame`, and at the writes of
 * the other fields (the marker of a collection can be set on a thread
 * new to this extension). Only the writes that put back `cur` and the
 * list of `ios` after a call go through `capi_tp` like a read: the
 * thread has a frame there. A write that got that wrong lands in
 * read-only memory rather than in the state all new threads share.
 */
struct capi_io;
struct capi_ambient;
/* Freed `struct capi_io`s kept for the next GetOpenFile (one per C
 * method call on a socket). */
#define CAPI_IO_SPARE 4
struct capi_thread {
    /* The innermost frame. */
    struct capi_frame *cur;
    /* The `struct rb_io`s handed out by GetOpenFile / MakeOpenFile and
     * not yet written back (capi.c, "rb_io_t"). */
    struct capi_io *ios;
    /* The block `rb_iterate` leaves for the first method its function
     * calls (`funcall_inline`); MR_UNDEF: none. */
    MrValue pass_block;
    /* The marker of the GC mark callback that is running. */
    MrMarker *marker;
    /* The frame this extension's `Init_` runs on, while it runs: a C API
     * call whose Ruby call is that frame comes from `Init_` itself,
     * called from no Ruby method of the extension (`source_location`).
     * Each extension links its own copy of the layer, so this is its
     * own. */
    struct capi_frame *init_frame;
    /* The value of a pending `rb_iter_break_value`. */
    VALUE break_value;
    /* What `rb_ruby_verbose_ptr` / `rb_ruby_debug_ptr` point at. */
    VALUE verbose, debug;
    int io_nspare;
    struct capi_io *io_spare[CAPI_IO_SPARE];
    /* What `rb_monoruby_rfile` points at. */
    struct RFile rfile;
    /* The string `rb_sourcefile` returned last. */
    char *sourcefile;
    /* The frames of functions called through a pointer, newest first, and
     * one that is free (ambient_frame). */
    struct capi_ambient *ambient, *ambient_spare;
};

static const struct capi_thread capi_thread_none;
static __thread struct capi_thread *capi_tp = (struct capi_thread *)&capi_thread_none;

static struct capi_thread *capi_thread_new(void) __attribute__((__noinline__, __cold__));

/* The state of this thread, for writing. */
static inline struct capi_thread *
capi_own(void)
{
    struct capi_thread *t = capi_tp;
    if (__builtin_expect(t == &capi_thread_none, 0))
        t = capi_thread_new();
    return t;
}

#define capi_cur (capi_tp->cur)
#define capi_ios (capi_tp->ios)
#define capi_marker (capi_tp->marker)
#define init_frame (capi_tp->init_frame)

static void io_out_all(void);
static void io_in_all(void);
static void io_release(struct capi_frame *f);

/* Out of line and cold: `frame()` is inlined into most of the layer, and
 * its callers should not pay for this call in their prologue. */
static struct capi_frame *ambient_frame(void) __attribute__((__noinline__, __cold__));

static struct capi_frame *
frame(void)
{
    if (__builtin_expect(!capi_cur, 0))
        return ambient_frame();
    return capi_cur;
}

static MrContext *
ctx(void)
{
    return frame()->ctx;
}

/* A frame about to be pushed, under the current one. `owner` NULL makes
 * it its own (a Ruby call entering C); a frame opened inside a call
 * (rb_protect) passes that call's. */
static void
frame_init(struct capi_frame *fr, MrContext *c, MrValue block,
           const struct capi_method *method, struct capi_frame *owner)
{
    fr->ctx = c;
    fr->block = block;
    fr->prev = capi_cur;
    fr->owner = owner ? owner : fr;
    fr->method = method;
    fr->bufs = NULL;
    fr->self_val = Qundef;
    fr->self_data = NULL;
    fr->ary_init = 0;
    fr->ary_next = 0;
}

/*
 * A function called through a pointer (below) runs under a frame of the
 * extension that called it, which is that extension's current one all the
 * while: it cannot know that its C code has called another's. So it is this
 * side that takes it away while it does not run on top of the stack - Ruby
 * code runs, maybe on another fiber, or a frame of this extension has been
 * pushed - and puts it back. Hence no more than one extension has a current
 * frame in the running call.
 */
struct capi_hidden {
    const MrLayer *layer;
    void *frame;
};

static __attribute__((noinline, cold)) void
hide_caller(struct capi_hidden *h)
{
    h->layer = HAVE_API(running_layer) ? api->running_layer(__builtin_frame_address(0)) : NULL;
    if (h->layer) {
        h->frame = h->layer->cur();
        h->layer->set_cur(NULL);
    }
}

static __attribute__((noinline, cold)) void
show_caller(const struct capi_hidden *h)
{
    if (h->layer)
        h->layer->set_cur(h->frame);
}

/*
 * The frame of a C function of this extension that was called through a
 * pointer on a Ruby thread, by Fiddle (an ffi callback handed to
 * `Fiddle::Function`) or by a method of another extension: no Ruby call
 * of this copy of the layer is under it, so there is no frame, but the
 * interpreter can be called through the context of the call that is
 * (`foreign_ctx`). It is not made `capi_cur`: nothing says when the
 * function returns, so it is looked up again on every API call made
 * outside a frame (and `frame_restore` does not make it that either). It
 * is one frame for the whole of the call it is found through, which the
 * interpreter ends when that call returns (`foreign_return`): such calls
 * nest, and a frame's buffers must outlive those of the inner ones.
 *
 * There is no `setjmp` for this frame, so an exception never comes to it:
 * it goes to the frame, of whatever extension, that the function was
 * called under, or to Fiddle's call (`capi_unwind`).
 *
 * The frame is not part of `struct capi_thread` but allocated: it is
 * ~600 bytes, and few threads ever need one. `fr.prev` is the frame
 * itself, by which `frame_restore` knows it.
 */
struct capi_ambient {
    struct capi_frame fr;
    /* While Ruby code that the function called runs. */
    struct capi_hidden hidden;
    MrContext c;
    uint64_t serial;
    struct capi_ambient *next;
};

/* A call out of a function has returned: `f`, which `frame()` gave before
 * it, is the innermost frame again. */
static inline void
frame_restore(struct capi_frame *f)
{
    capi_cur = __builtin_expect(f->prev == f, 0) ? NULL : f;
}

/* Ruby is about to run, called from `f`: no C function of this extension is
 * on top. The state is handed on to `frame_return`, a call of the interpreter
 * being no place where the thread changes. */
static inline struct capi_thread *
frame_leave(struct capi_frame *f)
{
    struct capi_thread *t = capi_tp;
    if (__builtin_expect(f->prev == f, 0))
        hide_caller(&((struct capi_ambient *)f)->hidden);
    t->cur = NULL;
    return t;
}

static inline void
frame_return(struct capi_thread *t, struct capi_frame *f)
{
    if (__builtin_expect(f->prev == f, 0)) {
        t->cur = NULL;
        show_caller(&((struct capi_ambient *)f)->hidden);
    } else {
        t->cur = f;
    }
}

/* Only there to have `capi_thread_free` run when a thread ends. */
static pthread_key_t capi_thread_key;
static pthread_once_t capi_thread_once = PTHREAD_ONCE_INIT;

/* The thread is going away: only the C memory is released (the
 * `struct rb_io`s of a frame are written back through the interpreter,
 * which a thread's exit cannot call). */
static void
capi_thread_free(void *p)
{
    struct capi_thread *t = p;
    struct capi_ambient *a = t->ambient;
    while (a) {
        struct capi_ambient *outer = a->next;
        struct capi_buf *b = a->fr.bufs;
        while (b) {
            struct capi_buf *next = b->next;
            free(b);
            b = next;
        }
        for (unsigned i = 0; i < a->fr.ary_init; i++)
            free(a->fr.ary[i].buf);
        free(a);
        a = outer;
    }
    free(t->ambient_spare);
    for (int i = 0; i < t->io_nspare; i++)
        free(t->io_spare[i]);
    free(t->sourcefile);
    capi_tp = (struct capi_thread *)&capi_thread_none;
    free(t);
}

static void
capi_thread_key_init(void)
{
    if (pthread_key_create(&capi_thread_key, capi_thread_free) != 0) {
        fprintf(stderr, "[monoruby C API] pthread_key_create failed\n");
        abort();
    }
}

static struct capi_thread *
capi_thread_new(void)
{
    pthread_once(&capi_thread_once, capi_thread_key_init);
    struct capi_thread *t = malloc(sizeof *t);
    if (!t || pthread_setspecific(capi_thread_key, t) != 0) {
        fprintf(stderr, "[monoruby C API] out of memory\n");
        abort();
    }
    *t = capi_thread_none;
    capi_tp = t;
    return t;
}

static void free_bufs(struct capi_frame *f);

/* The call an ambient frame belongs to has returned. */
static void
ambient_release(void *p)
{
    struct capi_ambient *a = p;
    struct capi_thread *t = capi_own();
    free_bufs(&a->fr);
    for (struct capi_ambient **pp = &t->ambient; *pp; pp = &(*pp)->next) {
        if (*pp == a) {
            *pp = a->next;
            break;
        }
    }
    if (t->ambient_spare)
        free(a);
    else
        t->ambient_spare = a;
}

static struct capi_frame *
ambient_frame(void)
{
    MrContext c;
    uint64_t serial = 0;
    if (!api || !HAVE_API(foreign_return) || api->foreign_ctx(&c, &serial) != 2) {
        fprintf(stderr, "[monoruby C API] a Ruby C API function was called outside a Ruby call\n");
        abort();
    }
    struct capi_thread *t = capi_own();
    struct capi_ambient *a = t->ambient;
    /* The newest, but where the fiber has been switched. */
    while (a && a->serial != serial)
        a = a->next;
    if (!a) {
        a = t->ambient_spare;
        t->ambient_spare = NULL;
        if (!a && !(a = malloc(sizeof *a))) {
            fprintf(stderr, "[monoruby C API] out of memory\n");
            abort();
        }
        a->c = c;
        frame_init(&a->fr, &a->c, HAVE_API(foreign_block) ? api->foreign_block() : MR_UNDEF, NULL, NULL);
        a->fr.prev = &a->fr;
        a->serial = serial;
        a->next = t->ambient;
        t->ambient = a;
        api->foreign_return(ambient_release, a);
    }
    return &a->fr;
}

static void *
layer_cur(void)
{
    return capi_cur;
}

static void
layer_set_cur(void *frame)
{
    capi_own()->cur = frame;
}

static CAPI_NORETURN void
layer_leave(void)
{
    _longjmp(capi_cur->jb, 1);
}

/* What the other extensions and the interpreter see of this copy. */
static const MrLayer capi_layer = { layer_cur, layer_set_cur, layer_leave };

/* Leave for the innermost frame; the error is pending in the interpreter.
   That frame need not be this extension's: each has a copy of this layer
   with a chain of its own, and a C function of one can be called through a
   pointer from another, which may have called `rb_protect` just before, or
   from Fiddle. The interpreter knows which frame it is (`running_layer`).

   _setjmp / _longjmp throughout, never setjmp / longjmp: on macOS the
   latter save and restore the signal mask, and an unwind could leave the
   main thread with the asynchronous signals blocked, as every other Ruby
   thread has them, so a trapped signal was never delivered again (CRuby
   avoids the mask-saving variants too). */
static CAPI_NORETURN void
capi_unwind(void)
{
    if (api && HAVE_API(running_layer)) {
        const MrLayer *layer = api->running_layer(__builtin_frame_address(0));
        if (layer)
            layer->leave();
    }
    if (!capi_cur) {
        fprintf(stderr, "[monoruby C API] an exception was raised in a C function that "
                        "no Ruby call is under\n");
        abort();
    }
    layer_leave();
}

/*
 * VALUE <-> MrValue. The interpreter's immediates (value.rs): nil 0x04,
 * false 0x14, true 0x1c, undef 0, a Symbol `id << 32 | 0x0c`; CRuby's
 * (ruby/ruby.h): false 0, nil 0x04, true 0x14, undef 0x24, a Symbol
 * `id << 8 | 0x0c`. So nil is the same bits on both sides, CRuby's true
 * is the interpreter's false, and the rest is a table. Fixnums
 * (`n << 1 | 1`), flonums (the same rotation, low bits `10`) and heap
 * pointers (8-aligned, nonzero) are identical. Neither side's heap
 * pointer can look like the other's Symbol: 0x0c in the low byte is not
 * 8-aligned.
 */
#define MR_Qnil ((MrValue)0x04)
#define MR_Qfalse ((MrValue)0x14)
#define MR_Qtrue ((MrValue)0x1c)
#define MR_SYMBOL_FLAG ((MrValue)0x0c)

static inline MrValue
M(VALUE v)
{
    switch (v) {
    case Qfalse: return MR_Qfalse;
    case Qnil: return MR_Qnil;
    case Qtrue: return MR_Qtrue;
    case Qundef: return MR_UNDEF;
    }
    if ((v & 0xff) == RUBY_SYMBOL_FLAG)
        return ((MrValue)(v >> RUBY_SPECIAL_SHIFT) << 32) | MR_SYMBOL_FLAG;
    return (MrValue)v;
}

static inline VALUE
R(MrValue v)
{
    switch (v) {
    case MR_Qfalse: return Qfalse;
    case MR_Qnil: return Qnil;
    case MR_Qtrue: return Qtrue;
    case MR_UNDEF: return Qundef;
    }
    if ((v & 0xffffffffu) == MR_SYMBOL_FLAG) {
        /* Extensions may keep SYM2ID(v) indefinitely. mr_type_of promotes
         * a runtime Symbol before its ID escapes into native storage. */
        if ((v >> 32) >= (1u << 28))
            (void)api->type_of(ctx(), v);
        return ((VALUE)(v >> 32) << RUBY_SPECIAL_SHIFT) | RUBY_SYMBOL_FLAG;
    }
    return (VALUE)v;
}

/* Whether an interpreter value is a heap object (8-aligned, nonzero:
 * MR_UNDEF is 0). */
#define MR_HEAP_P(v) ((v) != 0 && ((v) & 7) == 0)

/* Keep `v` alive until the current Ruby call returns. */
static VALUE
root(VALUE v)
{
    if (!RB_SPECIAL_CONST_P(v))
        api->temp_push(ctx(), M(v));
    return v;
}

/* A value from the API: MR_UNDEF means an error is pending. */
static VALUE
check(MrValue v)
{
    if (v == MR_UNDEF)
        capi_unwind();
    return root(R(v));
}

/* Up to this many arguments are converted on the stack. */
#define CAPI_SMALL_ARGS 16

static char *frame_buf(size_t len);

/* `argv` as MrValues, in `small` or in a buffer of the current call. */
static const MrValue *
mr_args(int argc, const VALUE *argv, MrValue *small)
{
    if (argc <= 0)
        return NULL;
    MrValue *out = argc <= CAPI_SMALL_ARGS ? small
                                           : (MrValue *)frame_buf((size_t)argc * sizeof(MrValue));
    for (int i = 0; i < argc; i++)
        out[i] = M(argv[i]);
    return out;
}

/* `argv` as VALUEs, likewise. */
static VALUE *
rb_args(int argc, const MrValue *argv, VALUE *small)
{
    VALUE *out = argc <= CAPI_SMALL_ARGS ? small
                                         : (VALUE *)frame_buf((size_t)argc * sizeof(VALUE));
    for (int i = 0; i < argc; i++)
        out[i] = R(argv[i]);
    return out;
}

static void
check_rc(int rc)
{
    if (rc != 0)
        capi_unwind();
}

static char *
frame_buf(size_t len)
{
    struct capi_frame *owner = frame()->owner;
    struct capi_buf *b = malloc(sizeof(struct capi_buf) + len);
    if (!b)
        rb_memerror();
    b->next = owner->bufs;
    owner->bufs = b;
    return b->data;
}

static void
free_bufs(struct capi_frame *f)
{
    struct capi_buf *b = f->bufs;
    while (b) {
        struct capi_buf *next = b->next;
        free(b);
        b = next;
    }
    f->bufs = NULL;
    if (capi_ios)
        io_release(f);
    for (unsigned i = 0; i < f->ary_init; i++)
        free(f->ary[i].buf);
    f->ary_init = 0;
}

/* ---------------------------------------------------------------------
 * Global classes
 * --------------------------------------------------------------------- */

VALUE rb_mKernel, rb_mComparable, rb_mEnumerable, rb_mErrno, rb_mMath,
    rb_mProcess, rb_mGC, rb_mFileTest;
VALUE rb_cBasicObject, rb_cObject, rb_cArray, rb_cClass, rb_cComplex,
    rb_cDir, rb_cEncoding, rb_cEnumerator, rb_cFalseClass, rb_cFile,
    rb_cFloat, rb_cHash, rb_cIO, rb_cInteger, rb_cMatch, rb_cMethod,
    rb_cModule, rb_cNilClass, rb_cNumeric, rb_cProc, rb_cRandom, rb_cRange,
    rb_cRational, rb_cRegexp, rb_cSet, rb_cStat, rb_cString, rb_cStruct,
    rb_cSymbol, rb_cThread, rb_cTime, rb_cTrueClass, rb_cUnboundMethod,
    rb_cBinding, rb_cRefinement;
VALUE rb_eException, rb_eStandardError, rb_eSystemExit, rb_eInterrupt,
    rb_eSignal, rb_eFatal, rb_eArgError, rb_eEOFError, rb_eIndexError,
    rb_eStopIteration, rb_eKeyError, rb_eRangeError, rb_eIOError,
    rb_eRuntimeError, rb_eFrozenError, rb_eSecurityError,
    rb_eSystemCallError, rb_eThreadError, rb_eTypeError, rb_eZeroDivError,
    rb_eNotImpError, rb_eNoMemError, rb_eNoMethodError,
    rb_eFloatDomainError, rb_eLocalJumpError, rb_eSysStackError,
    rb_eRegexpError, rb_eEncodingError, rb_eEncCompatError,
    rb_eNoMatchingPatternError, rb_eNoMatchingPatternKeyError,
    rb_eScriptError, rb_eNameError, rb_eSyntaxError, rb_eLoadError,
    rb_eMathDomainError, rb_eIOTimeoutError;
VALUE rb_mWaitReadable, rb_mWaitWritable;

static const struct {
    VALUE *slot;
    const char *path;
} capi_globals[] = {
    {&rb_mKernel, "Kernel"}, {&rb_mComparable, "Comparable"},
    {&rb_mEnumerable, "Enumerable"}, {&rb_mErrno, "Errno"},
    {&rb_mMath, "Math"}, {&rb_mProcess, "Process"}, {&rb_mGC, "GC"},
    {&rb_mFileTest, "FileTest"}, {&rb_cRefinement, "Refinement"},
    {&rb_cBasicObject, "BasicObject"}, {&rb_cObject, "Object"},
    {&rb_cArray, "Array"}, {&rb_cClass, "Class"}, {&rb_cComplex, "Complex"},
    {&rb_cDir, "Dir"}, {&rb_cEncoding, "Encoding"},
    {&rb_cEnumerator, "Enumerator"}, {&rb_cFalseClass, "FalseClass"},
    {&rb_cFile, "File"}, {&rb_cFloat, "Float"}, {&rb_cHash, "Hash"},
    {&rb_cIO, "IO"}, {&rb_cInteger, "Integer"}, {&rb_cMatch, "MatchData"},
    {&rb_cMethod, "Method"}, {&rb_cModule, "Module"},
    {&rb_cNilClass, "NilClass"}, {&rb_cNumeric, "Numeric"},
    {&rb_cProc, "Proc"}, {&rb_cRandom, "Random"}, {&rb_cRange, "Range"},
    {&rb_cRational, "Rational"}, {&rb_cRegexp, "Regexp"}, {&rb_cSet, "Set"},
    {&rb_cStat, "File::Stat"}, {&rb_cString, "String"},
    {&rb_cStruct, "Struct"}, {&rb_cSymbol, "Symbol"},
    {&rb_cThread, "Thread"}, {&rb_cTime, "Time"},
    {&rb_cTrueClass, "TrueClass"}, {&rb_cUnboundMethod, "UnboundMethod"},
    {&rb_cBinding, "Binding"},
    {&rb_eException, "Exception"}, {&rb_eStandardError, "StandardError"},
    {&rb_eSystemExit, "SystemExit"}, {&rb_eInterrupt, "Interrupt"},
    {&rb_eSignal, "SignalException"}, {&rb_eFatal, NULL},
    {&rb_eArgError, "ArgumentError"}, {&rb_eEOFError, "EOFError"},
    {&rb_eIndexError, "IndexError"}, {&rb_eStopIteration, "StopIteration"},
    {&rb_eKeyError, "KeyError"}, {&rb_eRangeError, "RangeError"},
    {&rb_eIOError, "IOError"}, {&rb_eRuntimeError, "RuntimeError"},
    {&rb_eFrozenError, "FrozenError"}, {&rb_eSecurityError, "SecurityError"},
    {&rb_eSystemCallError, "SystemCallError"},
    {&rb_eThreadError, "ThreadError"}, {&rb_eTypeError, "TypeError"},
    {&rb_eZeroDivError, "ZeroDivisionError"},
    {&rb_eNotImpError, "NotImplementedError"},
    {&rb_eNoMemError, "NoMemoryError"}, {&rb_eNoMethodError, "NoMethodError"},
    {&rb_eFloatDomainError, "FloatDomainError"},
    {&rb_eLocalJumpError, "LocalJumpError"},
    {&rb_eSysStackError, "SystemStackError"},
    {&rb_eRegexpError, "RegexpError"}, {&rb_eEncodingError, "EncodingError"},
    {&rb_eEncCompatError, "Encoding::CompatibilityError"},
    {&rb_eNoMatchingPatternError, "NoMatchingPatternError"},
    {&rb_eNoMatchingPatternKeyError, "NoMatchingPatternKeyError"},
    {&rb_eScriptError, "ScriptError"}, {&rb_eNameError, "NameError"},
    {&rb_eSyntaxError, "SyntaxError"}, {&rb_eLoadError, "LoadError"},
    {&rb_eMathDomainError, "Math::DomainError"},
    {&rb_eIOTimeoutError, "IO::TimeoutError"},
    {&rb_mWaitReadable, "IO::WaitReadable"},
    {&rb_mWaitWritable, "IO::WaitWritable"},
};

/* `A::B::C` by constant lookup alone; nil when any part is missing. */
static VALUE
lookup_path(const char *path)
{
    VALUE cur = Qundef;
    char part[128];
    const char *p = path;
    for (;;) {
        const char *sep = strstr(p, "::");
        size_t n = sep ? (size_t)(sep - p) : strlen(p);
        if (n >= sizeof(part))
            return Qnil;
        memcpy(part, p, n);
        part[n] = 0;
        MrValue v = api->const_get(ctx(), M(cur), part);
        if (v == MR_UNDEF)
            return Qnil;
        cur = R(v);
        if (!sep)
            return cur;
        p = sep + 2;
    }
}

static void
init_globals(void)
{
    for (size_t i = 0; i < sizeof(capi_globals) / sizeof(capi_globals[0]); i++)
        if (capi_globals[i].path)
            *capi_globals[i].slot = lookup_path(capi_globals[i].path);
    rb_eFatal = R(api->fatal_class(ctx()));
}

/* ---------------------------------------------------------------------
 * Entry from Ruby
 * --------------------------------------------------------------------- */

static void data_size_register(MrContext *c);

struct capi_method {
    VALUE (*func)(ANYARGS);
    int arity;
    ID mid;
};

typedef VALUE (*cf0)(VALUE);
typedef VALUE (*cf1)(VALUE, VALUE);
typedef VALUE (*cf2)(VALUE, VALUE, VALUE);
typedef VALUE (*cf3)(VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf4)(VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf5)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf6)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf7)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf8)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf9)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf10)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf11)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf12)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf13)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf14)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cf15)(VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE, VALUE);
typedef VALUE (*cfv)(int, VALUE *, VALUE);

static VALUE
call_cfunc(const struct capi_method *m, VALUE self, int argc, VALUE *a)
{
    switch (m->arity) {
    case -2: return ((cf1)m->func)(self, rb_ary_new_from_values(argc, a));
    case -1: return ((cfv)m->func)(argc, a, self);
    case 0: return ((cf0)m->func)(self);
    case 1: return ((cf1)m->func)(self, a[0]);
    case 2: return ((cf2)m->func)(self, a[0], a[1]);
    case 3: return ((cf3)m->func)(self, a[0], a[1], a[2]);
    case 4: return ((cf4)m->func)(self, a[0], a[1], a[2], a[3]);
    case 5: return ((cf5)m->func)(self, a[0], a[1], a[2], a[3], a[4]);
    case 6: return ((cf6)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5]);
    case 7: return ((cf7)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6]);
    case 8: return ((cf8)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7]);
    case 9: return ((cf9)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8]);
    case 10: return ((cf10)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9]);
    case 11: return ((cf11)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10]);
    case 12: return ((cf12)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11]);
    case 13: return ((cf13)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], a[12]);
    case 14: return ((cf14)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], a[12], a[13]);
    case 15: return ((cf15)m->func)(self, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], a[9], a[10], a[11], a[12], a[13], a[14]);
    }
    rb_raise(rb_eArgError, "unsupported arity %d", m->arity);
}

static void materialize_payload(VALUE self);

/* The MrMethodDataFn of every method defined through this layer. */
static MrValue
capi_dispatch(MrContext *c, MrValue self, int argc, const MrValue *argv, MrValue block, void *data)
{
    struct capi_frame fr;
    struct capi_frame *volatile fp = &fr;
    volatile MrValue result = MR_UNDEF;
    frame_init(&fr, c, block, (const struct capi_method *)data, NULL);
    fr.self_val = R(self);
    capi_own()->cur = &fr;
    if (_setjmp(fr.jb) == 0) {
        VALUE small[CAPI_SMALL_ARGS];
        VALUE *a = rb_args(argc, argv, small);
        VALUE recv = R(self);
        materialize_payload(recv);
        result = M(call_cfunc((const struct capi_method *)data, recv, argc, a));
    }
    free_bufs(fp);
    capi_cur = fp->prev;
    return result;
}

/*
 * Called by the interpreter once the library is loaded: bind to the
 * table, fill in the global classes and run `Init_<name>`.
 */
__attribute__((visibility("default"))) int
monoruby_capi_init(MrContext *c, void (*init)(void))
{
    if (c->api->abi_version != MR_ABI_VERSION ||
        c->api->size < offsetof(MrApi, io_write_io) + sizeof(void *))
        return -2;
    api = c->api;
    if (HAVE_API(layer_register))
        api->layer_register(c, &capi_layer);
    struct capi_frame fr;
    struct capi_frame *volatile fp = &fr;
    volatile int rc = -1;
    struct capi_frame *volatile outer_init = init_frame;
    frame_init(&fr, c, MR_UNDEF, NULL, NULL);
    capi_own()->cur = &fr;
    init_frame = &fr;
    if (_setjmp(fr.jb) == 0) {
        init_globals();
        data_size_register(c);
        init();
        rc = 0;
    }
    init_frame = outer_init;
    free_bufs(fp);
    capi_cur = fp->prev;
    return rc;
}

/* ---------------------------------------------------------------------
 * Formatting: printf with CRuby's PRIsVALUE
 * --------------------------------------------------------------------- */

/* A growing string; `p` starts as the caller's own `cap` bytes (or NULL),
 * and is malloc'ed (`heap`) once those are full. */
struct sbuf {
    char *p;
    size_t len, cap;
    int heap;
};

static void
sb_free(struct sbuf *b)
{
    if (b->heap)
        free(b->p);
}

static void
sb_add(struct sbuf *b, const char *s, size_t n)
{
    if (b->len + n + 1 > b->cap) {
        size_t cap = b->cap ? b->cap : 64;
        while (cap < b->len + n + 1)
            cap *= 2;
        char *p = realloc(b->heap ? b->p : NULL, cap);
        if (!p) {
            sb_free(b);
            rb_memerror();
        }
        if (!b->heap && b->len)
            memcpy(p, b->p, b->len);
        b->p = p;
        b->heap = 1;
        b->cap = cap;
    }
    memcpy(b->p + b->len, s, n);
    b->len += n;
    b->p[b->len] = 0;
}

static void
sb_printf(struct sbuf *b, const char *spec, ...)
{
    char small[128];
    va_list ap, ap2;
    va_start(ap, spec);
    va_copy(ap2, ap);
    int n = vsnprintf(small, sizeof(small), spec, ap);
    va_end(ap);
    if (n < 0) {
        va_end(ap2);
        return;
    }
    if ((size_t)n < sizeof(small)) {
        sb_add(b, small, (size_t)n);
    } else {
        char *big = malloc((size_t)n + 1);
        if (!big) {
            va_end(ap2);
            rb_memerror();
        }
        vsnprintf(big, (size_t)n + 1, spec, ap2);
        sb_add(b, big, (size_t)n);
        free(big);
    }
    va_end(ap2);
}

/* `n` bytes of `s` after `sign`, in a field of `width`: on the left with
 * `minus`, else on the right, after zeros instead of spaces with `zero`
 * (CRuby's BSD vfprintf does that to strings and characters too). A
 * negative width is one from a `*`: `minus`. */
static void
sb_pad(struct sbuf *b, const char *sign, const char *s, size_t n, long width, int minus, int zero)
{
    size_t signlen = strlen(sign);
    if (width < 0) {
        minus = 1;
        width = -width;
    }
    long pad = width - (long)(signlen + n);
    if (zero && !minus)
        sb_add(b, sign, signlen);
    if (!minus)
        for (long i = 0; i < pad; i++)
            sb_add(b, zero ? "0" : " ", 1);
    if (!zero || minus)
        sb_add(b, sign, signlen);
    sb_add(b, s, n);
    if (minus)
        for (long i = 0; i < pad; i++)
            sb_add(b, " ", 1);
}

enum { LEN_NONE, LEN_HH, LEN_H, LEN_L, LEN_LL, LEN_Z, LEN_J, LEN_T, LEN_BIG_L };

/* What CRuby's BSD_vfprintf makes of `fmt`: the numbers are libc's, the
 * conversions the two print differently (strings, characters, pointers,
 * infinities and NaN) are put together here. PRIsVALUE is one only with
 * `values`: rb_sprintf and its relatives have it, snprintf does not. */
static void
capi_vformat(struct sbuf *b, const char *fmt, va_list ap, int values)
{
    const char *p = fmt;
    while (*p) {
        if (*p != '%') {
            const char *q = strchr(p, '%');
            size_t n = q ? (size_t)(q - p) : strlen(p);
            sb_add(b, p, n);
            p += n;
            continue;
        }
        const char *start = p++;
        if (*p == '%') {
            sb_add(b, "%", 1);
            p++;
            continue;
        }
        int plus = 0, minus = 0, space = 0, zero = 0, nstar = 0, w[2] = {0, 0};
        long width = 0, prec = -1;
        while (*p == '-' || *p == '+' || *p == ' ' || *p == '#' || *p == '0') {
            if (*p == '+')
                plus = 1;
            else if (*p == '-')
                minus = 1;
            else if (*p == ' ')
                space = 1;
            else if (*p == '0')
                zero = 1;
            p++;
        }
        if (*p == '*') {
            width = w[nstar++] = va_arg(ap, int);
            p++;
        } else {
            while (*p >= '0' && *p <= '9')
                width = width * 10 + (*p++ - '0');
        }
        if (*p == '.') {
            p++;
            prec = 0;
            if (*p == '*') {
                prec = w[nstar++] = va_arg(ap, int);
                p++;
            } else {
                while (*p >= '0' && *p <= '9')
                    prec = prec * 10 + (*p++ - '0');
            }
        }
        int len = LEN_NONE;
        switch (*p) {
        case 'h':
            len = LEN_H;
            if (*++p == 'h') {
                len = LEN_HH;
                p++;
            }
            break;
        case 'l':
            len = LEN_L;
            if (*++p == 'l') {
                len = LEN_LL;
                p++;
            }
            break;
        case 'z': len = LEN_Z; p++; break;
        case 'j': len = LEN_J; p++; break;
        case 't': len = LEN_T; p++; break;
        case 'L': len = LEN_BIG_L; p++; break;
        }
        char conv = *p;
        if (!conv)
            break;
        p++;
        if (values && conv == 'i' && len == LEN_L && *p == '\v') {
            /* PRIsVALUE: to_s, or inspect with the `+` flag. */
            p++;
            VALUE v = va_arg(ap, VALUE);
            VALUE s = plus ? rb_inspect(v) : rb_obj_as_string(v);
            /* Width and precision count bytes, as CRuby's BSD vfprintf
             * applies them to the string it is handed. */
            long n = RSTRING_LEN(s);
            if (prec >= 0 && prec < n)
                n = prec;
            sb_pad(b, "", RSTRING_PTR(s), (size_t)n, width, minus, zero);
            continue;
        }
        char spec[64];
        size_t speclen = (size_t)(p - start);
        if (speclen >= sizeof(spec))
            speclen = sizeof(spec) - 1;
        memcpy(spec, start, speclen);
        spec[speclen] = 0;
#define EMIT(T)                                                           \
    do {                                                                  \
        T x = va_arg(ap, T);                                              \
        if (nstar == 0) sb_printf(b, spec, x);                            \
        else if (nstar == 1) sb_printf(b, spec, w[0], x);                 \
        else sb_printf(b, spec, w[0], w[1], x);                           \
    } while (0)
        switch (conv) {
        case 'd':
        case 'i':
            switch (len) {
            case LEN_L: EMIT(long); break;
            case LEN_LL: EMIT(long long); break;
            case LEN_Z: EMIT(ssize_t); break;
            case LEN_J: EMIT(intmax_t); break;
            case LEN_T: EMIT(ptrdiff_t); break;
            default: EMIT(int); break;
            }
            break;
        case 'u':
        case 'o':
        case 'x':
        case 'X':
            switch (len) {
            case LEN_L: EMIT(unsigned long); break;
            case LEN_LL: EMIT(unsigned long long); break;
            case LEN_Z: EMIT(size_t); break;
            case LEN_J: EMIT(uintmax_t); break;
            case LEN_T: EMIT(ptrdiff_t); break;
            default: EMIT(unsigned int); break;
            }
            break;
        case 'c': {
            char c = (char)va_arg(ap, int);
            sb_pad(b, "", &c, 1, width, minus, zero);
            break;
        }
        case 's': {
            const char *t = va_arg(ap, const char *);
            if (!t)
                t = "(null)";
            size_t n = prec >= 0 ? strnlen(t, (size_t)prec) : strlen(t);
            sb_pad(b, "", t, n, width, minus, zero);
            break;
        }
        case 'p': {
            /* All the digits, NULL's too, whatever the precision. */
            char t[2 + 2 * sizeof(void *) + 1];
            int n = snprintf(t, sizeof(t), "0x%0*" PRIxPTR, (int)(2 * sizeof(void *)),
                             (uintptr_t)va_arg(ap, void *));
            sb_pad(b, "", t, (size_t)n, width, minus, 0);
            break;
        }
        case 'f': case 'F': case 'e': case 'E':
        case 'g': case 'G': case 'a': case 'A':
            if (len == LEN_BIG_L) {
                EMIT(long double);
            }
            else {
                double x = va_arg(ap, double);
                if (isinf(x) || isnan(x)) {
                    /* CRuby's spellings, not libc's "inf" / "nan". */
                    const char *sign = x < 0 ? "-" : plus ? "+" : space ? " " : "";
                    sb_pad(b, sign, isnan(x) ? "NaN" : "Inf", 3, width, minus, zero);
                }
                else if (nstar == 0) {
                    sb_printf(b, spec, x);
                }
                else if (nstar == 1) {
                    sb_printf(b, spec, w[0], x);
                }
                else {
                    sb_printf(b, spec, w[0], w[1], x);
                }
            }
            break;
        case 'n': (void)va_arg(ap, void *); break;
        default:
            /* Not a conversion: the character itself. */
            sb_pad(b, "", &conv, 1, width, minus, zero);
            break;
        }
#undef EMIT
    }
}

/* The formatted message in a per-call buffer. */
static const char *
vformat_buf(const char *fmt, va_list ap, size_t *lenp)
{
    char small[256];
    struct sbuf b = {small, 0, sizeof(small), 0};
    capi_vformat(&b, fmt, ap, 1);
    char *out = frame_buf(b.len + 1);
    memcpy(out, b.p, b.len);
    out[b.len] = 0;
    sb_free(&b);
    *lenp = b.len;
    return out;
}

VALUE
rb_vsprintf(const char *fmt, va_list ap)
{
    size_t len;
    const char *s = vformat_buf(fmt, ap, &len);
    return rb_str_new(s, (long)len);
}

VALUE
rb_sprintf(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    VALUE s = rb_vsprintf(fmt, ap);
    va_end(ap);
    return s;
}

VALUE
rb_str_vcatf(VALUE str, const char *fmt, va_list ap)
{
    size_t len;
    const char *s = vformat_buf(fmt, ap, &len);
    return rb_str_cat(str, s, (long)len);
}

VALUE
rb_str_catf(VALUE str, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    rb_str_vcatf(str, fmt, ap);
    va_end(ap);
    return str;
}

VALUE
rb_str_format(int argc, const VALUE *argv, VALUE fmt)
{
    VALUE a = rb_ary_new_capa(argc + 1);
    rb_ary_push(a, fmt);
    for (int i = 0; i < argc; i++)
        rb_ary_push(a, argv[i]);
    return BCALLVS("format", rb_mKernel, (int)RARRAY_LEN(a), RARRAY_CONST_PTR(a));
}

/* ---------------------------------------------------------------------
 * Exceptions
 * --------------------------------------------------------------------- */

void
rb_exc_raise(VALUE exc)
{
    api->raise_exception(ctx(), M(exc));
    capi_unwind();
}

void
rb_raise(VALUE klass, const char *fmt, ...)
{
    va_list ap;
    size_t len;
    va_start(ap, fmt);
    const char *msg = vformat_buf(fmt, ap, &len);
    va_end(ap);
    api->raise(ctx(), M(klass), msg, len);
    capi_unwind();
}

static CAPI_NORETURN void
vbug(const char *what, const char *fmt, va_list ap)
{
    fprintf(stderr, "[%s] ", what);
    struct sbuf b = {NULL, 0, 0, 0};
    capi_vformat(&b, fmt, ap, 0);
    if (b.p)
        fwrite(b.p, 1, b.len, stderr);
    fputc('\n', stderr);
    abort();
}

void
rb_bug(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    vbug("BUG", fmt, ap);
}

void
rb_fatal(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    vbug("FATAL", fmt, ap);
}

void
rb_memerror(void)
{
    rb_raise(rb_eNoMemError, "failed to allocate memory");
}

VALUE
rb_exc_new(VALUE klass, const char *ptr, long len)
{
    return BCALLS("new", klass, 1, rb_str_new(ptr, len));
}

VALUE
rb_exc_new_cstr(VALUE klass, const char *ptr)
{
    return rb_exc_new(klass, ptr, (long)strlen(ptr));
}

VALUE
rb_exc_new_str(VALUE klass, VALUE str)
{
    return BCALLS("new", klass, 1, str);
}

VALUE
rb_syserr_new(int err, const char *msg)
{
    VALUE m = msg ? rb_str_new_cstr(msg) : Qnil;
    return BCALLS("new", rb_eSystemCallError, 2, m, INT2FIX(err));
}

void
rb_syserr_fail(int err, const char *msg)
{
    rb_exc_raise(rb_syserr_new(err, msg));
}

void
rb_syserr_fail_str(int err, VALUE msg)
{
    rb_exc_raise(BCALLS("new", rb_eSystemCallError, 2, msg, INT2FIX(err)));
}

void
rb_sys_fail(const char *msg)
{
    rb_syserr_fail(errno, msg);
}

void
rb_sys_fail_str(VALUE msg)
{
    rb_syserr_fail_str(errno, msg);
}

void
rb_notimplement(void)
{
    /* CRuby names the method that is running. */
    ID mid = rb_frame_this_func();
    if (mid)
        rb_raise(rb_eNotImpError, "%s() function is unimplemented on this machine", rb_id2name(mid));
    rb_raise(rb_eNotImpError, "function is unimplemented on this machine");
}

/* The body of every generated stub in libmonoruby_capi_stubs.a (build.rs
 * `build_capi_stubs_archive`): a CRuby API function the layer does not
 * implement resolves to a stub that raises here when called, so an
 * extension that merely references it still loads. */
void
capi_unimplemented(const char *name)
{
    rb_raise(rb_eNotImpError, "%s() is not implemented in monoruby's C API", name);
}

void
rb_error_arity(int argc, int min, int max)
{
    if (min == max)
        rb_raise(rb_eArgError, "wrong number of arguments (given %d, expected %d)", argc, min);
    else if (max == UNLIMITED_ARGUMENTS)
        rb_raise(rb_eArgError, "wrong number of arguments (given %d, expected %d+)", argc, min);
    else
        rb_raise(rb_eArgError, "wrong number of arguments (given %d, expected %d..%d)", argc, min, max);
}

static VALUE source_location(int *line);

/* `<file>:<line>: warning: <message>\n` — `<file>: ` at line 0, no
 * location without a file — in `enc` (ASCII-8BIT when NULL), as
 * error.c's warn_vsprintf builds it. */
static VALUE
warn_vsprintf(rb_encoding *enc, VALUE file, int line, const char *fmt, va_list ap)
{
    VALUE s = rb_str_new(NULL, 0);
    if (enc)
        rb_enc_associate(s, enc);
    if (!NIL_P(file)) {
        rb_str_cat(s, RSTRING_PTR(file), RSTRING_LEN(file));
        if (line)
            rb_str_catf(s, ":%d", line);
        rb_str_cat_cstr(s, ": ");
    }
    rb_str_cat_cstr(s, "warning: ");
    size_t len;
    const char *msg = vformat_buf(fmt, ap, &len);
    rb_str_cat(s, msg, (long)len);
    rb_str_cat_cstr(s, "\n");
    return s;
}

/* The message of `rb_warn` and its relatives: located where CRuby's
 * rb_source_location points (#2530). */
static VALUE
warning_string(rb_encoding *enc, const char *fmt, va_list ap)
{
    int line;
    VALUE file = source_location(&line);
    return warn_vsprintf(enc, file, line, fmt, ap);
}

/* `Warning.warn(str)`, as error.c's rb_write_warning_str. */
static void
write_warning_str(VALUE str)
{
    VALUE warning = rb_const_get(rb_cObject, rb_intern("Warning"));
    rb_funcall(warning, rb_intern("warn"), 1, str);
}

static void
vwarn(rb_encoding *enc, const char *fmt, va_list ap)
{
    write_warning_str(warning_string(enc, fmt, ap));
}

void
rb_warn(const char *fmt, ...)
{
    if (NIL_P(rb_gv_get("$VERBOSE")))
        return;
    va_list ap;
    va_start(ap, fmt);
    vwarn(NULL, fmt, ap);
    va_end(ap);
}

void
rb_warning(const char *fmt, ...)
{
    if (!RTEST(rb_gv_get("$VERBOSE")))
        return;
    va_list ap;
    va_start(ap, fmt);
    vwarn(NULL, fmt, ap);
    va_end(ap);
}

/* `rb_errinfo` lives in the interpreter: it outlives the call that set it
 * (an extension may ask for it in a later call), and `$!` shows it. With
 * `raw`, a non-local exit that was caught (`break` or `throw` passing
 * through) is answered as well, for `rb_jump_tag` to resume. */
static VALUE
errinfo_get(int raw)
{
    return R(api->errinfo_get(ctx(), raw));
}

static void
errinfo_set(VALUE v)
{
    api->errinfo_set(ctx(), M(v));
}

static inline void
protect_end(struct capi_frame *outer, const struct capi_hidden *hidden)
{
    if (__builtin_expect(outer->prev == outer, 0)) {
        capi_cur = NULL;
        show_caller(hidden);
    } else {
        capi_cur = outer;
    }
}

/* `rb_protect`; the `rb_errinfo` from before the call goes to `before`,
 * for a caller that puts it back after a failure. */
static VALUE
protect_from(VALUE (*func)(VALUE), VALUE arg, int *state, VALUE *before)
{
    struct capi_frame *outer = frame();
    if (before) {
        MrValue err = api->errinfo_get(outer->ctx, 1);
        *before = __builtin_expect(err == MR_NIL, 1) ? Qnil : root(R(err));
    }
    struct capi_frame fr;
    struct capi_hidden hidden;
    volatile VALUE result = Qnil;
    if (__builtin_expect(outer->prev == outer, 0))
        hide_caller(&hidden);
    frame_init(&fr, outer->ctx, outer->block, NULL, outer->owner);
    capi_cur = &fr;
    if (_setjmp(fr.jb) == 0) {
        result = func(arg);
        protect_end(outer, &hidden);
        if (state)
            *state = 0;
        return result;
    }
    protect_end(outer, &hidden);
    MrValue err = api->error_take(outer->ctx);
    errinfo_set(err == MR_UNDEF ? Qnil : R(err));
    if (state)
        *state = TAG_RAISE;
    return Qnil;
}

VALUE
rb_protect(VALUE (*func)(VALUE), VALUE arg, int *state)
{
    return protect_from(func, arg, state, NULL);
}

/* `rb_protect` for the layer's own calls, whose failure the caller need not
 * hear of: `rb_errinfo` stays what it was. */
static VALUE
protect_quietly(VALUE (*func)(VALUE), VALUE arg, int *state)
{
    VALUE outer;
    VALUE result = protect_from(func, arg, state, &outer);
    if (*state)
        errinfo_set(outer);
    return result;
}

void
rb_jump_tag(int state)
{
    (void)state;
    VALUE exc = root(errinfo_get(1));
    if (NIL_P(exc))
        rb_raise(rb_eRuntimeError, "rb_jump_tag: no pending exception");
    rb_exc_raise(exc);
}

VALUE
rb_errinfo(void)
{
    return root(errinfo_get(0));
}

void
rb_set_errinfo(VALUE err)
{
    if (!NIL_P(err) && !RTEST(rb_obj_is_kind_of(err, rb_eException)))
        rb_raise(rb_eTypeError, "assigning non-exception to $!");
    errinfo_set(err);
}

VALUE
rb_ensure(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*e_proc)(VALUE), VALUE data2)
{
    int state;
    VALUE result = rb_protect(b_proc, data1, &state);
    if (!state) {
        e_proc(data2);
        return result;
    }
    /* The exception is `rb_errinfo`, and so `$!`, for the ensure function. */
    VALUE pending = root(errinfo_get(1));
    e_proc(data2);
    errinfo_set(pending);
    rb_jump_tag(state);
}

static VALUE
vrescue(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*r_proc)(VALUE, VALUE), VALUE data2,
        const VALUE *classes, int nclasses)
{
    int state;
    VALUE outer;
    VALUE result = protect_from(b_proc, data1, &state, &outer);
    if (!state)
        return result;
    VALUE exc = root(errinfo_get(0));
    if (NIL_P(exc))
        rb_jump_tag(state); /* a `break` or a `throw` is not rescued */
    for (int i = 0; i < nclasses; i++) {
        int t = RB_SPECIAL_CONST_P(classes[i]) ? -1 : TYPE(classes[i]);
        if (t != T_CLASS && t != T_MODULE) {
            errinfo_set(outer);
            rb_raise(rb_eTypeError, "class or module required");
        }
        if (api->is_kind_of(ctx(), M(exc), M(classes[i]))) {
            /* `$!` is the exception while the rescue function runs, as in
             * CRuby (zlib's read fallback asks rb_errinfo which it was),
             * and the one before again once it returns. */
            if (!r_proc) {
                errinfo_set(outer);
                return Qnil;
            }
            VALUE r = r_proc(data2, exc);
            errinfo_set(outer);
            return r;
        }
    }
    rb_jump_tag(state);
}

VALUE
rb_vrescue2(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*r_proc)(VALUE, VALUE), VALUE data2, va_list ap)
{
    VALUE classes[16];
    int n = 0;
    for (;;) {
        VALUE k = va_arg(ap, VALUE);
        if (k == 0 || n == 16)
            break;
        classes[n++] = k;
    }
    return vrescue(b_proc, data1, r_proc, data2, classes, n);
}

VALUE
rb_rescue2(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*r_proc)(VALUE, VALUE), VALUE data2, ...)
{
    va_list ap;
    va_start(ap, data2);
    VALUE result = rb_vrescue2(b_proc, data1, r_proc, data2, ap);
    va_end(ap);
    return result;
}

VALUE
rb_rescue(VALUE (*b_proc)(VALUE), VALUE data1, VALUE (*r_proc)(VALUE, VALUE), VALUE data2)
{
    VALUE k = rb_eStandardError;
    return vrescue(b_proc, data1, r_proc, data2, &k, 1);
}


/* ---------------------------------------------------------------------
 * Arguments
 * --------------------------------------------------------------------- */

int
rb_keyword_given_p(void)
{
    return api->keyword_given(ctx());
}

/*
 * The trailing Hash of a call is its keywords, when the format asks for
 * them — the interpreter hands an extension method its keywords as a
 * last positional Hash.
 */
static int
scan_args_v(int kw_flag, int argc, const VALUE *argv, const char *fmt, va_list ap)
{
    const char *p = fmt;
    int n_lead = 0, n_opt = 0, n_trail = 0, f_var = 0, f_hash = 0, f_block = 0;
    if (*p >= '0' && *p <= '9') {
        n_lead = *p++ - '0';
        if (*p >= '0' && *p <= '9')
            n_opt = *p++ - '0';
    }
    if (*p == '*') {
        f_var = 1;
        p++;
    }
    if (*p >= '0' && *p <= '9')
        n_trail = *p++ - '0';
    if (*p == ':') {
        f_hash = 1;
        p++;
    }
    if (*p == '&') {
        f_block = 1;
        p++;
    }
    if (*p)
        rb_raise(rb_eArgError, "bad scan arg format: %s", fmt);

    /* Under RB_SCAN_ARGS_PASS_CALLED_KEYWORDS (plain rb_scan_args) the
     * trailing Hash is the keywords only when the call passed keywords;
     * a Hash passed positionally stays an argument. */
    VALUE hash = Qnil;
    if (f_hash && argc > 0 && RB_TYPE_P(argv[argc - 1], T_HASH)) {
        int take;
        switch (kw_flag) {
        case RB_SCAN_ARGS_KEYWORDS:
        case RB_SCAN_ARGS_LAST_HASH_KEYWORDS:
            take = 1;
            break;
        case RB_SCAN_ARGS_EMPTY_KEYWORDS:
            take = 0;
            break;
        default:
            take = rb_keyword_given_p();
            break;
        }
        if (take) {
            hash = argv[argc - 1];
            argc--;
        }
    }
    int n_mand = n_lead + n_trail;
    if (argc < n_mand || (!f_var && argc > n_mand + n_opt))
        rb_error_arity(argc, n_mand, f_var ? UNLIMITED_ARGUMENTS : n_mand + n_opt);

    int i = 0;
    for (int j = 0; j < n_lead; j++) {
        VALUE *v = va_arg(ap, VALUE *);
        if (v) *v = argv[i];
        i++;
    }
    int n_opt_given = argc - n_mand;
    if (n_opt_given > n_opt) n_opt_given = n_opt;
    for (int j = 0; j < n_opt; j++) {
        VALUE *v = va_arg(ap, VALUE *);
        if (j < n_opt_given) {
            if (v) *v = argv[i];
            i++;
        } else if (v) {
            *v = Qnil;
        }
    }
    if (f_var) {
        int n_var = argc - i - n_trail;
        VALUE *v = va_arg(ap, VALUE *);
        if (v) *v = rb_ary_new_from_values(n_var, argv + i);
        i += n_var;
    }
    for (int j = 0; j < n_trail; j++) {
        VALUE *v = va_arg(ap, VALUE *);
        if (v) *v = argv[i];
        i++;
    }
    if (f_hash) {
        VALUE *v = va_arg(ap, VALUE *);
        if (v) *v = hash;
    }
    if (f_block) {
        VALUE *v = va_arg(ap, VALUE *);
        if (v) *v = rb_block_proc();
    }
    return argc;
}

int
rb_scan_args(int argc, const VALUE *argv, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    int n = scan_args_v(RB_SCAN_ARGS_PASS_CALLED_KEYWORDS, argc, argv, fmt, ap);
    va_end(ap);
    return n;
}

int
rb_scan_args_kw(int kw_flag, int argc, const VALUE *argv, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    int n = scan_args_v(kw_flag, argc, argv, fmt, ap);
    va_end(ap);
    return n;
}

static void
keyword_error(const char *what, VALUE keys)
{
    long n = RARRAY_LEN(keys);
    VALUE msg = rb_sprintf("%s keyword%s: ", what, n > 1 ? "s" : "");
    for (long i = 0; i < n; i++) {
        if (i)
            rb_str_cat_cstr(msg, ", ");
        rb_str_append(msg, rb_inspect(rb_ary_entry(keys, i)));
    }
    rb_exc_raise(rb_exc_new_str(rb_eArgError, msg));
}

int
rb_get_kwargs(VALUE hash, const ID *table, int required, int optional, VALUE *values)
{
    int rest = optional < 0;
    if (rest)
        optional = -1 - optional;
    int found = 0;
    VALUE missing = Qnil;
    for (int i = 0; i < required + optional; i++) {
        VALUE key = ID2SYM(table[i]);
        VALUE v = Qundef;
        if (!NIL_P(hash) && RTEST(rb_hash_has_key(hash, key))) {
            v = rb_hash_aref(hash, key);
            if (values)
                rb_hash_delete(hash, key);
            found++;
        } else if (i < required) {
            if (NIL_P(missing))
                missing = rb_ary_new();
            rb_ary_push(missing, key);
        }
        if (values)
            values[i] = v;
    }
    if (!NIL_P(missing))
        keyword_error("missing", missing);
    if (!rest && !NIL_P(hash) && values && rb_hash_size_num(hash) > 0)
        keyword_error("unknown", rb_hash_keys(hash));
    return found;
}

VALUE
rb_extract_keywords(VALUE *orighash)
{
    VALUE h = *orighash;
    *orighash = 0;
    return h;
}

/* ---------------------------------------------------------------------
 * Calling Ruby
 * --------------------------------------------------------------------- */

static int obj_respond_to(VALUE obj, ID id, int flags);
static int public_callable(VALUE recv, ID mid);
static VALUE public_send_block_kw(VALUE recv, ID mid, int argc, const VALUE *argv, MrValue block,
                                  int kw_splat);

/* `takes_pass`: a call that names no block has the one `rb_iterate` left
 * for it, if any. */
static inline __attribute__((__always_inline__)) VALUE
funcall_inline(VALUE recv, ID mid, int argc, const VALUE *argv, MrValue block, int takes_pass)
{
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    if (takes_pass && __builtin_expect((block = t->pass_block) != MR_UNDEF, 0))
        t->pass_block = MR_UNDEF;
    MrValue r = api->funcall_sym(saved->ctx, M(recv), (MrSym)mid, argc,
                                 args, block);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    return check(r);
}

static VALUE
funcall_block(VALUE recv, ID mid, int argc, const VALUE *argv, MrValue block)
{
    return funcall_inline(recv, mid, argc, argv, block, 0);
}

/* `argv`, whose last one is passed as keywords when `kw_splat` is set:
 * CRuby converts it with #to_hash (TypeError when it does not respond or
 * answers something else). */
static const VALUE *
kw_args(int argc, const VALUE *argv, int kw_splat)
{
    if (argc <= 0 || !kw_splat || RB_TYPE_P(argv[argc - 1], T_HASH))
        return argv;
    VALUE *a = (VALUE *)frame_buf(sizeof(VALUE) * (size_t)argc);
    memcpy(a, argv, sizeof(VALUE) * (size_t)argc);
    a[argc - 1] = rb_convert_type(argv[argc - 1], T_HASH, "Hash", "to_hash");
    return a;
}

/* funcall_block, with the last argument passed as keywords when
 * `kw_splat` is set (and it is a Hash). */
static VALUE
funcall_block_kw(VALUE recv, ID mid, int argc, const VALUE *argv, MrValue block, int kw_splat)
{
    if (__builtin_expect(kw_splat, 0))
        argv = kw_args(argc, argv, kw_splat);
    if (!kw_splat || argc == 0 || api->size < offsetof(MrApi, funcall_kw) + sizeof(api->funcall_kw))
        return funcall_block(recv, mid, argc, argv, block);
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    MrValue r = api->funcall_kw(saved->ctx, M(recv), (MrSym)mid, argc,
                                args, block, 1);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    return check(r);
}

/*
 * What a CRuby function that does its work without a method call does
 * (`rb_ary_clear`, `rb_hash_delete`, `rb_mod_name`, …): run the builtin
 * monoruby defines for `mid` — searched from `owner` up its ancestors, or
 * from owner's singleton class when `recv` is `owner` (`Time.at`) — so a
 * monkey patch, a subclass's override or a prepended module does not
 * reach it, and its visibility is not checked. On an interpreter without
 * the entry, and where monoruby defines no such builtin, the method call.
 */
static VALUE
builtin_block_kw(VALUE owner, ID mid, VALUE recv, int argc, const VALUE *argv, MrValue block,
                 int kw_splat)
{
    if (!HAVE_API(call_builtin))
        return funcall_block_kw(recv, mid, argc, argv, block, kw_splat);
    if (__builtin_expect(kw_splat, 0))
        argv = kw_args(argc, argv, kw_splat);
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    MrValue r = api->call_builtin(saved->ctx, M(owner), (MrSym)mid, M(recv), argc,
                                  args, block, kw_splat);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    return check(r);
}

static VALUE
builtin_callv(VALUE owner, ID mid, VALUE recv, int argc, const VALUE *argv)
{
    return builtin_block_kw(owner, mid, recv, argc, argv, MR_UNDEF, 0);
}

static VALUE
builtin_call(VALUE owner, ID mid, VALUE recv, int n, ...)
{
    VALUE argv[8];
    va_list ap;
    va_start(ap, n);
    for (int i = 0; i < n && i < 8; i++)
        argv[i] = va_arg(ap, VALUE);
    va_end(ap);
    return builtin_callv(owner, mid, recv, n, argv);
}

/* builtin_call with the receiver as the owner: a singleton method of a
 * class or module (`Time.at`, `GC.start`, `Kernel.format`). */
static VALUE
builtin_calls(ID mid, VALUE recv, int n, ...)
{
    VALUE argv[8];
    va_list ap;
    va_start(ap, n);
    for (int i = 0; i < n && i < 8; i++)
        argv[i] = va_arg(ap, VALUE);
    va_end(ap);
    return builtin_callv(recv, mid, recv, n, argv);
}

/* builtin_call with the receiver's class as the owner: for a function
 * whose receiver may be of several builtin classes (`rb_obj_encoding`). */
static VALUE
builtin_callc(ID mid, VALUE recv, int n, ...)
{
    VALUE argv[8];
    va_list ap;
    va_start(ap, n);
    for (int i = 0; i < n && i < 8; i++)
        argv[i] = va_arg(ap, VALUE);
    va_end(ap);
    return builtin_callv(rb_obj_class(recv), mid, recv, n, argv);
}


VALUE
rb_funcallv_kw(VALUE recv, ID mid, int argc, const VALUE *argv, int kw_splat)
{
    if (!kw_splat)
        return rb_funcallv(recv, mid, argc, argv);
    MrValue block = capi_tp->pass_block;
    if (__builtin_expect(block != MR_UNDEF, 0))
        capi_tp->pass_block = MR_UNDEF;
    return funcall_block_kw(recv, mid, argc, argv, block, kw_splat);
}

VALUE
rb_funcall_passing_block_kw(VALUE recv, ID mid, int argc, const VALUE *argv, int kw_splat)
{
    return funcall_block_kw(recv, mid, argc, argv, frame()->block, kw_splat);
}

VALUE
rb_funcall_with_block_kw(VALUE recv, ID mid, int argc, const VALUE *argv, VALUE procval, int kw_splat)
{
    MrValue block = NIL_P(procval) ? MR_UNDEF : M(procval);
    if (!public_callable(recv, mid))
        return public_send_block_kw(recv, mid, argc, argv, block, kw_splat);
    return funcall_block_kw(recv, mid, argc, argv, block, kw_splat);
}

VALUE
rb_funcallv(VALUE recv, ID mid, int argc, const VALUE *argv)
{
    return funcall_inline(recv, mid, argc, argv, MR_UNDEF, 1);
}

/* The public-only calls (CRuby's rb_funcallv_public, rb_funcall_with_block
 * and its _kw form): a method the receiver has but not publicly goes
 * through `public_send`, which raises the NoMethodError CRuby's call does
 * (or reaches method_missing as it would). */
static int
public_callable(VALUE recv, ID mid)
{
    return obj_respond_to(recv, mid, MR_RESPOND_TO_FUNCALL) || !obj_respond_to(recv, mid, 1 | MR_RESPOND_TO_FUNCALL);
}

static VALUE
public_send_block_kw(VALUE recv, ID mid, int argc, const VALUE *argv, MrValue block, int kw_splat)
{
    VALUE *a = (VALUE *)frame_buf(sizeof(VALUE) * ((size_t)argc + 1));
    a[0] = ID2SYM(mid);
    if (argc > 0)
        memcpy(a + 1, argv, sizeof(VALUE) * (size_t)argc);
    return funcall_block_kw(recv, rb_intern("public_send"), argc + 1, a, block, kw_splat);
}

VALUE
rb_funcallv_public(VALUE recv, ID mid, int argc, const VALUE *argv)
{
    if (!public_callable(recv, mid))
        return public_send_block_kw(recv, mid, argc, argv, MR_UNDEF, 0);
    return rb_funcallv(recv, mid, argc, argv);
}

VALUE
rb_funcall2(VALUE recv, ID mid, int argc, const VALUE *argv)
{
    return rb_funcallv(recv, mid, argc, argv);
}

VALUE
rb_funcall3(VALUE recv, ID mid, int argc, const VALUE *argv)
{
    return rb_funcallv(recv, mid, argc, argv);
}

VALUE
rb_funcall(VALUE recv, ID mid, int n, ...)
{
    VALUE argv[16];
    VALUE *a = argv;
    if (n > 16) {
        a = (VALUE *)frame_buf(sizeof(VALUE) * (size_t)n);
    }
    va_list ap;
    va_start(ap, n);
    for (int i = 0; i < n; i++)
        a[i] = va_arg(ap, VALUE);
    va_end(ap);
    return rb_funcallv(recv, mid, n, a);
}

VALUE
rb_funcall_passing_block(VALUE recv, ID mid, int argc, const VALUE *argv)
{
    return funcall_block(recv, mid, argc, argv, frame()->block);
}

VALUE
rb_funcall_with_block(VALUE recv, ID mid, int argc, const VALUE *argv, VALUE procval)
{
    return rb_funcall_with_block_kw(recv, mid, argc, argv, procval, 0);
}

VALUE
rb_apply(VALUE recv, ID mid, VALUE args)
{
    return rb_funcallv(recv, mid, (int)RARRAY_LEN(args), RARRAY_CONST_PTR(args));
}

VALUE
rb_yield_values2(int argc, const VALUE *argv)
{
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    MrValue r = api->yield_block(saved->ctx, saved->block, argc, args);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    return check(r);
}

VALUE
rb_yield(VALUE val)
{
    if (val == Qundef)
        return rb_yield_values2(0, NULL);
    return rb_yield_values2(1, &val);
}

VALUE
rb_yield_values(int n, ...)
{
    VALUE argv[16];
    if (n > 16)
        rb_raise(rb_eArgError, "rb_yield_values: too many values (%d)", n);
    va_list ap;
    va_start(ap, n);
    for (int i = 0; i < n; i++)
        argv[i] = va_arg(ap, VALUE);
    va_end(ap);
    return rb_yield_values2(n, argv);
}

VALUE
rb_yield_splat(VALUE args)
{
    VALUE ary = rb_check_array_type(args);
    if (NIL_P(ary))
        rb_raise(rb_eArgError, "not an array");
    return rb_yield_values2((int)RARRAY_LEN(ary), RARRAY_CONST_PTR(ary));
}

int
rb_block_given_p(void)
{
    return frame()->block != MR_UNDEF;
}

void
rb_need_block(void)
{
    if (!rb_block_given_p())
        rb_raise(rb_eLocalJumpError, "no block given");
}

VALUE
rb_block_proc(void)
{
    struct capi_frame *f = frame();
    if (f->block == MR_UNDEF)
        return Qnil;
    return check(api->block_to_proc(f->ctx, f->block));
}

VALUE
rb_block_lambda(void)
{
    struct capi_frame *f = frame();
    if (f->block == MR_UNDEF)
        rb_raise(rb_eArgError, "tried to create Proc object without a block");
    return check(api->block_lambda(f->ctx, f->block));
}

VALUE
rb_proc_call(VALUE proc, VALUE args)
{
    return rb_proc_call_with_block(proc, (int)RARRAY_LEN(args), RARRAY_CONST_PTR(args), Qnil);
}

VALUE
rb_proc_call_with_block(VALUE proc, int argc, const VALUE *argv, VALUE passed_proc)
{
    if (!NIL_P(passed_proc))
        return BCALLK(rb_cProc, "call", proc, argc, argv, PROC_BLOCK(passed_proc), 0);
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    MrValue r = api->proc_call(saved->ctx, M(proc), argc, args);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    return check(r);
}

VALUE
rb_obj_is_proc(VALUE obj)
{
    /* Every Proc (a subclass's too: Proc has no allocator) is a PROC
     * cell, and nothing else is: one byte of the header, as CRuby's
     * rb_typeddata_is_kind_of(obj, &proc_data_type) is one compare. */
    if (RB_SPECIAL_CONST_P(obj))
        return Qfalse;
    return ((const unsigned char *)obj)[RB_MONORUBY_CELL_TYPE_OFFSET] == RB_MONORUBY_CELL_PROC
               ? Qtrue
               : Qfalse;
}

VALUE
rb_obj_is_method(VALUE obj)
{
    return rb_obj_is_kind_of(obj, rb_cMethod);
}

/* ---------------------------------------------------------------------
 * Types
 * --------------------------------------------------------------------- */

int
rb_monoruby_heap_type(VALUE obj)
{
    switch (api->type_of(ctx(), M(obj))) {
    case MR_T_UNDEF: return T_UNDEF;
    case MR_T_NIL: return T_NIL;
    case MR_T_TRUE: return T_TRUE;
    case MR_T_FALSE: return T_FALSE;
    case MR_T_INTEGER: return RB_FIXNUM_P(obj) ? T_FIXNUM : T_BIGNUM;
    case MR_T_FLOAT: return T_FLOAT;
    case MR_T_SYMBOL: return T_SYMBOL;
    case MR_T_STRING: return T_STRING;
    case MR_T_ARRAY: return T_ARRAY;
    case MR_T_HASH: return T_HASH;
    case MR_T_CLASS: return T_CLASS;
    case MR_T_MODULE: return T_MODULE;
    case MR_T_PROC: return T_DATA;
    case MR_T_NATIVE: return T_DATA;
    case MR_T_EXCEPTION: return T_OBJECT;
    case MR_T_OBJECT:
        break;
    }
    static const struct {
        VALUE *klass;
        int type;
    } kinds[] = {
        {&rb_cRegexp, T_REGEXP}, {&rb_cStruct, T_STRUCT}, {&rb_cRange, T_STRUCT},
        {&rb_cMatch, T_MATCH}, {&rb_cRational, T_RATIONAL},
        {&rb_cComplex, T_COMPLEX}, {&rb_cIO, T_FILE}, {&rb_cTime, T_DATA},
    };
    for (size_t i = 0; i < sizeof(kinds) / sizeof(kinds[0]); i++) {
        VALUE k = *kinds[i].klass;
        if (!NIL_P(k) && api->is_kind_of(ctx(), M(obj), M(k)))
            return kinds[i].type;
    }
    return T_OBJECT;
}

static const char *
builtin_type_name(int t)
{
    switch (t) {
    case T_NIL: return "nil";
    case T_TRUE: return "true";
    case T_FALSE: return "false";
    case T_FIXNUM: return "Integer";
    case T_BIGNUM: return "Integer";
    case T_FLOAT: return "Float";
    case T_STRING: return "String";
    case T_SYMBOL: return "Symbol";
    case T_ARRAY: return "Array";
    case T_HASH: return "Hash";
    case T_CLASS: return "Class";
    case T_MODULE: return "Module";
    case T_REGEXP: return "Regexp";
    case T_STRUCT: return "Struct";
    case T_DATA: return "Data";
    case T_FILE: return "File";
    case T_MATCH: return "MatchData";
    case T_RATIONAL: return "Rational";
    case T_COMPLEX: return "Complex";
    case T_OBJECT: return "Object";
    }
    return NULL;
}

void
rb_check_type(VALUE v, int t)
{
    int actual = TYPE(v);
    if (actual == t)
        return;
    if (t == T_FIXNUM && actual == T_BIGNUM)
        return;
    const char *expected = builtin_type_name(t);
    const char *got;
    if (NIL_P(v)) got = "nil";
    else if (v == Qtrue) got = "true";
    else if (v == Qfalse) got = "false";
    else got = rb_obj_classname(v);
    if (expected)
        rb_raise(rb_eTypeError, "wrong argument type %s (expected %s)", got, expected);
    rb_raise(rb_eTypeError, "wrong argument type %s", got);
}

/* ---------------------------------------------------------------------
 * Memory and GC
 * --------------------------------------------------------------------- */

void *
ruby_xmalloc(size_t size)
{
    void *p = malloc(size ? size : 1);
    if (!p)
        rb_memerror();
    return p;
}

void *
ruby_xmalloc2(size_t n, size_t size)
{
    if (size && n > SIZE_MAX / size)
        rb_raise(rb_eArgError, "malloc: possible integer overflow");
    return ruby_xmalloc(n * size);
}

void
ruby_malloc_size_overflow(size_t x, size_t y)
{
    rb_raise(rb_eArgError, "malloc: possible integer overflow (%zu*%zu)", x, y);
}

void
ruby_malloc_add_size_overflow(size_t x, size_t y)
{
    rb_raise(rb_eArgError, "malloc: possible integer overflow (%zu+%zu)", x, y);
}

void *
ruby_xcalloc(size_t n, size_t size)
{
    void *p = calloc(n ? n : 1, size ? size : 1);
    if (!p)
        rb_memerror();
    return p;
}

void *
ruby_xrealloc(void *ptr, size_t size)
{
    void *p = realloc(ptr, size ? size : 1);
    if (!p)
        rb_memerror();
    return p;
}

void *
ruby_xrealloc2(void *ptr, size_t n, size_t size)
{
    if (size && n > SIZE_MAX / size)
        rb_raise(rb_eArgError, "realloc: possible integer overflow");
    return ruby_xrealloc(ptr, n * size);
}

void
ruby_xfree(void *ptr)
{
    free(ptr);
}

/*
 * The C globals registered with rb_gc_register_address hold VALUEs in
 * CRuby's layout, so the interpreter cannot read them itself: the layer
 * keeps the list and reports them, converted, from the `mark` of one
 * pinned native object.
 */
static VALUE **capi_roots;
static size_t capi_nroots, capi_roots_cap;
static int capi_roots_made;

static void
roots_mark(void *p, MrMarker *marker)
{
    (void)p;
    for (size_t i = 0; i < capi_nroots; i++) {
        VALUE v = *capi_roots[i];
        if (!RB_SPECIAL_CONST_P(v))
            api->gc_mark(marker, M(v));
    }
}

static const MrNativeOps roots_ops = { "roots", roots_mark, NULL, NULL };

void
rb_gc_register_address(VALUE *addr)
{
    if (!addr)
        return;
    if (!capi_roots_made) {
        VALUE klass = rb_class_new(rb_cObject);
        api->gc_pin(ctx(), M(klass));
        check_rc(api->class_set_alloc(ctx(), M(klass), MR_ALLOC_NATIVE));
        MrValue obj = api->native_new(ctx(), M(klass), &capi_roots, &roots_ops);
        if (obj == MR_UNDEF)
            capi_unwind();
        api->gc_pin(ctx(), obj);
        capi_roots_made = 1;
    }
    if (capi_nroots == capi_roots_cap) {
        size_t cap = capi_roots_cap ? capi_roots_cap * 2 : 16;
        VALUE **n = realloc(capi_roots, cap * sizeof(*n));
        if (!n)
            rb_memerror();
        capi_roots = n;
        capi_roots_cap = cap;
    }
    capi_roots[capi_nroots++] = addr;
}

void
rb_gc_unregister_address(VALUE *addr)
{
    for (size_t i = 0; i < capi_nroots; i++) {
        if (capi_roots[i] == addr) {
            capi_roots[i] = capi_roots[--capi_nroots];
            return;
        }
    }
}

void
rb_global_variable(VALUE *addr)
{
    rb_gc_register_address(addr);
}

void
rb_gc_register_mark_object(VALUE obj)
{
    if (!RB_SPECIAL_CONST_P(obj))
        api->gc_pin(ctx(), M(obj));
}

void
rb_gc_mark(VALUE obj)
{
    if (capi_marker && !RB_SPECIAL_CONST_P(obj))
        api->gc_mark(capi_marker, M(obj));
}

void
rb_gc_mark_maybe(VALUE obj)
{
    rb_gc_mark(obj);
}

void
rb_gc_mark_movable(VALUE obj)
{
    rb_gc_mark(obj);
}

VALUE
rb_gc_location(VALUE obj)
{
    return obj;
}

void
rb_gc(void)
{
    rb_gc_start();
}

VALUE
rb_gc_start(void)
{
    return BCALLS("start", rb_mGC, 0);
}

VALUE
rb_gc_enable(void)
{
    return BCALLS("enable", rb_mGC, 0);
}

VALUE
rb_gc_disable(void)
{
    return BCALLS("disable", rb_mGC, 0);
}

void
rb_gc_writebarrier(VALUE a, VALUE b)
{
    (void)a;
    (void)b;
}

void
rb_gc_writebarrier_unprotect(VALUE obj)
{
    (void)obj;
}

int
rb_during_gc(void)
{
    return 0;
}

/* ---------------------------------------------------------------------
 * Symbols and IDs
 * --------------------------------------------------------------------- */

ID
rb_intern2(const char *name, long len)
{
    MrSym s = api->intern(ctx(), (const uint8_t *)name, (size_t)len);
    if (s == MR_NO_SYM)
        rb_raise(rb_eEncodingError, "invalid symbol name (not UTF-8): %.*s", (int)len, name);
    return (ID)s;
}

ID
(rb_intern)(const char *name)
{
    return rb_intern2(name, (long)strlen(name));
}

ID
rb_intern_str(VALUE str)
{
    return rb_intern2(RSTRING_PTR(str), RSTRING_LEN(str));
}

/* Names live as long as the process, as CRuby's symbol table does. */
static struct {
    ID id;
    char *name;
} *id_names;
static size_t id_names_cap, id_names_len;

const char *
rb_id2name(ID id)
{
    if (id == 0)
        return NULL;
    if (id_names_cap) {
        for (size_t i = (size_t)(id * 2654435761u) & (id_names_cap - 1);; i = (i + 1) & (id_names_cap - 1)) {
            if (id_names[i].id == id)
                return id_names[i].name;
            if (id_names[i].id == 0)
                break;
        }
    }
    VALUE s = rb_sym2str(ID2SYM(id));
    long len = RSTRING_LEN(s);
    char *name = malloc((size_t)len + 1);
    if (!name)
        rb_memerror();
    memcpy(name, RSTRING_PTR(s), (size_t)len);
    name[len] = 0;
    if ((id_names_len + 1) * 2 > id_names_cap) {
        size_t cap = id_names_cap ? id_names_cap * 2 : 64;
        void *table = calloc(cap, sizeof(*id_names));
        if (!table)
            rb_memerror();
        __typeof__(id_names) t = table;
        for (size_t i = 0; i < id_names_cap; i++) {
            if (!id_names[i].id)
                continue;
            size_t j = (size_t)(id_names[i].id * 2654435761u) & (cap - 1);
            while (t[j].id)
                j = (j + 1) & (cap - 1);
            t[j] = id_names[i];
        }
        free(id_names);
        id_names = t;
        id_names_cap = cap;
    }
    size_t i = (size_t)(id * 2654435761u) & (id_names_cap - 1);
    while (id_names[i].id)
        i = (i + 1) & (id_names_cap - 1);
    id_names[i].id = id;
    id_names[i].name = name;
    id_names_len++;
    return name;
}

VALUE
rb_id2sym(ID id)
{
    return ID2SYM(id);
}

ID
rb_sym2id(VALUE sym)
{
    if (!SYMBOL_P(sym))
        rb_raise(rb_eTypeError, "wrong argument type %s (expected Symbol)", rb_obj_classname(sym));
    return SYM2ID(sym);
}

VALUE
rb_sym2str(VALUE sym)
{
    return check(api->sym_to_str(ctx(), M(sym)));
}

VALUE
rb_id2str(ID id)
{
    /* CRuby answers 0 (= Qfalse) for the null ID, as `rb_id2name` answers NULL. */
    if (id == 0)
        return Qfalse;
    return rb_sym2str(ID2SYM(id));
}

VALUE
rb_sym_to_s(VALUE sym)
{
    return rb_sym2str(sym);
}

ID
rb_to_id(VALUE name)
{
    if (SYMBOL_P(name))
        return SYM2ID(name);
    if (RB_TYPE_P(name, T_STRING))
        return rb_intern_str(name);
    VALUE s = rb_check_string_type(name);
    if (NIL_P(s))
        rb_raise(rb_eTypeError, "%+" PRIsVALUE " is not a symbol nor a string", name);
    return rb_intern_str(s);
}

VALUE
rb_to_symbol(VALUE name)
{
    return ID2SYM(rb_to_id(name));
}

ID
rb_check_id(volatile VALUE *namep)
{
    VALUE name = *namep;
    if (SYMBOL_P(name))
        return SYM2ID(name);
    if (RB_TYPE_P(name, T_STRING))
        return rb_intern_str(name);
    return 0;
}

VALUE
rb_check_symbol(volatile VALUE *namep)
{
    ID id = rb_check_id(namep);
    return id ? ID2SYM(id) : Qnil;
}

/* The ID of a name that is already a symbol, 0 if it is not one yet: the
   name is not interned (CRuby's rb_check_id_cstr). Without the ABI entry
   every name counts as new. */
ID
rb_check_id_cstr(const char *ptr, long len, rb_encoding *enc)
{
    (void)enc;
    if (!HAVE_API(intern_check))
        return 0;
    MrSym s = api->intern_check(ctx(), (const uint8_t *)ptr, (size_t)len);
    return s == MR_NO_SYM ? 0 : (ID)s;
}

VALUE
rb_check_symbol_cstr(const char *ptr, long len, rb_encoding *enc)
{
    ID id = rb_check_id_cstr(ptr, len, enc);
    return id ? ID2SYM(id) : Qnil;
}

/* ---------------------------------------------------------------------
 * Classes and methods
 * --------------------------------------------------------------------- */

/* class.c's checks before a class is (re)defined: an existing one must
 * be a class with that superclass, a new one needs a superclass. `outer`
 * is Qundef for rb_define_class, which looks the name up through
 * Object's ancestors and words the messages without the outer name. */
static void
define_class_check(VALUE outer, const char *name, VALUE super)
{
    ID id = rb_intern(name);
    int top = outer == Qundef;
    VALUE where = top ? rb_cObject : outer;
    /* A name Ruby would not accept as a constant (CRuby's C API takes
     * any) cannot be asked about through `const_defined?`. */
    int defined = rb_is_const_id(id) &&
        (top ? rb_const_defined(where, id) : rb_const_defined_at(where, id));
    /* A constant still pending as an autoload is left alone rather than
     * loaded. CRuby counts it as undefined while its feature is being
     * required (ext/socket's Init_socket defining IPSocket under uri's
     * `autoload :IPSocket, "socket"`); monoruby does not tell that case
     * apart, and loading the feature from inside its own require fails. */
    if (defined &&
        !NIL_P(BCALL(rb_cModule, "autoload?", where, 2, ID2SYM(id), top ? Qtrue : Qfalse)))
        defined = 0;
    if (defined) {
        VALUE klass = top ? rb_const_get(where, id) : rb_const_get_at(where, id);
        if (!RB_TYPE_P(klass, T_CLASS)) {
            if (top)
                rb_raise(rb_eTypeError, "%s is not a class (%" PRIsVALUE ")", name, rb_obj_class(klass));
            rb_raise(rb_eTypeError, "%" PRIsVALUE "::%s is not a class (%" PRIsVALUE ")", outer, name,
                     rb_obj_class(klass));
        }
        VALUE sup = rb_class_superclass(klass);
        if (!NIL_P(sup))
            sup = rb_class_real(sup);
        if (sup != super) {
            if (top)
                rb_raise(rb_eTypeError, "superclass mismatch for class %s", name);
            rb_raise(rb_eTypeError,
                     "superclass mismatch for class %" PRIsVALUE "::%s (%" PRIsVALUE " is given but was %" PRIsVALUE ")",
                     outer, name, sup, super);
        }
        return;
    }
    if (!super) {
        if (top)
            rb_raise(rb_eArgError, "no super class for '%s'", name);
        rb_raise(rb_eArgError, "no super class for '%" PRIsVALUE "::%s'", rb_class_path(outer), name);
    }
}

VALUE
rb_define_class_under(VALUE outer, const char *name, VALUE super)
{
    define_class_check(outer, name, super);
    return check(api->define_class(ctx(), M(outer), name, M(super), 0));
}

VALUE
rb_define_class(const char *name, VALUE super)
{
    define_class_check(Qundef, name, super);
    return check(api->define_class(ctx(), MR_UNDEF, name, M(super), 0));
}

VALUE
rb_define_module_under(VALUE outer, const char *name)
{
    return check(api->define_module(ctx(), M(outer), name));
}

VALUE
rb_define_module(const char *name)
{
    return check(api->define_module(ctx(), MR_UNDEF, name));
}

static int
is_module(VALUE v)
{
    int t = TYPE(v);
    return t == T_CLASS || t == T_MODULE;
}

static void
define_cfunc(VALUE klass, const char *name, VALUE (*func)(ANYARGS), int argc, uint32_t flags)
{
    if (argc < -2 || argc > 15)
        rb_raise(rb_eArgError, "arity out of range: %d for -2..15", argc);
    struct capi_method *m = malloc(sizeof(*m));
    if (!m)
        rb_memerror();
    m->func = func;
    m->arity = argc;
    m->mid = rb_intern(name);
    /* `rb_add_method` makes these private whatever the caller asked. */
    if (!(flags & MR_METHOD_SINGLETON) &&
        (strcmp(name, "initialize") == 0 || strcmp(name, "initialize_copy") == 0 ||
         strcmp(name, "initialize_clone") == 0 || strcmp(name, "initialize_dup") == 0 ||
         strcmp(name, "respond_to_missing?") == 0))
        flags |= MR_METHOD_PRIVATE;
    /* `rb_define_method(.., rb_f_notimplement, ..)`: CRuby's
     * VM_METHOD_TYPE_NOTIMPLEMENTED, which respond_to? answers false for. */
    if (func == (VALUE (*)(ANYARGS))rb_f_notimplement)
        flags |= MR_METHOD_NOTIMPLEMENTED;
    /* Every definition is a method of its own, with its own name; two of
     * one function are still `==`, which `func` is for. */
    int arity = argc < 0 ? MR_ARGC_VARIADIC : argc;
    api->define_method_func(ctx(), M(klass), name, capi_dispatch, m, (const void *)func, arity,
                            flags);
    if (api->error_pending(ctx())) {
        /* Not defined, so nothing refers to it. */
        free(m);
        capi_unwind();
    }
}

void
rb_define_method(VALUE klass, const char *name, VALUE (*func)(ANYARGS), int argc)
{
    define_cfunc(klass, name, func, argc, 0);
}

void
rb_define_method_id(VALUE klass, ID mid, VALUE (*func)(ANYARGS), int argc)
{
    define_cfunc(klass, rb_id2name(mid), func, argc, 0);
}

void
rb_define_private_method(VALUE klass, const char *name, VALUE (*func)(ANYARGS), int argc)
{
    define_cfunc(klass, name, func, argc, MR_METHOD_PRIVATE);
}

void
rb_define_protected_method(VALUE klass, const char *name, VALUE (*func)(ANYARGS), int argc)
{
    define_cfunc(klass, name, func, argc, 0);
    BCALL(rb_cModule, "protected", klass, 1, ID2SYM(rb_intern(name)));
}

void
rb_define_singleton_method(VALUE obj, const char *name, VALUE (*func)(ANYARGS), int argc)
{
    if (is_module(obj))
        define_cfunc(obj, name, func, argc, MR_METHOD_SINGLETON);
    else
        define_cfunc(rb_singleton_class(obj), name, func, argc, 0);
}

void
rb_define_module_function(VALUE mod, const char *name, VALUE (*func)(ANYARGS), int argc)
{
    define_cfunc(mod, name, func, argc, MR_METHOD_PRIVATE);
    define_cfunc(mod, name, func, argc, MR_METHOD_SINGLETON);
}

void
rb_define_global_function(const char *name, VALUE (*func)(ANYARGS), int argc)
{
    rb_define_module_function(rb_mKernel, name, func, argc);
}

void
rb_define_alias(VALUE klass, const char *name1, const char *name2)
{
    BCALL(rb_cModule, "alias_method", klass, 2, ID2SYM(rb_intern(name1)), ID2SYM(rb_intern(name2)));
}

void
rb_alias(VALUE klass, ID name1, ID name2)
{
    BCALL(rb_cModule, "alias_method", klass, 2, ID2SYM(name1), ID2SYM(name2));
}

/* eval.c's: a frozen class or module cannot gain or lose methods (a
 * singleton class reports its object). */
void
rb_class_modify_check(VALUE klass)
{
    if (RB_SPECIAL_CONST_P(klass))
        Check_Type(klass, T_CLASS);
    if (!OBJ_FROZEN(klass))
        return;
    if (RTEST(BCALL(rb_cModule, "singleton_class?", klass, 0)))
        klass = BCALL(rb_cClass, "attached_object", klass, 0);
    rb_error_frozen_object(klass);
}

void
rb_undef_method(VALUE klass, const char *name)
{
    /* CRuby's adds the undef entry without looking: a name nothing
     * defines is no error (there is nothing for it to hide either). */
    VALUE sym = ID2SYM(rb_intern(name));
    if (!RTEST(BCALL(rb_cModule, "method_defined?", klass, 1, sym)) &&
        !RTEST(BCALL(rb_cModule, "private_method_defined?", klass, 1, sym))) {
        rb_class_modify_check(klass);
        return;
    }
    BCALL(rb_cModule, "__undef_method", klass, 1, sym);
}

void
rb_undef(VALUE klass, ID id)
{
    BCALL(rb_cModule, "undef_method", klass, 1, ID2SYM(id));
}

void
rb_define_attr(VALUE klass, const char *name, int read, int write)
{
    /* `attr_*` called from C would take the visibility in effect where
     * the extension was required (private at the top level); CRuby's
     * rb_define_attr always defines public accessors. */
    VALUE sym = ID2SYM(rb_intern(name));
    if (read) {
        BCALL(rb_cModule, "attr_reader", klass, 1, sym);
        BCALL(rb_cModule, "public", klass, 1, sym);
    }
    if (write) {
        VALUE setter = rb_str_cat_cstr(rb_str_new_cstr(name), "=");
        BCALL(rb_cModule, "attr_writer", klass, 1, sym);
        BCALL(rb_cModule, "public", klass, 1, rb_str_intern(setter));
    }
}

/* Redefining a constant goes through `const_set`, which warns "already
 * initialized constant" as CRuby's rb_const_set does. A name that is none
 * for a constant in Ruby is set as it is. */
static void
const_set_id(VALUE klass, ID id, const char *name, VALUE val)
{
    if (rb_is_const_id(id) && rb_const_defined_at(klass, id)) {
        BCALL(rb_cModule, "const_set", klass, 2, ID2SYM(id), val);
        return;
    }
    api->const_set(ctx(), M(klass), name, M(val));
    if (api->error_pending(ctx()))
        capi_unwind();
}

void
rb_define_const(VALUE klass, const char *name, VALUE val)
{
    ID id = rb_intern(name);
    if (!rb_is_const_id(id))
        rb_warn("rb_define_const: invalid name '%s' for constant", name);
    const_set_id(klass, id, name, val);
}

void
rb_define_global_const(const char *name, VALUE val)
{
    rb_define_const(rb_cObject, name, val);
}

/*
 * A constant whose name is none in Ruby (`rb_const_set(klass,
 * rb_intern("_type"), v)`): only C code sees it, `Module#const_get` and
 * its kin refusing the name. The value, or Qundef: `klass`'s own, and with
 * `recurse` its ancestors', of which Object counts for `klass == Object`
 * alone with `exclude`.
 */
static VALUE
hidden_const(VALUE klass, ID id, int exclude, int recurse)
{
    const char *name = rb_id2name(id);
    MrValue v = api->const_get(ctx(), M(klass), name);
    if (v != MR_UNDEF || !recurse)
        return v == MR_UNDEF ? Qundef : R(v);
    VALUE ancestors = rb_mod_ancestors(klass);
    long n = RARRAY_LEN(ancestors);
    for (long i = 0; i < n; i++) {
        VALUE mod = rb_ary_entry(ancestors, i);
        if (exclude && mod == rb_cObject && klass != rb_cObject)
            return Qundef;
        v = api->const_get(ctx(), M(mod), name);
        if (v != MR_UNDEF)
            return R(v);
    }
    if (!exclude && RB_TYPE_P(klass, T_MODULE))
        return hidden_const(rb_cObject, id, 0, 1);
    return Qundef;
}

static VALUE
hidden_const_get(VALUE klass, ID id, int exclude, int recurse)
{
    VALUE v = hidden_const(klass, id, exclude, recurse);
    return v == Qundef ? rb_funcall(klass, rb_intern("const_missing"), 1, ID2SYM(id)) : v;
}

VALUE
rb_const_get(VALUE klass, ID id)
{
    if (!rb_is_const_id(id))
        return hidden_const_get(klass, id, 0, 1);
    return BCALL(rb_cModule, "const_get", klass, 1, ID2SYM(id));
}

VALUE
rb_const_get_at(VALUE klass, ID id)
{
    if (!rb_is_const_id(id))
        return hidden_const_get(klass, id, 1, 0);
    return BCALL(rb_cModule, "const_get", klass, 2, ID2SYM(id), Qfalse);
}

int
rb_const_defined(VALUE klass, ID id)
{
    if (!rb_is_const_id(id))
        return hidden_const(klass, id, 0, 1) != Qundef;
    return RTEST(BCALL(rb_cModule, "const_defined?", klass, 1, ID2SYM(id)));
}

int
rb_const_defined_at(VALUE klass, ID id)
{
    if (!rb_is_const_id(id))
        return hidden_const(klass, id, 1, 0) != Qundef;
    return RTEST(BCALL(rb_cModule, "const_defined?", klass, 2, ID2SYM(id), Qfalse));
}

void
rb_const_set(VALUE klass, ID id, VALUE val)
{
    const_set_id(klass, id, rb_id2name(id), val);
}

/* CRuby's variable.c: each segment must be defined directly in the
 * previous one (not inherited from Object), may autoload, and must be a
 * class or module. */
VALUE
rb_path_to_class(VALUE pathname)
{
    VALUE path = rb_str_to_str(pathname);
    const char *p = RSTRING_PTR(path);
    long len = RSTRING_LEN(path);
    const char *pend = p + len;
    VALUE c = rb_cObject;
    if (len == 0 || p[0] == '#')
        rb_raise(rb_eArgError, "can't retrieve anonymous class %" PRIsVALUE, path);
    const char *pbeg = p;
    while (p < pend) {
        while (p < pend && *p != ':')
            p++;
        VALUE seg = rb_str_new(pbeg, p - pbeg);
        if (p < pend) {
            if (p + 1 >= pend || p[1] != ':')
                goto undefined_class;
            p += 2;
            pbeg = p;
        }
        ID id = rb_check_id(&seg);
        if (!id || !RTEST(BCALL(rb_cModule, "const_defined?", c, 2, ID2SYM(id), Qfalse)))
            goto undefined_class;
        c = BCALL(rb_cModule, "const_get", c, 2, ID2SYM(id), Qfalse);
        int t = RB_SPECIAL_CONST_P(c) ? -1 : TYPE(c);
        if (t != T_CLASS && t != T_MODULE)
            rb_raise(rb_eTypeError, "%" PRIsVALUE " does not refer to class/module", path);
    }
    return c;
undefined_class:
    rb_raise(rb_eArgError, "undefined class/module %" PRIsVALUE,
             rb_str_subseq(path, 0, p - RSTRING_PTR(path)));
}

VALUE
rb_path2class(const char *path)
{
    return rb_path_to_class(rb_str_new_cstr(path));
}

void
rb_include_module(VALUE klass, VALUE module)
{
    BCALL(rb_cModule, "include", klass, 1, module);
}

void
rb_extend_object(VALUE obj, VALUE module)
{
    BCALL(rb_cObject, "extend", obj, 1, module);
}

void
rb_prepend_module(VALUE klass, VALUE module)
{
    BCALL(rb_cModule, "prepend", klass, 1, module);
}

VALUE
rb_class_new_instance(int argc, const VALUE *argv, VALUE klass)
{
    /* allocate + initialize, as CRuby's does: not `klass.new`, which an
     * extension's own `new` (StringIO.new) calls this to implement. The
     * calling method's block goes on to initialize. */
    VALUE obj = rb_obj_alloc(klass);
    rb_obj_call_init(obj, argc, argv);
    return obj;
}

VALUE
rb_obj_alloc(VALUE klass)
{
    /* object.c's: the class's allocator, not a call of `allocate`. */
    if (HAVE_API(obj_alloc))
        return check(api->obj_alloc(ctx(), M(klass)));
    return BCALL(rb_cClass, "allocate", klass, 0);
}

VALUE
rb_mod_name(VALUE mod)
{
    return BCALL(rb_cModule, "name", mod, 0);
}

VALUE
rb_class_name(VALUE klass)
{
    VALUE name = rb_mod_name(klass);
    return NIL_P(name) ? rb_obj_as_string(klass) : name;
}

VALUE
rb_class_path(VALUE klass)
{
    return rb_class_name(klass);
}

const char *
rb_class2name(VALUE klass)
{
    VALUE name = rb_class_name(klass);
    long len = RSTRING_LEN(name);
    char *buf = frame_buf((size_t)len + 1);
    memcpy(buf, RSTRING_PTR(name), (size_t)len);
    buf[len] = 0;
    return buf;
}

const char *
rb_obj_classname(VALUE obj)
{
    return rb_class2name(rb_obj_class(obj));
}

VALUE
rb_class_superclass(VALUE klass)
{
    return BCALL(rb_cClass, "superclass", klass, 0);
}

/* The first ancestor that is neither a singleton class nor (CRuby) an
 * iclass; monoruby's superclass chain has no iclasses. */
VALUE
rb_class_real(VALUE klass)
{
    if (!klass)
        return 0;
    while (klass != Qnil && RTEST(BCALL(rb_cModule, "singleton_class?", klass, 0)))
        klass = rb_class_superclass(klass);
    return klass;
}

VALUE
rb_singleton_class(VALUE obj)
{
    return BCALL(rb_cObject, "singleton_class", obj, 0);
}

VALUE
rb_class_of(VALUE obj)
{
    return check(api->class_of(ctx(), M(obj)));
}

VALUE
rb_obj_class(VALUE obj)
{
    /* CRuby's rb_class_real(CLASS_OF(obj)): a class's own class is
       Class, not its metaclass (`no implicit conversion of Class`). */
    if (HAVE_API(obj_class))
        return check(api->obj_class(ctx(), M(obj)));
    return rb_class_of(obj);
}

VALUE
rb_obj_is_kind_of(VALUE obj, VALUE klass)
{
    if (!is_module(klass))
        rb_raise(rb_eTypeError, "class or module required");
    return api->is_kind_of(ctx(), M(obj), M(klass)) ? Qtrue : Qfalse;
}

VALUE
rb_obj_is_instance_of(VALUE obj, VALUE klass)
{
    return rb_obj_class(obj) == klass ? Qtrue : Qfalse;
}

VALUE
rb_class_inherited_p(VALUE mod, VALUE arg)
{
    if (RB_SPECIAL_CONST_P(arg) || !is_module(arg))
        rb_raise(rb_eTypeError, "compared with non class/module");
    return BCALL(rb_cModule, "<=", mod, 1, arg);
}

/* CRuby's rb_obj_respond_to: a respond_to? the program defined is
 * called; the builtin one is answered by the interpreter without a call
 * (the method table, then a user respond_to_missing?). Either may run
 * Ruby, so the frame is kept across it as for a funcall. Bit 1 of *flags*
 * (MR_RESPOND_TO_FUNCALL) asks as rb_check_funcall does: blind to the
 * refinements of the Ruby frame that called in. */
static int
obj_respond_to(VALUE obj, ID id, int flags)
{
    if (!HAVE_API(obj_respond_to))
        return RTEST(rb_funcall(obj, rb_intern("respond_to?"), 2, ID2SYM(id), (flags & 1) ? Qtrue : Qfalse));
    struct capi_frame *saved = frame();
    if (capi_ios)
        io_out_all();
    struct capi_thread *t = frame_leave(saved);
    int r = api->obj_respond_to(saved->ctx, M(obj), (MrSym)id, flags);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    if (r < 0)
        capi_unwind();
    return r;
}

int
rb_obj_respond_to(VALUE obj, ID id, int priv)
{
    return obj_respond_to(obj, id, priv ? 1 : 0);
}

int
rb_respond_to(VALUE obj, ID id)
{
    return rb_obj_respond_to(obj, id, 0);
}

VALUE
rb_check_funcall(VALUE recv, ID mid, int argc, const VALUE *argv)
{
    if (!HAVE_API(check_funcall)) {
        /* The probe reads the method table as the call below does: with
           no refinement, whatever scope called into the extension. */
        if (!obj_respond_to(recv, mid, 1 | MR_RESPOND_TO_FUNCALL))
            return Qundef;
        return rb_funcallv(recv, mid, argc, argv);
    }
    /* CRuby's protocol: a respond_to? the program defined, the method
     * when there is one, and respond_to_missing? / method_missing
     * otherwise. An object that only claims to respond gives Qundef.
     * Like the fallback above, it sees no refinement. */
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    int answered = 0;
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    MrValue r = api->check_funcall(saved->ctx, M(recv), (MrSym)mid, argc,
                                   args, &answered);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    VALUE v = check(r);
    return answered ? v : Qundef;
}

/* ---------------------------------------------------------------------
 * Objects
 * --------------------------------------------------------------------- */

/*
 * The primitives, not the methods: an extension that defines its own
 * `freeze` (msgpack's Factory) calls rb_obj_freeze from it, as CRuby's
 * sets the flag directly.
 */
VALUE
rb_obj_freeze(VALUE obj)
{
    if (HAVE_API(obj_freeze)) {
        api->obj_freeze(ctx(), M(obj));
        return obj;
    }
    BCALL(rb_cObject, "freeze", obj, 0);
    return obj;
}

VALUE
rb_obj_frozen_p(VALUE obj)
{
    if (api->size >= offsetof(MrApi, obj_frozen) + sizeof(api->obj_frozen))
        return api->obj_frozen(ctx(), M(obj)) ? Qtrue : Qfalse;
    return BCALL(rb_cObject, "frozen?", obj, 0);
}

void
rb_check_frozen(VALUE obj)
{
    if (OBJ_FROZEN(obj)) {
        VALUE exc = rb_exc_new_str(rb_eFrozenError,
                                   rb_sprintf("can't modify frozen %" PRIsVALUE ": %+" PRIsVALUE,
                                              rb_obj_class(obj), obj));
        rb_exc_raise(exc);
    }
}

/* OBJ_INIT_COPY's callee: the checks `Object#initialize_copy` makes
 * before an extension copies its own state. */
VALUE
rb_obj_init_copy(VALUE obj, VALUE orig)
{
    if (obj == orig)
        return obj;
    rb_check_frozen(obj);
    if (rb_obj_class(obj) != rb_obj_class(orig))
        rb_raise(rb_eTypeError, "initialize_copy should take same class object");
    return obj;
}

VALUE
rb_obj_dup(VALUE obj)
{
    return BCALL(rb_cObject, "dup", obj, 0);
}

VALUE
rb_obj_clone(VALUE obj)
{
    return BCALL(rb_cObject, "clone", obj, 0);
}

VALUE
rb_obj_id(VALUE obj)
{
    return BCALL(rb_cObject, "object_id", obj, 0);
}

VALUE
rb_obj_hide(VALUE obj)
{
    return obj;
}

VALUE
rb_obj_reveal(VALUE obj, VALUE klass)
{
    (void)klass;
    return obj;
}

VALUE
rb_equal(VALUE a, VALUE b)
{
    if (a == b)
        return Qtrue;
    return RTEST(rb_funcall(a, rb_intern("=="), 1, b)) ? Qtrue : Qfalse;
}

int
rb_eql(VALUE a, VALUE b)
{
    if (a == b)
        return 1;
    return RTEST(rb_funcall(a, rb_intern("eql?"), 1, b));
}

/* hash.c's obj_any_hash: whatever #hash answers is brought into Fixnum
 * range, a Bignum by its low word and anything else by #to_int. */
VALUE
rb_hash(VALUE obj)
{
    VALUE hval = rb_funcall(obj, rb_intern("hash"), 0);
    while (!FIXNUM_P(hval)) {
        if (RB_TYPE_P(hval, T_BIGNUM)) {
            unsigned long ul;
            int sign = rb_integer_pack(hval, &ul, 1, sizeof(ul), 0, INTEGER_PACK_NATIVE_BYTE_ORDER);
            if (sign < 0)
                hval = LONG2FIX((long)(ul | (unsigned long)FIXNUM_MIN));
            else
                hval = LONG2FIX((long)(ul & (unsigned long)FIXNUM_MAX));
        }
        else
            hval = rb_to_int(hval);
    }
    return hval;
}

VALUE
rb_inspect(VALUE obj)
{
    return rb_obj_as_string(rb_funcall(obj, rb_intern("inspect"), 0));
}

VALUE
rb_obj_as_string(VALUE obj)
{
    if (RB_TYPE_P(obj, T_STRING))
        return obj;
    VALUE s = rb_funcall(obj, rb_intern("to_s"), 0);
    if (!RB_TYPE_P(s, T_STRING))
        return rb_any_to_s(obj);
    return s;
}

VALUE
rb_any_to_s(VALUE obj)
{
    /* Kernel#to_s's own "#<Class:0x...>" for the real class, as object.c's
     * rb_any_to_s builds it. */
    return BCALL(rb_cObject, "to_s", obj, 0);
}

void
rb_p(VALUE obj)
{
    BCALLS("p", rb_mKernel, 1, obj);
}

VALUE
rb_eval_string(const char *str)
{
    return BCALLS("eval", rb_mKernel, 1, rb_str_new_cstr(str));
}

static VALUE
eval_string_body(VALUE str)
{
    return BCALLS("eval", rb_mKernel, 1, str);
}

VALUE
rb_eval_string_protect(const char *str, int *state)
{
    return rb_protect(eval_string_body, rb_str_new_cstr(str), state);
}

VALUE
rb_require(const char *feature)
{
    return BCALLS("require", rb_mKernel, 1, rb_str_new_cstr(feature));
}

VALUE
rb_f_require(VALUE self, VALUE feature)
{
    (void)self;
    return BCALLS("require", rb_mKernel, 1, feature);
}

VALUE
rb_obj_instance_variables(VALUE obj)
{
    return BCALL(rb_cObject, "instance_variables", obj, 0);
}

/* The instance variables #instance_variables lists: the hidden ones
 * (ivar_name below) are not among them. */
void
rb_ivar_foreach(VALUE obj, int (*func)(ID, VALUE, st_data_t), st_data_t arg)
{
    /* A class's or module's table holds its class variables as well
       (CRuby keeps both in one). */
    if (!RB_SPECIAL_CONST_P(obj) && is_module(obj)) {
        VALUE cvars = BCALL(rb_cModule, "class_variables", obj, 1, Qfalse);
        long m = RARRAY_LEN(cvars);
        for (long i = 0; i < m; i++) {
            VALUE sym = rb_ary_entry(cvars, i);
            VALUE v = BCALL(rb_cModule, "class_variable_get", obj, 1, sym);
            if (func(SYM2ID(sym), v, arg) == ST_STOP)
                return;
        }
    }
    VALUE names = rb_obj_instance_variables(obj);
    long n = RARRAY_LEN(names);
    for (long i = 0; i < n; i++) {
        ID id = SYM2ID(rb_ary_entry(names, i));
        if (func(id, rb_ivar_get(obj, id), arg) == ST_STOP)
            break;
    }
}

/* The block form takes the block of the running C method, as CRuby's
 * does. */
VALUE
rb_obj_instance_eval(int argc, const VALUE *argv, VALUE self)
{
    return BCALLK(rb_cBasicObject, "instance_eval", self, argc, argv,
                         argc == 0 ? frame()->block : MR_UNDEF, 0);
}

VALUE
rb_obj_instance_exec(int argc, const VALUE *argv, VALUE self)
{
    return BCALLK(rb_cBasicObject, "instance_exec", self, argc, argv, frame()->block, 0);
}

VALUE
rb_mod_module_eval(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLK(rb_cModule, "module_eval", mod, argc, argv,
                         argc == 0 ? frame()->block : MR_UNDEF, 0);
}

VALUE
rb_mod_module_exec(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLK(rb_cModule, "module_exec", mod, argc, argv, frame()->block, 0);
}

/* A name without '@' is CRuby's hidden instance variable (sqlite3's
 * "-aggregators"): monoruby keeps those under a '/' prefix, which
 * #instance_variables, Marshal and inspect leave out. */
static const char *
ivar_name(const char *name, char buf[256])
{
    if (name[0] == '@' || name[0] == '/')
        return name;
    size_t len = strlen(name);
    if (len > 254)
        rb_raise(rb_eNameError, "hidden instance variable name too long");
    buf[0] = '/';
    memcpy(buf + 1, name, len + 1);
    return buf;
}

VALUE
rb_iv_get(VALUE obj, const char *name)
{
    char buf[256];
    return check(api->ivar_get(ctx(), M(obj), ivar_name(name, buf)));
}

VALUE
rb_iv_set(VALUE obj, const char *name, VALUE val)
{
    char buf[256];
    check_rc(api->ivar_set(ctx(), M(obj), ivar_name(name, buf), M(val)));
    return val;
}

/* The name the interpreter keeps the instance variable `id` under, as
 * an MrSym: `id` itself for `@x` (or an already '/'-spelled name), the
 * '/' spelling of a hidden one (`rb_intern("vm")`, see ivar_name). An
 * extension asks with the same few IDs over and over (liquid-c reads
 * its VM out of the Context's hidden `vm` on every render), so the
 * answers are kept in a small direct-mapped cache instead of building
 * and interning the '/' name each time. MR_NO_SYM when the name is
 * unknown or too long. */
#define IVAR_SYM_CACHE 64
static struct {
    ID id;
    MrSym sym;
} ivar_sym_cache[IVAR_SYM_CACHE];

static MrSym
ivar_sym(ID id)
{
    size_t i = (size_t)(id * 2654435761u) & (IVAR_SYM_CACHE - 1);
    if (id != 0 && ivar_sym_cache[i].id == id)
        return ivar_sym_cache[i].sym;
    const char *name = rb_id2name(id);
    if (!name)
        return MR_NO_SYM;
    MrSym sym = (MrSym)id;
    if (name[0] != '@' && name[0] != '/') {
        char buf[256];
        size_t len = strlen(name);
        if (len > 254)
            return MR_NO_SYM;
        buf[0] = '/';
        memcpy(buf + 1, name, len + 1);
        sym = (MrSym)rb_intern2(buf, (long)len + 1);
    }
    ivar_sym_cache[i].id = id;
    ivar_sym_cache[i].sym = sym;
    return sym;
}

VALUE
rb_ivar_get(VALUE obj, ID id)
{
    if (HAVE_API(ivar_get_sym)) {
        MrSym sym = ivar_sym(id);
        if (sym != MR_NO_SYM)
            return check(api->ivar_get_sym(ctx(), M(obj), sym));
    }
    return rb_iv_get(obj, rb_id2name(id));
}

VALUE
rb_ivar_set(VALUE obj, ID id, VALUE val)
{
    if (HAVE_API(ivar_set_sym)) {
        MrSym sym = ivar_sym(id);
        if (sym != MR_NO_SYM) {
            check_rc(api->ivar_set_sym(ctx(), M(obj), sym, M(val)));
            return val;
        }
    }
    return rb_iv_set(obj, rb_id2name(id), val);
}

VALUE
rb_ivar_defined(VALUE obj, ID id)
{
    /* instance_variable_defined? rejects a hidden name; the table has no
     * "defined" query, so a hidden one set to nil reads as undefined. */
    const char *name = rb_id2name(id);
    if (name[0] != '@')
        /* rb_ivar_get's cached symbol: digest.c asks for its classes'
         * `metadata` on every call. */
        return NIL_P(rb_ivar_get(obj, id)) ? Qfalse : Qtrue;
    return BCALL(rb_cObject, "instance_variable_defined?", obj, 1, ID2SYM(id));
}

VALUE
rb_attr_get(VALUE obj, ID id)
{
    return rb_ivar_get(obj, id);
}

VALUE
rb_cvar_get(VALUE klass, ID id)
{
    return BCALL(rb_cModule, "class_variable_get", klass, 1, ID2SYM(id));
}

void
rb_cvar_set(VALUE klass, ID id, VALUE val)
{
    BCALL(rb_cModule, "class_variable_set", klass, 2, ID2SYM(id), val);
}

VALUE
rb_cv_get(VALUE klass, const char *name)
{
    return rb_cvar_get(klass, rb_intern(name));
}

void
rb_cv_set(VALUE klass, const char *name, VALUE val)
{
    rb_cvar_set(klass, rb_intern(name), val);
}

static int
valid_gvar_name(const char *name)
{
    if (name[0] != '$' || !name[1])
        return 0;
    for (const char *p = name + 1; *p; p++) {
        if (!(*p == '_' || (*p >= 'a' && *p <= 'z') || (*p >= 'A' && *p <= 'Z') ||
              (*p >= '0' && *p <= '9') || (unsigned char)*p >= 0x80))
            return 0;
    }
    return 1;
}

/* `$name`, with or without the `$`, in a buffer of `size` bytes. */
static const char *
gvar_name(const char *name, char *buf, size_t size)
{
    snprintf(buf, size, "%s%s", name[0] == '$' ? "" : "$", name);
    if (!valid_gvar_name(buf))
        rb_raise(rb_eNameError, "'%s' is not allowed as a global variable name", buf);
    return buf;
}

VALUE
rb_gv_get(const char *name)
{
    char buf[256];
    if (api->size >= offsetof(MrApi, gvar_get) + sizeof(api->gvar_get)) {
        snprintf(buf, sizeof(buf), "%s%s", name[0] == '$' ? "" : "$", name);
        return root(R(api->gvar_get(ctx(), buf)));
    }
    return rb_eval_string(gvar_name(name, buf, sizeof(buf)));
}

VALUE
rb_gv_set(const char *name, VALUE val)
{
    if (api->size >= offsetof(MrApi, gvar_set) + sizeof(api->gvar_set)) {
        char buf[256];
        snprintf(buf, sizeof(buf), "%s%s", name[0] == '$' ? "" : "$", name);
        check_rc(api->gvar_set(ctx(), buf, M(val)));
        return val;
    }
    char gv[256], code[300];
    snprintf(code, sizeof(code), "->(v) { %s = v }", gvar_name(name, gv, sizeof(gv)));
    return rb_funcall(rb_eval_string(code), rb_intern("call"), 1, val);
}

/* ---------------------------------------------------------------------
 * Hooked global variables (rb_define_variable and its relatives)
 * --------------------------------------------------------------------- */

/*
 * One per name handed to the interpreter's `gvar_hook`: the interpreter
 * calls the two dispatchers below with the record, and they call the
 * extension's getter and setter with CRuby's arguments. `var` is what
 * CRuby keeps as the entry's data: the extension's VALUE slot for
 * rb_define_variable / rb_define_hooked_variable, NULL for a virtual
 * variable, and the value itself (cast) once rb_gvar_undef_setter made
 * the variable a plain one. The marker keeps what `var` reaches alive
 * from one pinned native object.
 */
struct capi_gvar {
    ID id;
    VALUE *var;
    rb_gvar_getter_t *getter;
    rb_gvar_setter_t *setter;
    rb_gvar_marker_t *marker;
    struct capi_gvar *next;
};

static struct capi_gvar *capi_gvars;
static int capi_gvars_rooted;

static struct capi_gvar *
gvar_record(ID id)
{
    for (struct capi_gvar *g = capi_gvars; g; g = g->next)
        if (g->id == id)
            return g;
    return NULL;
}

static void
gvars_mark(void *p, MrMarker *marker)
{
    (void)p;
    /* A collection can run on a thread that never entered this extension. */
    struct capi_thread *t = capi_own();
    MrMarker *saved = t->marker;
    t->marker = marker;
    for (struct capi_gvar *g = capi_gvars; g; g = g->next)
        g->marker(g->var);
    t->marker = saved;
}

static const MrNativeOps gvars_ops = { "gvars", gvars_mark, NULL, NULL };

/* The hooks run under a frame of their own, as a method does: a raise
 * inside one lands here and is left pending for the interpreter. */
static MrValue
gvar_get_dispatch(MrContext *c, void *data)
{
    struct capi_gvar *g = data;
    struct capi_frame fr;
    struct capi_frame *volatile fp = &fr;
    volatile MrValue result = MR_UNDEF;
    frame_init(&fr, c, MR_UNDEF, NULL, NULL);
    capi_own()->cur = &fr;
    if (_setjmp(fr.jb) == 0)
        result = M(g->getter(g->id, g->var));
    free_bufs(fp);
    capi_cur = fp->prev;
    return result;
}

static int
gvar_set_dispatch(MrContext *c, void *data, MrValue val)
{
    struct capi_gvar *g = data;
    struct capi_frame fr;
    struct capi_frame *volatile fp = &fr;
    volatile int rc = -1;
    frame_init(&fr, c, MR_UNDEF, NULL, NULL);
    capi_own()->cur = &fr;
    if (_setjmp(fr.jb) == 0) {
        g->setter(R(val), g->id, g->var);
        rc = 0;
    }
    free_bufs(fp);
    capi_cur = fp->prev;
    return rc;
}

VALUE
rb_gvar_undef_getter(ID id, VALUE *data)
{
    (void)data;
    rb_warning("global variable '%s' not initialized", rb_id2name(id));
    return Qnil;
}

/* The first assignment to a virtual variable without a setter of its
 * own makes it a plain one holding the value, as in CRuby. */
void
rb_gvar_undef_setter(VALUE val, ID id, VALUE *data)
{
    (void)data;
    struct capi_gvar *g = gvar_record(id);
    if (!g)
        rb_raise(rb_eNameError, "%s is not a hooked global variable", rb_id2name(id));
    g->getter = rb_gvar_val_getter;
    g->setter = rb_gvar_val_setter;
    g->marker = rb_gvar_val_marker;
    g->var = (VALUE *)val;
}

void
rb_gvar_undef_marker(VALUE *var)
{
    (void)var;
}

/* A plain variable keeps its value in the data pointer itself. */
VALUE
rb_gvar_val_getter(ID id, VALUE *data)
{
    (void)id;
    return (VALUE)data;
}

void
rb_gvar_val_setter(VALUE val, ID id, VALUE *data)
{
    (void)data;
    struct capi_gvar *g = gvar_record(id);
    if (!g)
        rb_raise(rb_eNameError, "%s is not a hooked global variable", rb_id2name(id));
    g->var = (VALUE *)val;
}

void
rb_gvar_val_marker(VALUE *var)
{
    VALUE v = (VALUE)var;
    if (v)
        rb_gc_mark_maybe(v);
}

VALUE
rb_gvar_var_getter(ID id, VALUE *var)
{
    (void)id;
    return var ? *var : Qnil;
}

void
rb_gvar_var_setter(VALUE val, ID id, VALUE *var)
{
    (void)id;
    *var = val;
}

void
rb_gvar_var_marker(VALUE *var)
{
    if (var)
        rb_gc_mark_maybe(*var);
}

void
rb_gvar_readonly_setter(VALUE val, ID id, VALUE *var)
{
    (void)val;
    (void)var;
    rb_raise(rb_eNameError, "%s is a read-only variable", rb_id2name(id));
}

/*
 * The one registration behind the four `rb_define_*_variable`: as in
 * CRuby, a missing getter reads `*var`, a missing setter writes it. The
 * read-only setter is left to the interpreter, whose NameError is the
 * same.
 */
void
rb_define_hooked_variable(const char *name, VALUE *var, rb_gvar_getter_t *getter, rb_gvar_setter_t *setter)
{
    char buf[256];
    ID id = rb_intern(gvar_name(name, buf, sizeof(buf)));
    if (!capi_gvars_rooted) {
        VALUE klass = rb_class_new(rb_cObject);
        api->gc_pin(ctx(), M(klass));
        check_rc(api->class_set_alloc(ctx(), M(klass), MR_ALLOC_NATIVE));
        MrValue obj = api->native_new(ctx(), M(klass), &capi_gvars, &gvars_ops);
        if (obj == MR_UNDEF)
            capi_unwind();
        api->gc_pin(ctx(), obj);
        capi_gvars_rooted = 1;
    }
    struct capi_gvar *g = gvar_record(id);
    if (!g) {
        g = malloc(sizeof(*g));
        if (!g)
            rb_memerror();
        g->id = id;
        g->next = capi_gvars;
        capi_gvars = g;
    }
    g->var = var;
    g->getter = getter ? getter : rb_gvar_var_getter;
    g->setter = setter ? setter : rb_gvar_var_setter;
    g->marker = rb_gvar_var_marker;
    api->gvar_hook(ctx(), (MrSym)id, g, gvar_get_dispatch,
                   g->setter == rb_gvar_readonly_setter ? NULL : gvar_set_dispatch);
}

void
rb_define_virtual_variable(const char *name, rb_gvar_getter_t *getter, rb_gvar_setter_t *setter)
{
    rb_define_hooked_variable(name, NULL, getter ? getter : rb_gvar_val_getter,
                              setter ? setter : rb_gvar_readonly_setter);
}

void
rb_define_variable(const char *name, VALUE *var)
{
    rb_define_hooked_variable(name, var, NULL, NULL);
}

void
rb_define_readonly_variable(const char *name, const VALUE *var)
{
    rb_define_hooked_variable(name, (VALUE *)var, NULL, rb_gvar_readonly_setter);
}

VALUE
rb_Integer(VALUE v)
{
    return BCALLS("Integer", rb_mKernel, 1, v);
}

VALUE
rb_Float(VALUE v)
{
    return BCALLS("Float", rb_mKernel, 1, v);
}

VALUE
rb_String(VALUE v)
{
    return BCALLS("String", rb_mKernel, 1, v);
}

VALUE
rb_Complex(VALUE real, VALUE imag)
{
    return BCALLS("Complex", rb_mKernel, 2, real, imag);
}

VALUE
rb_complex_new(VALUE real, VALUE imag)
{
    return rb_Complex(real, imag);
}

VALUE
rb_Rational(VALUE num, VALUE den)
{
    return BCALLS("Rational", rb_mKernel, 2, num, den);
}

VALUE
rb_rational_new(VALUE num, VALUE den)
{
    return rb_Rational(num, den);
}

/* File.path(obj): `to_path` when the object responds to it, then a
 * String, as CRuby's FilePathValue coerces a path argument. */
VALUE
rb_get_path(VALUE obj)
{
    return BCALLS("path", rb_cFile, 1, obj);
}

VALUE
rb_rational_raw(VALUE num, VALUE den)
{
    return rb_Rational(num, den);
}

VALUE
rb_rational_num(VALUE rat)
{
    return BCALL(rb_cRational, "numerator", rat, 0);
}

VALUE
rb_rational_den(VALUE rat)
{
    return BCALL(rb_cRational, "denominator", rat, 0);
}

/* What CRuby names in a failed coercion / comparison: special constants
 * and Floats by value, everything else by class. */
static VALUE
coerce_desc(VALUE y)
{
    if (RB_SPECIAL_CONST_P(y) || RB_FLOAT_TYPE_P(y))
        return rb_inspect(y);
    return rb_obj_class(y);
}

/* `y.coerce(x)` into `*x`, `*y`; 0 (or TypeError, with `err`) when `y`
 * has no `coerce` or it does not answer a pair. */
static int
num_coerce(VALUE *x, VALUE *y, int err)
{
    VALUE ary = rb_check_funcall(*y, rb_intern("coerce"), 1, x);
    if (ary == Qundef) {
        if (err)
            rb_raise(rb_eTypeError, "%" PRIsVALUE " can't be coerced into %" PRIsVALUE,
                     coerce_desc(*y), rb_obj_class(*x));
        return 0;
    }
    if (!RB_TYPE_P(ary, T_ARRAY) || RARRAY_LEN(ary) != 2) {
        if (err)
            rb_raise(rb_eTypeError, "coerce must return [x, y]");
        return 0;
    }
    *x = rb_ary_entry(ary, 0);
    *y = rb_ary_entry(ary, 1);
    return 1;
}

VALUE
rb_num_coerce_bin(VALUE x, VALUE y, ID func)
{
    num_coerce(&x, &y, 1);
    return rb_funcall(x, func, 1, y);
}

VALUE
rb_num_coerce_cmp(VALUE x, VALUE y, ID func)
{
    if (!num_coerce(&x, &y, 0))
        return Qnil;
    return rb_funcall(x, func, 1, y);
}

VALUE
rb_num_coerce_relop(VALUE x, VALUE y, ID func)
{
    VALUE x0 = x, y0 = y, c;
    if (!num_coerce(&x, &y, 0) || NIL_P(c = rb_funcall(x, func, 1, y)))
        rb_raise(rb_eArgError, "comparison of %" PRIsVALUE " with %" PRIsVALUE " failed",
                 rb_obj_class(x0), coerce_desc(y0));
    return c;
}

VALUE
rb_cstr_to_inum(const char *str, int base, int badcheck)
{
    /* bignum.c reads a C string with length -1, and rb_int_parse_cstr
     * looks for a 0x / 0b / 0o / 0 prefix only when the length is more
     * than 1: base 0 parses decimal here. */
    if (base <= 0)
        base = base < -1 ? -base : 10;
    return rb_str_to_inum(rb_str_new_cstr(str), base, badcheck);
}

VALUE
rb_int_positive_pow(long x, unsigned long y)
{
    return BCALL(rb_cInteger, "**", LONG2NUM(x), 1, ULONG2NUM(y));
}

VALUE
rb_marshal_dump(VALUE obj, VALUE port)
{
    VALUE marshal = rb_const_get(rb_cObject, rb_intern("Marshal"));
    if (NIL_P(port))
        return BCALLS("dump", marshal, 1, obj);
    return BCALLS("dump", marshal, 2, obj, port);
}

VALUE
rb_marshal_load(VALUE port)
{
    return BCALLS("load", rb_const_get(rb_cObject, rb_intern("Marshal")), 1, port);
}


VALUE
rb_backref_get(void)
{
    if (HAVE_API(backref_get))
        return root(R(api->backref_get(ctx())));
    return BCALLS("last_match", rb_cRegexp, 0);
}

void
rb_backref_set(VALUE md)
{
    if (HAVE_API(backref_set))
        api->backref_set(ctx(), M(md));
}

/* CRuby copies the *generic* instance variables -- those of an object
 * with no ivar slots of its own (T_DATA, T_STRING, ...); a T_OBJECT's
 * are not generic and are left alone. */
void
rb_copy_generic_ivar(VALUE clone, VALUE obj)
{
    if (RB_SPECIAL_CONST_P(obj) || RB_TYPE_P(obj, T_OBJECT))
        return;
    VALUE names = rb_obj_instance_variables(obj);
    long i, n = RARRAY_LEN(names);
    for (i = 0; i < n; i++) {
        ID id = rb_to_id(rb_ary_entry(names, i));
        rb_ivar_set(clone, id, rb_ivar_get(obj, id));
    }
}

/* CRuby exports these without declaring them in its public headers. */
VALUE rb_syserr_new_path_in(const char *func_name, int n, VALUE path);
NORETURN(void rb_syserr_fail_path_in(const char *func_name, int n, VALUE path));
NORETURN(void rb_sys_fail_path_in(const char *func_name, VALUE path));
void rb_class_modify_check(VALUE klass);
VALUE rb_ident_hash_new(void);
int rb_thread_check_trap_pending(void);
void rb_gc_mark_values(long n, const VALUE *values);
VALUE rb_gc_disable_no_rest(void);
VALUE rb_gcd(VALUE x, VALUE y);
VALUE rb_gcd_normal(VALUE x, VALUE y);

/* A C pointer carried through a Ruby value (an Integer, which the
 * collector does not follow). */
static VALUE
ptr2num(const void *p)
{
    return ULL2NUM((unsigned long long)(uintptr_t)p);
}

static void *
num2ptr(VALUE v)
{
    return (void *)(uintptr_t)NUM2ULL(v);
}

static VALUE block_proc_new(rb_block_call_func_t func, VALUE arg, VALUE block, int iterates);
static const struct capi_method *last_func(const struct capi_frame *f);
static ID block_callee(const struct capi_frame *f);

/* The size block of an enumerator with a C size function: data is
 * [size_fn, obj, args, enumerator]. */
static VALUE
enum_size_call(RB_BLOCK_CALL_FUNC_ARGLIST(yielded_arg, data))
{
    (void)yielded_arg;
    (void)argc;
    (void)argv;
    (void)blockarg;
    rb_enumerator_size_func *fn = (rb_enumerator_size_func *)num2ptr(RARRAY_AREF(data, 0));
    return fn(RARRAY_AREF(data, 1), RARRAY_AREF(data, 2), RARRAY_AREF(data, 3));
}

VALUE
rb_enumeratorize_with_size_kw(VALUE obj, VALUE meth, int argc, const VALUE *argv,
                              rb_enumerator_size_func *size_fn, int kw_splat)
{
    VALUE *args = ALLOCA_N(VALUE, argc + 1);
    args[0] = meth;
    if (argc > 0)
        memcpy(args + 1, argv, sizeof(VALUE) * argc);
    if (!size_fn)
        return BCALLK(rb_cObject, "to_enum", obj, argc + 1, args, MR_UNDEF, kw_splat);
    /* `to_enum`'s size block calls size_fn(obj, args, enumerator); the
     * enumerator goes into the block's data once it exists. */
    VALUE data = rb_ary_new_from_args(4, ptr2num((const void *)(uintptr_t)size_fn), obj,
                                      rb_ary_new_from_values(argc, argv), Qnil);
    VALUE blk = block_proc_new(enum_size_call, data, Qnil, 0);
    VALUE e = BCALLK(rb_cObject, "to_enum", obj, argc + 1, args, M(blk), kw_splat);
    rb_ary_store(data, 3, e);
    return e;
}

VALUE
rb_enumeratorize_with_size(VALUE obj, VALUE meth, int argc, const VALUE *argv,
                           rb_enumerator_size_func *size_fn)
{
    return rb_enumeratorize_with_size_kw(obj, meth, argc, argv, size_fn, 0);
}

VALUE
rb_enumeratorize(VALUE obj, VALUE meth, int argc, const VALUE *argv)
{
    return rb_enumeratorize_with_size_kw(obj, meth, argc, argv, NULL, 0);
}

/* In a C function run as a block, both are those of the method the block
 * was made in. */
ID
rb_frame_this_func(void)
{
    const struct capi_method *m = last_func(frame()->owner);
    return m ? m->mid : 0;
}

ID
rb_frame_callee(void)
{
    const struct capi_frame *f = frame()->owner;
    if (!f->method)
        return block_callee(f);
    MrValue name = api->frame_callee(ctx());
    return name == MR_UNDEF ? f->method->mid : SYM2ID(R(name));
}

VALUE
rb_Array(VALUE v)
{
    return BCALLS("Array", rb_mKernel, 1, v);
}

VALUE
rb_Hash(VALUE v)
{
    return BCALLS("Hash", rb_mKernel, 1, v);
}

/* The Integer `to_int` makes of `v`, which is none itself; `v` when it
 * has no `to_int`. The interpreter's own conversion (`int_get`) is to a
 * C `long`, so an answer beyond `long` (a `to_int` of 2**63 given to
 * NUM2ULL) has to be taken here. It words the error for a value with no
 * `to_int`, so that one is left to it; a `to_int` answering something
 * else is refused here, in CRuby's words, having been called once. */
static VALUE
to_int_value(VALUE v)
{
    static ID id_to_int;
    if (RB_SPECIAL_CONST_P(v) || RB_FLOAT_TYPE_P(v))
        return v;
    if (!id_to_int)
        id_to_int = rb_intern("to_int");
    if (!obj_respond_to(v, id_to_int, 1 | MR_RESPOND_TO_FUNCALL))
        return v;
    VALUE r = rb_funcall(v, id_to_int, 0);
    if (!RB_INTEGER_TYPE_P(r)) {
        /* Not handed on to the core, which would call `to_int` again. */
        const char *cname = rb_obj_classname(v);
        rb_raise(rb_eTypeError, "can't convert %s to Integer (%s#to_int gives %s)",
                 cname, cname, rb_obj_classname(r));
    }
    return r;
}

VALUE
rb_to_int(VALUE v)
{
    if (RB_INTEGER_TYPE_P(v))
        return v;
    v = to_int_value(v);
    if (RB_INTEGER_TYPE_P(v))
        return v;
    int64_t i;
    if (!api->int_get(ctx(), M(v), &i))
        capi_unwind();
    return LONG2NUM(i);
}

VALUE
rb_to_float(VALUE v)
{
    if (RB_FLOAT_TYPE_P(v))
        return v;
    return rb_float_new(rb_num2dbl(v));
}

VALUE
rb_check_to_integer(VALUE v, const char *method)
{
    if (RB_INTEGER_TYPE_P(v))
        return v;
    if (!obj_respond_to(v, rb_intern(method), 1 | MR_RESPOND_TO_FUNCALL))
        return Qnil;
    VALUE r = rb_funcall(v, rb_intern(method), 0);
    return RB_INTEGER_TYPE_P(r) ? r : Qnil;
}

VALUE
rb_check_convert_type(VALUE v, int type, const char *tname, const char *method)
{
    if (TYPE(v) == type)
        return v;
    /* An immediate (an Integer port, a Symbol family, nil) without the
     * method is answered by method lookup alone: that is the common case
     * (the socket extension asks every argument for `to_str`), and a
     * `respond_to?` call costs a dispatch. */
    if (RB_SPECIAL_CONST_P(v) && !api->respond_to(ctx(), M(v), method))
        return Qnil;
    if (!obj_respond_to(v, rb_intern(method), 1 | MR_RESPOND_TO_FUNCALL))
        return Qnil;
    VALUE r = rb_funcall(v, rb_intern(method), 0);
    if (NIL_P(r))
        return Qnil;
    if (TYPE(r) != type)
        rb_raise(rb_eTypeError, "can't convert %s to %s (%s#%s gives %s)", rb_obj_classname(v),
                 tname, rb_obj_classname(v), method, rb_obj_classname(r));
    return r;
}

static const char *
implicit_name(VALUE v)
{
    if (NIL_P(v)) return "nil";
    if (v == Qtrue) return "true";
    if (v == Qfalse) return "false";
    return NULL;
}

VALUE
rb_convert_type(VALUE v, int type, const char *tname, const char *method)
{
    if (TYPE(v) == type)
        return v;
    VALUE r = rb_check_convert_type(v, type, tname, method);
    if (NIL_P(r)) {
        const char *special = implicit_name(v);
        if (special)
            rb_raise(rb_eTypeError, "no implicit conversion of %s into %s", special, tname);
        rb_raise(rb_eTypeError, "no implicit conversion of %s into %s", rb_obj_classname(v), tname);
    }
    return r;
}

int
rb_cmpint(VALUE val, VALUE a, VALUE b)
{
    if (NIL_P(val))
        rb_raise(rb_eArgError, "comparison of %" PRIsVALUE " with %" PRIsVALUE " failed",
                 rb_obj_class(a), rb_obj_class(b));
    if (FIXNUM_P(val)) {
        long l = FIX2LONG(val);
        return l > 0 ? 1 : l < 0 ? -1 : 0;
    }
    if (RTEST(BCALL(rb_cInteger, ">", val, 1, INT2FIX(0))))
        return 1;
    if (RTEST(BCALL(rb_cInteger, "<", val, 1, INT2FIX(0))))
        return -1;
    return 0;
}

/* ---------------------------------------------------------------------
 * Numbers
 * --------------------------------------------------------------------- */

VALUE
rb_int2inum(intptr_t n)
{
    if (RB_FIXABLE(n))
        return INT2FIX(n);
    return root(R(api->int_new((int64_t)n)));
}

VALUE
rb_int2big(intptr_t n)
{
    return rb_int2inum(n);
}

VALUE
rb_ll2inum(long long n)
{
    return rb_int2inum((intptr_t)n);
}

VALUE
rb_uint2inum(uintptr_t n)
{
    if (n <= (uintptr_t)INTPTR_MAX)
        return rb_int2inum((intptr_t)n);
    /* 2**63 and above: (n >> 1) * 2 + (n & 1). */
    VALUE half = rb_int2inum((intptr_t)(n >> 1));
    VALUE twice = BCALL(rb_cInteger, "*", half, 1, INT2FIX(2));
    return BCALL(rb_cInteger, "+", twice, 1, INT2FIX(n & 1));
}

VALUE
rb_uint2big(uintptr_t n)
{
    return rb_uint2inum(n);
}

VALUE
rb_ull2inum(unsigned long long n)
{
    return rb_uint2inum((uintptr_t)n);
}

/* numeric.c's FLOAT_OUT_OF_RANGE. */
#define LONG_MIN_MINUS_ONE ((double)LONG_MIN - 1)
#define LONG_MAX_PLUS_ONE (2 * (double)(LONG_MAX / 2 + 1))
#define ULONG_MAX_PLUS_ONE (2 * (double)(ULONG_MAX / 2 + 1))
#define LONG_MIN_MINUS_ONE_IS_LESS_THAN(n) \
    (LONG_MIN_MINUS_ONE == (double)LONG_MIN ? LONG_MIN <= (n) : LONG_MIN_MINUS_ONE < (n))

static void
float_out_of_range(VALUE v, const char *type)
{
    char buf[24], *sp;
    double d = RFLOAT_VALUE(v);
    /* CRuby's own snprintf (BSD vfprintf) spells these NaN / Inf. */
    if (isnan(d))
        snprintf(buf, sizeof(buf), "NaN");
    else if (isinf(d))
        snprintf(buf, sizeof(buf), "%sInf", d < 0 ? "-" : "");
    else
        snprintf(buf, sizeof(buf), "%-.10g", d);
    if ((sp = strchr(buf, ' ')) != 0)
        *sp = '\0';
    rb_raise(rb_eRangeError, "float %s out of range of %s", buf, type);
}

long
rb_num2long(VALUE v)
{
    if (FIXNUM_P(v))
        return FIX2LONG(v);
    if (NIL_P(v))
        rb_raise(rb_eTypeError, "no implicit conversion from nil to integer");
    if (RB_FLOAT_TYPE_P(v)) {
        double d = RFLOAT_VALUE(v);
        if (d < LONG_MAX_PLUS_ONE && LONG_MIN_MINUS_ONE_IS_LESS_THAN(d))
            return (long)d;
        float_out_of_range(v, "integer");
    }
    int64_t i;
    if (!api->int_get(ctx(), M(v), &i))
        capi_unwind();
    return (long)i;
}

/* CRuby names the C type in the range error, so a `long long` ask on a
 * value `long` cannot hold says 'long long', not 'long'. */
long long
rb_num2ll(VALUE v)
{
    /* A Fixnum is 63-bit here, so the outer sixty-fourth of `long long`'s
     * range is T_BIGNUM; `rb_num2long` takes those, and what it rejects
     * is reported in `long long`'s name. */
    if (RB_TYPE_P(v, T_BIGNUM)) {
        VALUE two63 = BCALL(rb_cInteger, "<<", INT2FIX(1), 1, INT2FIX(63));
        VALUE min = BCALL(rb_cInteger, "-@", two63, 0);
        if (RTEST(BCALL(rb_cInteger, "<", v, 1, min)) ||
            !RTEST(BCALL(rb_cInteger, "<", v, 1, two63)))
            rb_raise(rb_eRangeError, "bignum too big to convert into 'long long'");
    }
    return rb_num2long(v);
}

/* An Integer in 2**63...2**64, as its low 64 bits; 0 when `v` is not. */
static int
num2u64_big(VALUE v, uint64_t *out)
{
    if (!RB_TYPE_P(v, T_BIGNUM))
        return 0;
    VALUE two64 = BCALL(rb_cInteger, "<<", INT2FIX(1), 1, INT2FIX(64));
    if (RTEST(BCALL(rb_cInteger, "<", v, 1, INT2FIX(0))) ||
        !RTEST(BCALL(rb_cInteger, "<", v, 1, two64)))
        return 0;
    VALUE hi = BCALL(rb_cInteger, ">>", v, 1, INT2FIX(32));
    VALUE lo = BCALL(rb_cInteger, "&", v, 1, LONG2NUM(0xffffffffL));
    *out = ((uint64_t)FIX2LONG(hi) << 32) | (uint64_t)FIX2LONG(lo);
    return 1;
}

/* A Bignum `num2u64_big` did not take and a `long` cannot hold either:
 * the two range errors of bignum.c's `big2ull` / `big2ulong`, by its
 * magnitude. Returns for one a `long` holds (-2**63 ... -2**62 is a
 * Bignum here), which `rb_num2long` then converts. */
static void
unsigned_big_range(VALUE v, const char *type)
{
    if (!RB_TYPE_P(v, T_BIGNUM))
        return;
    VALUE two63 = BCALL(rb_cInteger, "<<", INT2FIX(1), 1, INT2FIX(63));
    VALUE two64 = BCALL(rb_cInteger, "<<", INT2FIX(1), 1, INT2FIX(64));
    VALUE mag = BCALL(rb_cInteger, "abs", v, 0);
    if (!RTEST(BCALL(rb_cInteger, "<", mag, 1, two64)))
        rb_raise(rb_eRangeError, "bignum too big to convert into '%s'", type);
    if (RTEST(BCALL(rb_cInteger, ">", mag, 1, two63)))
        rb_raise(rb_eRangeError, "bignum out of range of %s", type);
}

/* The unsigned conversions word a nil differently from `rb_num2long`
 * (numeric.c `rb_num2ulong_internal`, `rb_num2ull`). */
static void
unsigned_nil_check(VALUE v)
{
    if (NIL_P(v))
        rb_raise(rb_eTypeError, "no implicit conversion of nil into Integer");
}

unsigned long
rb_num2ulong(VALUE v)
{
    uint64_t u;
    if (RB_FIXNUM_P(v))
        return (unsigned long)FIX2LONG(v);
    unsigned_nil_check(v);
    if (!RB_INTEGER_TYPE_P(v))
        v = to_int_value(v);
    if (RB_FLOAT_TYPE_P(v)) {
        double d = RFLOAT_VALUE(v);
        if (d < ULONG_MAX_PLUS_ONE && LONG_MIN_MINUS_ONE_IS_LESS_THAN(d))
            return d < 0 ? (unsigned long)(long)d : (unsigned long)d;
        float_out_of_range(v, "integer");
    }
    if (num2u64_big(v, &u))
        return (unsigned long)u;
    unsigned_big_range(v, "unsigned long");
    return (unsigned long)rb_num2long(v);
}

unsigned long long
rb_num2ull(VALUE v)
{
    uint64_t u;
    if (RB_FIXNUM_P(v))
        return (unsigned long long)FIX2LONG(v);
    unsigned_nil_check(v);
    if (!RB_INTEGER_TYPE_P(v))
        v = to_int_value(v);
    if (RB_FLOAT_TYPE_P(v)) {
        double d = RFLOAT_VALUE(v);
        if (d < ULONG_MAX_PLUS_ONE && LONG_MIN_MINUS_ONE_IS_LESS_THAN(d))
            return d < 0 ? (unsigned long long)(long long)d : (unsigned long long)d;
        float_out_of_range(v, "unsigned long long");
    }
    if (num2u64_big(v, &u))
        return u;
    unsigned_big_range(v, "unsigned long long");
    return (unsigned long long)rb_num2long(v);
}

static void
out_of_range(long n, const char *ty)
{
    rb_raise(rb_eRangeError, "integer %ld too %s to convert to '%s'", n, n < 0 ? "small" : "big", ty);
}

long
rb_num2int(VALUE v)
{
    long n = rb_num2long(v);
    if (n < INT_MIN || n > INT_MAX)
        out_of_range(n, "int");
    return n;
}

long
rb_fix2int(VALUE v)
{
    return rb_num2int(v);
}

unsigned long
rb_num2uint(VALUE v)
{
    unsigned_nil_check(v);
    long n = rb_num2long(v);
    if (n < INT_MIN || n > (long)UINT_MAX)
        out_of_range(n, "unsigned int");
    return (unsigned long)(unsigned int)n;
}

unsigned long
rb_fix2uint(VALUE v)
{
    return rb_num2uint(v);
}

short
rb_num2short(VALUE v)
{
    long n = rb_num2long(v);
    if (n < SHRT_MIN || n > SHRT_MAX)
        out_of_range(n, "short");
    return (short)n;
}

unsigned short
rb_num2ushort(VALUE v)
{
    long n = rb_num2long(v);
    if (n < SHRT_MIN || n > USHRT_MAX)
        out_of_range(n, "unsigned short");
    return (unsigned short)n;
}

double
rb_num2dbl(VALUE v)
{
    double d;
    /* object.c's implicit_conversion_to_float: these are not converted
     * through #to_f. */
    if (NIL_P(v))
        rb_raise(rb_eTypeError, "no implicit conversion to float from nil");
    if (v == Qtrue)
        rb_raise(rb_eTypeError, "no implicit conversion to float from true");
    if (v == Qfalse)
        rb_raise(rb_eTypeError, "no implicit conversion to float from false");
    if (RB_TYPE_P(v, T_STRING))
        rb_raise(rb_eTypeError, "no implicit conversion to float from string");
    if (!api->float_get(ctx(), M(v), &d))
        capi_unwind();
    return d;
}

VALUE
rb_float_new(double d)
{
    return root(R(api->float_new(d)));
}

VALUE
rb_float_new_in_heap(double d)
{
    return rb_float_new(d);
}

double
rb_float_value(VALUE v)
{
    return rb_num2dbl(v);
}

char
rb_num2chr(VALUE v)
{
    if (RB_TYPE_P(v, T_STRING) && RSTRING_LEN(v) >= 1)
        return RSTRING_PTR(v)[0];
    return (char)(NUM2INT(v) & 0xff);
}

/* ---------------------------------------------------------------------
 * Strings
 * --------------------------------------------------------------------- */

char *
rb_monoruby_rstring_ptr(VALUE str)
{
    size_t len;
    uint8_t *p = api->size >= offsetof(MrApi, str_rptr) + sizeof(api->str_rptr)
                     ? api->str_rptr(ctx(), M(str), &len)
                     : api->str_cptr(ctx(), M(str), &len);
    if (!p)
        capi_unwind();
    return (char *)p;
}

long
rb_monoruby_rstring_len(VALUE str)
{
    size_t len;
    if (!api->str_ptr(ctx(), M(str), &len))
        capi_unwind();
    return (long)len;
}

static VALUE
force_encoding(VALUE str, const char *name)
{
    BCALL(rb_cString, "force_encoding", str, 1, rb_str_new_cstr(name));
    return str;
}

VALUE
rb_str_new(const char *ptr, long len)
{
    if (len < 0)
        rb_raise(rb_eArgError, "negative string size (or size too big)");
    if (!ptr && len > 0) {
        /* `len` zero bytes, with room for the terminator RSTRING_PTR
         * writes: made from a zeroed buffer at once when it is small, which
         * spares growing the String twice (recv buffers). A larger one is
         * left unfilled, as CRuby leaves it, with room for the terminator,
         * so RSTRING_PTR does not reallocate it either and the pages the
         * extension never writes are never touched (puma reads with
         * read_nonblock(65536) on every request). */
        static const uint8_t zeros[1024];
        if ((size_t)len < sizeof(zeros)) {
            VALUE s = check(api->bytes_new(ctx(), zeros, (size_t)len + 1));
            check_rc(api->str_resize(ctx(), M(s), (size_t)len));
            return s;
        }
        if (HAVE_API(bytes_new_uninit))
            return check(api->bytes_new_uninit(ctx(), (size_t)len));
        VALUE s = check(api->bytes_new(ctx(), (const uint8_t *)"", 0));
        check_rc(api->str_resize(ctx(), M(s), (size_t)len));
        return s;
    }
    return check(api->bytes_new(ctx(), (const uint8_t *)ptr, (size_t)len));
}

/* A hidden-in-CRuby scratch String; here an ordinary one of `len` zero bytes. */
VALUE
rb_str_tmp_new(long len)
{
    return rb_str_new(NULL, len);
}

VALUE
rb_str_new_cstr(const char *ptr)
{
    return rb_str_new(ptr, (long)strlen(ptr));
}

VALUE
rb_str_new_static(const char *ptr, long len)
{
    return rb_str_new(ptr, len);
}

VALUE
rb_str_new_frozen(VALUE str)
{
    if (OBJ_FROZEN(str))
        return str;
    return rb_obj_freeze(rb_str_dup(str));
}

VALUE
rb_str_new_shared(VALUE str)
{
    return rb_str_dup(str);
}

/* An instance of `obj`'s class in `obj`'s encoding (string.c's
 * str_enc_new), made without running #initialize. */
VALUE
rb_str_new_with_class(VALUE obj, const char *ptr, long len)
{
    VALUE s = rb_enc_str_new(ptr, len, rb_enc_get(obj));
    VALUE klass = rb_obj_class(obj);
    if (klass == rb_cString)
        return s;
    VALUE r = rb_obj_alloc(klass);
    BCALL(rb_cString, "replace", r, 1, s);
    return r;
}

VALUE
rb_str_buf_new(long capa)
{
    /* An empty String whose buffer already holds `capa` (zeroed) bytes:
     * C fills it through RSTRING_PTR and then rb_str_set_len, which
     * keeps what was written (the ABI's `str_resize` contract). */
    VALUE s = rb_str_new("", 0);
    if (capa > 0)
        check_rc(api->str_modify_expand(ctx(), M(s), (size_t)capa));
    return s;
}

VALUE
rb_str_buf_new_cstr(const char *ptr)
{
    return rb_str_new_cstr(ptr);
}

VALUE
rb_usascii_str_new(const char *ptr, long len)
{
    VALUE str = rb_str_new(ptr, len);
    if (HAVE_API(str_set_enc)) {
        int rc = api->str_set_enc(ctx(), M(str), "US-ASCII");
        if (rc == 0)
            return str;
        if (rc == -1)
            capi_unwind();
    }
    return force_encoding(str, "US-ASCII");
}

VALUE
rb_usascii_str_new_cstr(const char *ptr)
{
    return rb_usascii_str_new(ptr, (long)strlen(ptr));
}

VALUE
rb_utf8_str_new(const char *ptr, long len)
{
    if (len < 0)
        rb_raise(rb_eArgError, "negative string size (or size too big)");
    if (!ptr)
        return force_encoding(rb_str_new(NULL, len), "UTF-8");
    return check(api->str_new(ctx(), (const uint8_t *)ptr, (size_t)len));
}

VALUE
rb_utf8_str_new_static(const char *ptr, long len)
{
    return rb_utf8_str_new(ptr, len);
}

VALUE
rb_utf8_str_new_cstr(const char *ptr)
{
    return rb_utf8_str_new(ptr, (long)strlen(ptr));
}

/* CRuby's string.c: the external, locale and filesystem constructors are
 * `rb_external_str_new_with_enc` with the encoding in question. */
VALUE
rb_external_str_new(const char *ptr, long len)
{
    return rb_external_str_new_with_enc(ptr, len, rb_default_external_encoding());
}

VALUE
rb_external_str_new_cstr(const char *ptr)
{
    return rb_external_str_new_with_enc(ptr, (long)strlen(ptr), rb_default_external_encoding());
}

VALUE
rb_locale_str_new(const char *ptr, long len)
{
    return rb_external_str_new_with_enc(ptr, len, rb_locale_encoding());
}

VALUE
rb_locale_str_new_cstr(const char *ptr)
{
    return rb_external_str_new_with_enc(ptr, (long)strlen(ptr), rb_locale_encoding());
}

VALUE
rb_filesystem_str_new(const char *ptr, long len)
{
    return rb_external_str_new_with_enc(ptr, len, rb_filesystem_encoding());
}

VALUE
rb_filesystem_str_new_cstr(const char *ptr)
{
    return rb_external_str_new_with_enc(ptr, (long)strlen(ptr), rb_filesystem_encoding());
}

VALUE
rb_str_cat(VALUE str, const char *ptr, long len)
{
    if (len < 0)
        rb_raise(rb_eArgError, "negative string size (or size too big)");
    check_rc(api->str_cat(ctx(), M(str), (const uint8_t *)ptr, (size_t)len));
    return str;
}

VALUE
rb_str_cat_cstr(VALUE str, const char *ptr)
{
    return rb_str_cat(str, ptr, (long)strlen(ptr));
}

/* `ptr` is NUL-terminated ASCII text, appended as characters of `str`'s
 * encoding: `"\n"` is the two bytes 0A 00 on a UTF-16LE string.
 * StringIO#gets builds its default record separator for a UTF-16 /
 * UTF-32 buffer this way. Only those four encodings have another form
 * for an ASCII character: the rest of the encodings that are not
 * ASCII-compatible are dummies (UTF-16 and UTF-32 without a byte order,
 * UTF-7, ISO-2022-JP, ...), whose characters are single bytes as far as
 * string.c's rb_enc_mbcput knows, so they take the bytes as they are. */
VALUE
rb_str_buf_cat_ascii(VALUE str, const char *ptr)
{
    rb_encoding *enc = rb_enc_get(str);
    int width = 0, little = 0;
    if (!rb_enc_asciicompat(enc)) {
        const char *name = enc->name;
        if (!strncasecmp(name, "UTF-16", 6))
            width = 2;
        else if (!strncasecmp(name, "UTF-32", 6))
            width = 4;
        if (width && !strcasecmp(name + 6, "LE"))
            little = 1;
        else if (width && strcasecmp(name + 6, "BE"))
            width = 0;
    }
    if (!width)
        return rb_str_cat_cstr(str, ptr);
    char buf[64];
    while (*ptr) {
        int n = 0;
        memset(buf, 0, sizeof(buf));
        for (; *ptr && n < (int)sizeof(buf); ptr++, n += width)
            buf[n + (little ? 0 : width - 1)] = *ptr;
        rb_str_cat(str, buf, n);
    }
    return str;
}

VALUE
rb_str_buf_append(VALUE str, VALUE str2)
{
    StringValue(str2);
    if (HAVE_API(str_append) && RB_TYPE_P(str, T_STRING)) {
        check_rc(api->str_append(ctx(), M(str), M(str2)));
        return str;
    }
    /* The cases string.c appends without a change of encoding: the same
     * encoding, or ASCII-only text onto an ASCII-compatible string. */
    if (HAVE_API(str_cat) && str != str2 && RB_TYPE_P(str, T_STRING)) {
        rb_encoding *e1 = rb_enc_get(str), *e2 = rb_enc_get(str2);
        if (e1 == e2 ||
            (rb_enc_asciicompat(e1) && rb_enc_str_coderange(str2) == ENC_CODERANGE_7BIT)) {
            /* The bytes as they are: no terminator is needed, so a view
             * of the middle of a buffer is not copied out. */
            size_t len;
            const uint8_t *p = api->str_ptr(ctx(), M(str2), &len);
            if (!p)
                capi_unwind();
            check_rc(api->str_cat(ctx(), M(str), p, len));
            return str;
        }
    }
    return BCALL(rb_cString, "<<", str, 1, str2);
}

VALUE
rb_str_append(VALUE str, VALUE str2)
{
    return rb_str_buf_append(str, str2);
}

VALUE
rb_str_concat(VALUE str, VALUE obj)
{
    return BCALL(rb_cString, "<<", str, 1, obj);
}

VALUE
rb_str_plus(VALUE a, VALUE b)
{
    return BCALL(rb_cString, "+", a, 1, b);
}

VALUE
rb_str_times(VALUE str, VALUE times)
{
    return BCALL(rb_cString, "*", str, 1, times);
}

VALUE
rb_str_dup(VALUE str)
{
    if (HAVE_API(str_dup) && RB_TYPE_P(str, T_STRING))
        return check(api->str_dup(ctx(), M(str)));
    return BCALL(rb_cString, "dup", str, 0);
}

VALUE
rb_str_resurrect(VALUE str)
{
    return rb_str_dup(str);
}

VALUE
rb_str_freeze(VALUE str)
{
    return rb_obj_freeze(str);
}

VALUE
rb_str_length(VALUE str)
{
    return BCALL(rb_cString, "length", str, 0);
}

long
rb_str_strlen(VALUE str)
{
    return NUM2LONG(rb_str_length(str));
}

VALUE
rb_str_substr(VALUE str, long beg, long len)
{
    return BCALL(rb_cString, "[]", str, 2, LONG2NUM(beg), LONG2NUM(len));
}

VALUE
rb_str_subseq(VALUE str, long beg, long len)
{
    if (HAVE_API(str_subseq) && RB_TYPE_P(str, T_STRING))
        return check(api->str_subseq(ctx(), M(str), (int64_t)beg, (int64_t)len));
    return BCALL(rb_cString, "byteslice", str, 2, LONG2NUM(beg), LONG2NUM(len));
}

VALUE
rb_str_equal(VALUE a, VALUE b)
{
    return rb_equal(a, b);
}

int
rb_str_cmp(VALUE a, VALUE b)
{
    return rb_cmpint(BCALL(rb_cString, "<=>", a, 1, b), a, b);
}

st_index_t
rb_str_hash(VALUE str)
{
    return (st_index_t)NUM2LONG(rb_hash(str));
}

/* CRuby seeds this per process; what callers rely on is that equal
 * bytes hash equal within one process, which st_hash gives. */
st_index_t
rb_memhash(const void *ptr, long len)
{
    return rb_st_hash(ptr, (size_t)len, 0);
}

VALUE
rb_str_inspect(VALUE str)
{
    return rb_inspect(str);
}

VALUE
rb_str_dump(VALUE str)
{
    return BCALL(rb_cString, "dump", str, 0);
}

VALUE
rb_str_split(VALUE str, const char *sep)
{
    return BCALL(rb_cString, "split", str, 1, rb_str_new_cstr(sep));
}

VALUE
rb_str_intern(VALUE str)
{
    return BCALL(rb_cString, "to_sym", str, 0);
}

VALUE
rb_str_to_str(VALUE obj)
{
    return rb_convert_type(obj, T_STRING, "String", "to_str");
}

VALUE
rb_string_value(volatile VALUE *ptr)
{
    VALUE s = *ptr;
    if (!RB_TYPE_P(s, T_STRING)) {
        s = rb_str_to_str(s);
        *ptr = s;
    }
    return s;
}

char *
rb_string_value_ptr(volatile VALUE *ptr)
{
    VALUE s = rb_string_value(ptr);
    return RSTRING_PTR(s);
}

char *
rb_string_value_cstr(volatile VALUE *ptr)
{
    VALUE s = rb_string_value(ptr);
    /* The NUL-terminated buffer: a shared view is detached first. */
    size_t n;
    char *p = (char *)api->str_cptr(ctx(), M(s), &n);
    if (!p)
        capi_unwind();
    long len = (long)n;
    /* string.c's str_null_check: a wide encoding looks for a NUL
     * character, not a NUL byte. */
    int minlen = rb_enc_mbminlen(rb_enc_get(s));
    if (minlen > 1) {
        for (long i = 0; i + minlen <= len; i += minlen) {
            int zero = 1;
            for (int j = 0; j < minlen; j++)
                if (p[i + j]) {
                    zero = 0;
                    break;
                }
            if (zero)
                rb_raise(rb_eArgError, "string contains null char");
        }
    }
    else if (memchr(p, 0, (size_t)len))
        rb_raise(rb_eArgError, "string contains null byte");
    return p;
}

VALUE
rb_check_string_type(VALUE obj)
{
    return rb_check_convert_type(obj, T_STRING, "String", "to_str");
}

VALUE
rb_str_resize(VALUE str, long len)
{
    if (len < 0)
        rb_raise(rb_eArgError, "negative string size (or size too big)");
    check_rc(api->str_resize(ctx(), M(str), (size_t)len));
    return str;
}

void
rb_str_set_len(VALUE str, long len)
{
    rb_str_resize(str, len);
}

void
rb_str_modify(VALUE str)
{
    rb_check_frozen(str);
    /* Detach a shared buffer (RSTRING_PTR hands a shared view's bytes out
     * in place), so the bytes RSTRING_PTR gives from here on are this
     * string's own to write. `str_modify` writes no terminator, which
     * would land on a byte the extension wrote past the length (recv into
     * an `rb_str_modify_expand`ed buffer, then rb_str_modify +
     * rb_str_set_len). */
    if (api->str_modify(ctx(), M(str)) != 0)
        capi_unwind();
}

void
rb_str_modify_expand(VALUE str, long expand)
{
    if (expand < 0)
        rb_raise(rb_eArgError, "negative expanding string size");
    rb_check_frozen(str);
    if (expand >= LONG_MAX - RSTRING_LEN(str))
        rb_raise(rb_eArgError, "argument out of range");
    if (api->str_modify_expand(ctx(), M(str), (size_t)expand) != 0)
        capi_unwind();
}

VALUE
rb_str_to_inum(VALUE str, int base, int badcheck)
{
    if (HAVE_API(str_to_inum) && RB_TYPE_P(str, T_STRING))
        return check(api->str_to_inum(ctx(), M(str), base, badcheck));
    if (badcheck)
        return BCALLS("Integer", rb_mKernel, 2, str, INT2FIX(base));
    return BCALL(rb_cString, "to_i", str, 1, INT2FIX(base));
}

VALUE
rb_str2inum(VALUE str, int base)
{
    return rb_str_to_inum(str, base, 0);
}

VALUE
rb_cstr2inum(const char *str, int base)
{
    /* bignum.c: strict only when the base is to be detected. */
    return rb_cstr_to_inum(str, base, base == 0);
}

double
rb_str_to_dbl(VALUE str, int badcheck)
{
    if (badcheck)
        return rb_num2dbl(rb_Float(str));
    return rb_num2dbl(BCALL(rb_cString, "to_f", str, 0));
}

double
rb_cstr_to_dbl(const char *p, int badcheck)
{
    return rb_str_to_dbl(rb_str_new_cstr(p), badcheck);
}

/* ---------------------------------------------------------------------
 * Arrays
 * --------------------------------------------------------------------- */

VALUE
rb_ary_new(void)
{
    return check(api->ary_new(ctx()));
}

VALUE
rb_ary_new_capa(long capa)
{
    /* array.c's ary_new: the capacity itself is only a hint here. */
    if (capa < 0 || (unsigned long)capa > LONG_MAX / sizeof(VALUE))
        rb_raise(rb_eArgError, "negative array size (or size too big)");
    return rb_ary_new();
}

VALUE
rb_ary_tmp_new(long capa)
{
    return rb_ary_new_capa(capa);
}

VALUE
rb_ary_new_from_values(long n, const VALUE *elts)
{
    if (HAVE_API(ary_new_from_values) && n > 0 && n <= INT_MAX) {
        MrValue small[CAPI_SMALL_ARGS];
        return check(api->ary_new_from_values(ctx(), mr_args((int)n, elts, small), (size_t)n));
    }
    VALUE ary = rb_ary_new();
    for (long i = 0; i < n; i++)
        check_rc(api->ary_push(ctx(), M(ary), M(elts[i])));
    return ary;
}

VALUE
rb_ary_new_from_args(long n, ...)
{
    VALUE ary = rb_ary_new();
    va_list ap;
    va_start(ap, n);
    for (long i = 0; i < n; i++)
        check_rc(api->ary_push(ctx(), M(ary), M(va_arg(ap, VALUE))));
    va_end(ap);
    return ary;
}

VALUE
rb_ary_push(VALUE ary, VALUE item)
{
    check_rc(api->ary_push(ctx(), M(ary), M(item)));
    return ary;
}

VALUE
rb_ary_cat(VALUE ary, const VALUE *train, long len)
{
    for (long i = 0; i < len; i++)
        rb_ary_push(ary, train[i]);
    return ary;
}

VALUE
rb_ary_pop(VALUE ary)
{
    return BCALL(rb_cArray, "pop", ary, 0);
}

VALUE
rb_ary_shift(VALUE ary)
{
    return BCALL(rb_cArray, "shift", ary, 0);
}

VALUE
rb_ary_unshift(VALUE ary, VALUE item)
{
    return BCALL(rb_cArray, "unshift", ary, 1, item);
}

void
rb_ary_store(VALUE ary, long idx, VALUE val)
{
    if (HAVE_API(ary_store) && RB_TYPE_P(ary, T_ARRAY)) {
        check_rc(api->ary_store(ctx(), M(ary), (int64_t)idx, M(val)));
        return;
    }
    BCALL(rb_cArray, "[]=", ary, 2, LONG2NUM(idx), val);
}

long
rb_array_len(VALUE ary)
{
    size_t len;
    if (!api->ary_ptr(ctx(), M(ary), &len))
        capi_unwind();
    return (long)len;
}

const VALUE *
rb_array_const_ptr(VALUE ary)
{
    size_t len;
    MrValue a = M(ary);
    const MrValue *p = api->ary_ptr(ctx(), a, &len);
    if (!p)
        capi_unwind();
    struct capi_frame *owner = frame()->owner;
    struct capi_ary_slot *slot = NULL;
    for (unsigned i = 0; i < owner->ary_init; i++) {
        if (owner->ary[i].buf && owner->ary[i].ary == a) {
            slot = &owner->ary[i];
            break;
        }
    }
    if (!slot && owner->ary_init < CAPI_ARY_SLOTS) {
        slot = &owner->ary[owner->ary_init++];
        slot->buf = NULL;
        slot->cap = 0;
        slot->len = 0;
    }
    else if (!slot) {
        slot = &owner->ary[owner->ary_next];
        owner->ary_next = (owner->ary_next + 1) % CAPI_ARY_SLOTS;
    }
    if (!slot->buf || slot->cap < len) {
        size_t cap = len ? len : 1;
        VALUE *buf = realloc(slot->buf, cap * sizeof(VALUE));
        if (!buf)
            rb_memerror();
        slot->buf = buf;
        slot->cap = cap;
    }
    slot->ary = a;
    /* The copy is C memory the collector cannot see, and an element can
     * leave the Array while C still holds it (`rb_ary_clear`, then a
     * call back into Ruby): root every element, as CRuby's stack scan
     * keeps it. One already in the slot from an earlier fill is rooted
     * already, so refreshing the pointer to an unchanged Array, which a
     * loop may do on every iteration, pushes nothing. */
    size_t old = slot->len;
    for (size_t i = 0; i < len; i++) {
        VALUE v = R(p[i]);
        if ((i >= old || slot->buf[i] != v) && MR_HEAP_P(p[i]))
            api->temp_push(owner->ctx, p[i]);
        slot->buf[i] = v;
    }
    slot->len = len;
    return slot->buf;
}

VALUE
rb_ary_entry(VALUE ary, long offset)
{
    size_t len;
    MrContext *c = ctx();
    const MrValue *p = api->ary_ptr(c, M(ary), &len);
    if (!p)
        capi_unwind();
    if (offset < 0)
        offset += (long)len;
    if (offset < 0 || (size_t)offset >= len)
        return Qnil;
    /* Rooted: the element may leave the Array while C holds it. Through
     * `c`, not root(): the context is a thread-local lookup. */
    MrValue v = p[offset];
    if (MR_HEAP_P(v))
        api->temp_push(c, v);
    return R(v);
}

VALUE
rb_ary_aref(int argc, const VALUE *argv, VALUE ary)
{
    return BCALLV(rb_cArray, "[]", ary, argc, argv);
}

VALUE
rb_ary_dup(VALUE ary)
{
    /* array.c's: a new Array (not of the receiver's class) holding the
     * same elements. */
    return rb_ary_replace(rb_ary_new(), ary);
}

VALUE
rb_ary_clear(VALUE ary)
{
    return BCALL(rb_cArray, "clear", ary, 0);
}

VALUE
rb_ary_concat(VALUE x, VALUE y)
{
    return BCALL(rb_cArray, "concat", x, 1, y);
}

VALUE
rb_ary_plus(VALUE x, VALUE y)
{
    return BCALL(rb_cArray, "+", x, 1, y);
}

VALUE
rb_ary_join(VALUE ary, VALUE sep)
{
    if (NIL_P(sep))
        return BCALL(rb_cArray, "join", ary, 0);
    return BCALL(rb_cArray, "join", ary, 1, sep);
}

VALUE
rb_ary_reverse(VALUE ary)
{
    return BCALL(rb_cArray, "reverse!", ary, 0);
}

VALUE
rb_ary_sort(VALUE ary)
{
    return BCALL(rb_cArray, "sort", ary, 0);
}

VALUE
rb_ary_sort_bang(VALUE ary)
{
    return BCALL(rb_cArray, "sort!", ary, 0);
}

VALUE
rb_ary_includes(VALUE ary, VALUE item)
{
    return BCALL(rb_cArray, "include?", ary, 1, item);
}

VALUE
rb_ary_delete(VALUE ary, VALUE item)
{
    return BCALL(rb_cArray, "delete", ary, 1, item);
}

VALUE
rb_ary_delete_at(VALUE ary, long pos)
{
    return BCALL(rb_cArray, "delete_at", ary, 1, LONG2NUM(pos));
}

VALUE
rb_ary_subseq(VALUE ary, long beg, long len)
{
    return BCALL(rb_cArray, "[]", ary, 2, LONG2NUM(beg), LONG2NUM(len));
}

VALUE
rb_ary_to_ary(VALUE obj)
{
    VALUE ary = rb_check_array_type(obj);
    return NIL_P(ary) ? rb_ary_new_from_values(1, &obj) : ary;
}

VALUE
rb_ary_to_s(VALUE ary)
{
    return rb_inspect(ary);
}

VALUE
rb_ary_freeze(VALUE ary)
{
    return rb_obj_freeze(ary);
}

VALUE
rb_ary_resize(VALUE ary, long len)
{
    long cur = RARRAY_LEN(ary);
    if (len < cur)
        BCALL(rb_cArray, "slice!", ary, 2, LONG2NUM(len), LONG2NUM(cur - len));
    else if (len > cur)
        rb_ary_store(ary, len - 1, Qnil);
    return ary;
}

VALUE
rb_ary_assoc(VALUE ary, VALUE key)
{
    return BCALL(rb_cArray, "assoc", ary, 1, key);
}

VALUE
rb_check_array_type(VALUE obj)
{
    return rb_check_convert_type(obj, T_ARRAY, "Array", "to_ary");
}

/* ---------------------------------------------------------------------
 * Hashes
 * --------------------------------------------------------------------- */

VALUE
rb_hash_new(void)
{
    return check(api->hash_new(ctx()));
}

VALUE
rb_hash_new_capa(long capa)
{
    /* A negative capacity is a huge st_index_t to CRuby's st.c. */
    if (capa < 0)
        rb_raise(rb_eRuntimeError, "st_table too big");
    return rb_hash_new();
}

VALUE
rb_hash_aset(VALUE hash, VALUE key, VALUE val)
{
    /* A String key is copied and frozen, which `Hash#[]=` does. */
    if (RB_TYPE_P(key, T_STRING)) {
        if (HAVE_API(hash_aset) && RB_TYPE_P(hash, T_HASH))
            check_rc(api->hash_aset(ctx(), M(hash), M(key), M(val)));
        else
            BCALL(rb_cHash, "[]=", hash, 2, key, val);
    }
    else
        check_rc(api->hash_set(ctx(), M(hash), M(key), M(val)));
    return val;
}

VALUE
rb_hash_aref(VALUE hash, VALUE key)
{
    /* CRuby's rb_hash_aref never dispatches `[]`; on a miss it calls
     * `default` only when that is redefined. */
    if (HAVE_API(hash_aref) && RB_TYPE_P(hash, T_HASH))
        return check(api->hash_aref(ctx(), M(hash), M(key)));
    return BCALL(rb_cHash, "[]", hash, 1, key);
}

VALUE
rb_hash_lookup2(VALUE hash, VALUE key, VALUE def)
{
    MrValue v = api->hash_get(ctx(), M(hash), M(key));
    if (v == MR_UNDEF) {
        if (api->error_pending(ctx()))
            capi_unwind();
        return def;
    }
    return root(R(v));
}

VALUE
rb_hash_lookup(VALUE hash, VALUE key)
{
    return rb_hash_lookup2(hash, key, Qnil);
}

VALUE
rb_hash_fetch(VALUE hash, VALUE key)
{
    /* hash.c's rb_hash_fetch is Hash#fetch's own body: no dispatch. */
    if (HAVE_API(hash_fetch) && RB_TYPE_P(hash, T_HASH))
        return check(api->hash_fetch(ctx(), M(hash), M(key)));
    return BCALL(rb_cHash, "fetch", hash, 1, key);
}

VALUE
rb_hash_delete(VALUE hash, VALUE key)
{
    /* hash.c's: the value removed, nil when there was none; no block,
     * no dispatch of `delete`. */
    if (HAVE_API(hash_delete) && RB_TYPE_P(hash, T_HASH)) {
        int found;
        MrValue r = api->hash_delete(ctx(), M(hash), M(key), &found);
        if (r == MR_UNDEF && !found)
            return Qnil;
        return check(r);
    }
    return BCALL(rb_cHash, "delete", hash, 1, key);
}

VALUE
rb_hash_clear(VALUE hash)
{
    return BCALL(rb_cHash, "clear", hash, 0);
}

VALUE
rb_hash_size(VALUE hash)
{
    /* hash.c's rb_hash_size reads the table's size: no dispatch. */
    if (HAVE_API(hash_size) && RB_TYPE_P(hash, T_HASH)) {
        int64_t n = api->hash_size(ctx(), M(hash));
        if (n < 0)
            capi_unwind();
        return LONG2NUM((long)n);
    }
    return BCALL(rb_cHash, "size", hash, 0);
}

size_t
rb_hash_size_num(VALUE hash)
{
    return (size_t)NUM2LONG(rb_hash_size(hash));
}

VALUE
rb_hash_dup(VALUE hash)
{
    return BCALL(rb_cHash, "dup", hash, 0);
}

VALUE
rb_hash_freeze(VALUE hash)
{
    return rb_obj_freeze(hash);
}

VALUE
rb_hash_keys(VALUE hash)
{
    return BCALL(rb_cHash, "keys", hash, 0);
}

VALUE
rb_hash_values(VALUE hash)
{
    return BCALL(rb_cHash, "values", hash, 0);
}

VALUE
rb_hash_has_key(VALUE hash, VALUE key)
{
    return BCALL(rb_cHash, "key?", hash, 1, key);
}

VALUE
rb_hash_set_ifnone(VALUE hash, VALUE ifnone)
{
    BCALL(rb_cHash, "default=", hash, 1, ifnone);
    return hash;
}

VALUE
rb_check_hash_type(VALUE obj)
{
    return rb_check_convert_type(obj, T_HASH, "Hash", "to_hash");
}

void
rb_hash_foreach(VALUE hash, int (*func)(VALUE, VALUE, VALUE), VALUE arg)
{
    VALUE keys = rb_hash_keys(hash);
    long n = RARRAY_LEN(keys);
    for (long i = 0; i < n; i++) {
        VALUE key = rb_ary_entry(keys, i);
        MrValue v = api->hash_get(ctx(), M(hash), M(key));
        if (v == MR_UNDEF) {
            if (api->error_pending(ctx()))
                capi_unwind();
            continue;
        }
        int r = func(key, root(R(v)), arg);
        if (r == ST_STOP)
            break;
        if (r == ST_DELETE)
            rb_hash_delete(hash, key);
    }
}

/* ---------------------------------------------------------------------
 * Ranges
 * --------------------------------------------------------------------- */

VALUE
rb_range_new(VALUE beg, VALUE end, int exclude_end)
{
    /* range.c's rb_range_new allocates and runs range_init: no dispatch
       of Range.new or #initialize. */
    if (HAVE_API(range_new))
        return check(api->range_new(ctx(), M(beg), M(end), exclude_end != 0));
    return BCALLS("new", rb_cRange, 3, beg, end, exclude_end ? Qtrue : Qfalse);
}

int
rb_range_values(VALUE range, VALUE *begp, VALUE *endp, int *exclp)
{
    if (RTEST(rb_obj_is_kind_of(range, rb_cRange))) {
        /* A Range is read without a call, as range.c's reads its fields. */
        *begp = BCALL(rb_cRange, "begin", range, 0);
        *endp = BCALL(rb_cRange, "end", range, 0);
        *exclp = RTEST(BCALL(rb_cRange, "exclude_end?", range, 0));
        return 1;
    }
    /* rb_check_funcall's probe: private methods count, refinements
       do not. */
    const int fl = 1 | MR_RESPOND_TO_FUNCALL;
    if (!obj_respond_to(range, rb_intern("begin"), fl) || !obj_respond_to(range, rb_intern("end"), fl) ||
        !obj_respond_to(range, rb_intern("exclude_end?"), fl))
        return 0;
    *begp = rb_funcall(range, rb_intern("begin"), 0);
    *endp = rb_funcall(range, rb_intern("end"), 0);
    *exclp = RTEST(rb_funcall(range, rb_intern("exclude_end?"), 0));
    return 1;
}

/* CRuby's range.c: `range` as (begin, length) over a sequence of `len`
 * elements. Qfalse for a non-range; Qnil (err 0) or RangeError (err 1)
 * when out of range; err 2 clamps like err 0 but raises. */
static VALUE range_component_beg_len(VALUE b, VALUE e, int excl, long *begp, long *lenp,
                                     long len, int err);

VALUE
rb_range_beg_len(VALUE range, long *begp, long *lenp, long len, int err)
{
    VALUE b, e;
    int excl;
    if (!rb_range_values(range, &b, &e, &excl))
        return Qfalse;
    VALUE res = range_component_beg_len(b, e, excl, begp, lenp, len, err);
    if (NIL_P(res) && err)
        rb_raise(rb_eRangeError, "%+" PRIsVALUE " out of range", range);
    return res;
}

/* rb_range_beg_len over the parts of a range (CRuby's
 * rb_range_component_beg_len): nil when out of range, whatever `err`. */
static VALUE
range_component_beg_len(VALUE b, VALUE e, int excl, long *begp, long *lenp, long len, int err)
{
    long beg = NIL_P(b) ? 0 : NUM2LONG(b);
    long end = NIL_P(e) ? -1 : NUM2LONG(e);
    if (NIL_P(e))
        excl = 0;
    if (beg < 0) {
        beg += len;
        if (beg < 0)
            return Qnil;
    }
    if (end < 0)
        end += len;
    /* LONG_MAX + 1 is not representable: saturate. */
    if (!excl && end < LONG_MAX)
        end++;
    if (err == 0 || err == 2) {
        if (beg > len)
            return Qnil;
        if (end > len)
            end = len;
    }
    *begp = beg;
    *lenp = end > beg ? end - beg : 0;
    return Qtrue;
}

/* ---------------------------------------------------------------------
 * Encodings
 * --------------------------------------------------------------------- */

/* By index: CRuby's index of an encoding is its position in
 * `Encoding.list` (ASCII-8BIT, UTF-8 and US-ASCII are 0, 1 and 2), and
 * the interpreter lists them in CRuby's order, so an extension sees the
 * numbers it would see there. Filled as the encodings are first met;
 * `enc_registered` lists the filled slots. */
static rb_encoding *encodings[256];
/* The Encoding object of each registered record, once asked for: the two
 * convert into each other on every rb_enc_from_encoding / rb_to_encoding,
 * and going through the name cost a few calls each way. */
static VALUE enc_objs[256];

static void
enc_obj_remember(int idx, VALUE obj)
{
    if (idx < 0 || idx >= 256 || enc_objs[idx])
        return;
    enc_objs[idx] = obj;
    rb_gc_register_address(&enc_objs[idx]);
}
static int enc_registered[256];
static int n_encodings;

static const MrOnigApi *
enc_onig(void)
{
    static const MrOnigApi *t;
    if (!t)
        t = api->onig_api();
    return t;
}

/* The position of the encoding named `name` in `Encoding.list`. */
static int
enc_list_index(const char *name)
{
    VALUE enc = BCALLS("find", rb_cEncoding, 1, rb_str_new_cstr(name));
    VALUE list = BCALLS("list", rb_cEncoding, 0);
    VALUE idx = BCALL(rb_cArray, "index", list, 1, enc);
    return NIL_P(idx) ? -1 : NUM2INT(idx);
}

static rb_encoding *
enc_register(const char *name)
{
    for (int i = 0; i < n_encodings; i++) {
        rb_encoding *enc = encodings[enc_registered[i]];
        if (strcmp(enc->name, name) == 0)
            return enc;
    }
    int idx = enc_list_index(name);
    if (idx < 0 || idx >= 256)
        rb_raise(rb_eArgError, "unknown encoding name - %s", name);
    if (encodings[idx])
        return encodings[idx];
    rb_encoding *enc = malloc(sizeof(rb_encoding));
    char *copy = malloc(strlen(name) + 1);
    if (!enc || !copy)
        rb_memerror();
    strcpy(copy, name);
    /* The interpreter's Onigmo codec for the name, as CRuby's record is
     * the codec itself; only the name and the index are the layer's. */
    *enc = *(const OnigEncodingType *)enc_onig()->encoding(copy);
    enc->name = copy;
    enc->ruby_encoding_index = idx;
    encodings[idx] = enc;
    enc_registered[n_encodings++] = idx;
    return enc;
}

static void
enc_init(void)
{
    if (n_encodings == 0) {
        enc_register("ASCII-8BIT");
        enc_register("UTF-8");
        enc_register("US-ASCII");
    }
}

/* The canonical name, as `Encoding#name` gives it. */
static rb_encoding *
enc_of_name(VALUE name)
{
    enc_init();
    const char *s = StringValueCStr(name);
    if (strcmp(s, "BINARY") == 0)
        s = "ASCII-8BIT";
    return enc_register(s);
}

rb_encoding *
rb_ascii8bit_encoding(void)
{
    enc_init();
    return encodings[0];
}

rb_encoding *
rb_utf8_encoding(void)
{
    enc_init();
    return encodings[1];
}

rb_encoding *
rb_usascii_encoding(void)
{
    enc_init();
    return encodings[2];
}

/* `Encoding.find("locale")` / `Encoding.find("filesystem")`: what the
 * interpreter derived from the environment (US-ASCII under the C locale,
 * as in CRuby). The locale does not change while the process runs. */
rb_encoding *
rb_locale_encoding(void)
{
    static rb_encoding *locale;
    if (!locale)
        locale = rb_to_encoding(BCALLS("find", rb_cEncoding, 1, rb_str_new_cstr("locale")));
    return locale;
}

rb_encoding *
rb_filesystem_encoding(void)
{
    return rb_to_encoding(BCALLS("find", rb_cEncoding, 1, rb_str_new_cstr("filesystem")));
}

rb_encoding *
rb_default_external_encoding(void)
{
    return rb_enc_from_index(rb_to_encoding_index(BCALLS("default_external", rb_cEncoding, 0)));
}

rb_encoding *
rb_default_internal_encoding(void)
{
    VALUE e = BCALLS("default_internal", rb_cEncoding, 0);
    return NIL_P(e) ? NULL : rb_to_encoding(e);
}

int
rb_ascii8bit_encindex(void)
{
    return 0;
}

int
rb_utf8_encindex(void)
{
    return 1;
}

int
rb_usascii_encindex(void)
{
    return 2;
}

/* `api->str_enc_name` hands out one pointer per encoding for the life of
 * the process, so the rb_encoding it names is cached by that pointer. */
static struct {
    const char *name;
    rb_encoding *enc;
} enc_name_cache[64];

static rb_encoding *
enc_of_static_name(const char *name)
{
    size_t h = ((uintptr_t)name >> 4) % 64;
    if (enc_name_cache[h].name == name)
        return enc_name_cache[h].enc;
    enc_init();
    rb_encoding *enc = enc_register(strcmp(name, "BINARY") == 0 ? "ASCII-8BIT" : name);
    enc_name_cache[h].name = name;
    enc_name_cache[h].enc = enc;
    return enc;
}

/*
 * A String cell's encoding (string.rs `Encoding`, `repr(u8)`) is its tag
 * byte at RB_MONORUBY_STR_ENC_OFFSET, and for the variants that carry one
 * (RB_MONORUBY_ENC_PAYLOAD_TAGS) the payload byte after it; the payload
 * byte of the others is padding. string.rs asserts the numbers. The
 * rb_encoding an encoding names is cached by those bytes.
 */
#define RB_MONORUBY_STR_ENC_OFFSET 56
#define RB_MONORUBY_ENC_PAYLOAD_TAGS \
    ((1u << 1) | (1u << 7) | (1u << 8) | (1u << 9) | (1u << 11) | (1u << 12))
static struct {
    unsigned key; /* tag | payload << 8, plus one; 0 = empty */
    rb_encoding *enc;
} enc_tag_cache[64];

static rb_encoding *enc_of_static_name(const char *name);

static rb_encoding *
str_enc_fast(VALUE str)
{
    const unsigned char *e = (const unsigned char *)str + RB_MONORUBY_STR_ENC_OFFSET;
    unsigned tag = e[0];
    unsigned key = tag < 32 && (RB_MONORUBY_ENC_PAYLOAD_TAGS >> tag & 1) ? tag | (unsigned)e[1] << 8 : tag;
    unsigned h = (key ^ key >> 6) & 63;
    if (enc_tag_cache[h].key == key + 1)
        return enc_tag_cache[h].enc;
    const char *name = api->str_enc_name(ctx(), M(str));
    if (!name)
        return NULL;
    rb_encoding *enc = enc_of_static_name(name);
    enc_tag_cache[h].key = key + 1;
    enc_tag_cache[h].enc = enc;
    return enc;
}

VALUE
rb_obj_encoding(VALUE obj)
{
    return BCALLC("encoding", obj, 0);
}

rb_encoding *
rb_enc_get(VALUE obj)
{
    if (RB_TYPE_P(obj, T_STRING)) {
        if (HAVE_API(str_enc_name)) {
            rb_encoding *enc = str_enc_fast(obj);
            if (enc)
                return enc;
        }
        return enc_of_name(check(api->str_encoding(ctx(), M(obj))));
    }
    if (RTEST(rb_obj_is_kind_of(obj, rb_cEncoding)))
        return rb_to_encoding(obj);
    if (!rb_respond_to(obj, rb_intern("encoding")))
        return NULL;
    VALUE e = BCALLC("encoding", obj, 0);
    return NIL_P(e) ? NULL : rb_to_encoding(e);
}

int
rb_enc_get_index(VALUE obj)
{
    rb_encoding *enc = rb_enc_get(obj);
    return enc ? enc->ruby_encoding_index : -1;
}

void
rb_enc_set_index(VALUE obj, int idx)
{
    rb_enc_associate_index(obj, idx);
}

static VALUE
enc_find_body(VALUE name)
{
    return BCALLS("find", rb_cEncoding, 1, name);
}

rb_encoding *
rb_enc_find(const char *name)
{
    int state;
    VALUE e = protect_quietly(enc_find_body, rb_str_new_cstr(name), &state);
    if (state)
        return NULL;
    return NIL_P(e) ? NULL : rb_to_encoding(e);
}

int
rb_enc_find_index(const char *name)
{
    rb_encoding *enc = rb_enc_find(name);
    return enc ? enc->ruby_encoding_index : -1;
}

rb_encoding *
rb_enc_from_index(int idx)
{
    enc_init();
    if (idx < 0 || idx >= 256)
        return NULL;
    if (encodings[idx])
        return encodings[idx];
    VALUE enc = rb_ary_entry(BCALLS("list", rb_cEncoding, 0), idx);
    if (NIL_P(enc))
        return NULL;
    VALUE name = BCALL(rb_cEncoding, "name", enc, 0);
    return enc_register(StringValueCStr(name));
}

VALUE
rb_enc_from_encoding(rb_encoding *enc)
{
    if (!enc)
        return Qnil;
    int idx = enc->ruby_encoding_index;
    if (idx >= 0 && idx < 256 && enc_objs[idx])
        return enc_objs[idx];
    VALUE obj = enc_find_body(rb_str_new_cstr(enc->name));
    if (idx >= 0 && idx < 256 && encodings[idx] == enc)
        enc_obj_remember(idx, obj);
    return obj;
}

rb_encoding *
rb_to_encoding(VALUE enc)
{
    for (int i = 0; i < n_encodings; i++) {
        int idx = enc_registered[i];
        if (enc_objs[idx] && enc_objs[idx] == enc)
            return encodings[idx];
    }
    if (!RTEST(rb_obj_is_kind_of(enc, rb_cEncoding)))
        enc = enc_find_body(rb_String(enc));
    rb_encoding *e = enc_of_name(BCALL(rb_cEncoding, "name", enc, 0));
    enc_obj_remember(e->ruby_encoding_index, enc);
    return e;
}

int
rb_to_encoding_index(VALUE enc)
{
    rb_encoding *e = rb_to_encoding(enc);
    return e ? e->ruby_encoding_index : -1;
}

VALUE
rb_enc_associate(VALUE obj, rb_encoding *enc)
{
    const char *name = enc ? enc->name : "ASCII-8BIT";
    if (!RB_TYPE_P(obj, T_STRING)) {
        /* CRuby's rb_enc_associate_index: a frozen object (a Symbol, an
         * immediate) is a FrozenError, and only a String, Regexp, IO or
         * Data object carries an encoding. */
        rb_check_frozen(obj);
        if (!RB_TYPE_P(obj, T_REGEXP) && !RB_TYPE_P(obj, T_FILE) && !RB_TYPE_P(obj, T_DATA))
            rb_raise(rb_eArgError, "cannot set encoding on non-encoding capable object");
    }
    if (HAVE_API(str_set_enc) && (RB_TYPE_P(obj, T_STRING) || RB_TYPE_P(obj, T_REGEXP))) {
        int rc = api->str_set_enc(ctx(), M(obj), name);
        if (rc == 0)
            return obj;
        if (rc == -1)
            capi_unwind();
    }
    return force_encoding(obj, name);
}

VALUE
rb_enc_associate_index(VALUE obj, int idx)
{
    return rb_enc_associate(obj, rb_enc_from_index(idx));
}

void
rb_enc_copy(VALUE dst, VALUE src)
{
    rb_enc_associate(dst, rb_enc_get(src));
}

VALUE
rb_enc_str_new(const char *ptr, long len, rb_encoding *enc)
{
    return rb_enc_associate(rb_str_new(ptr, len), enc);
}

static int has_nonascii(const char *ptr, long len);

/* `ptr` taken as `enc` and appended with String#<<'s encoding rules.
 * The cases string.c's rb_enc_cr_str_buf_cat appends in place without a
 * change of encoding: `str` is already in `enc`, or the bytes are ASCII
 * and both encodings are ASCII-compatible. Those append the bytes
 * directly; only the rest builds a String for `<<` to negotiate.
 * StringIO#write takes this path for every write to a binmode buffer
 * (puma's IOBuffer: ten writes per response). */
VALUE
rb_enc_str_buf_cat(VALUE str, const char *ptr, long len, rb_encoding *enc)
{
    if (len < 0)
        rb_raise(rb_eArgError, "negative string size (or size too big)");
    if (HAVE_API(str_cat) && RB_TYPE_P(str, T_STRING)) {
        rb_encoding *str_enc = rb_enc_get(str);
        if (str_enc == enc ||
            (rb_enc_asciicompat(str_enc) && rb_enc_asciicompat(enc) && !has_nonascii(ptr, len))) {
            check_rc(api->str_cat(ctx(), M(str), (const uint8_t *)ptr, (size_t)len));
            return str;
        }
    }
    return rb_str_buf_append(str, rb_enc_str_new(ptr, len, enc));
}

VALUE
rb_enc_str_new_cstr(const char *ptr, rb_encoding *enc)
{
    return rb_enc_str_new(ptr, (long)strlen(ptr), enc);
}

VALUE
rb_enc_str_new_static(const char *ptr, long len, rb_encoding *enc)
{
    return rb_enc_str_new(ptr, len, enc);
}

static int
has_nonascii(const char *ptr, long len)
{
    for (long i = 0; i < len; i++)
        if ((unsigned char)ptr[i] & 0x80)
            return 1;
    return 0;
}

/* string.c's: bytes US-ASCII cannot hold make a BINARY string, and text
 * is converted to `Encoding.default_internal` when one is set (kept in
 * its own encoding when it cannot be). */
VALUE
rb_external_str_new_with_enc(const char *ptr, long len, rb_encoding *enc)
{
    if (!ptr)
        return rb_enc_str_new(ptr, len, enc);
    if (enc == rb_ascii8bit_encoding() || (enc == rb_usascii_encoding() && has_nonascii(ptr, len)))
        return rb_str_new(ptr, len);
    rb_encoding *ienc = rb_default_internal_encoding();
    if (!ienc || enc == ienc)
        return rb_enc_str_new(ptr, len, enc);
    if (enc == rb_usascii_encoding() || (rb_enc_asciicompat(enc) && !has_nonascii(ptr, len)))
        return rb_enc_str_new(ptr, len, ienc);
    VALUE str = rb_enc_str_new(ptr, len, enc);
    return rb_str_conv_enc(str, enc, ienc);
}

VALUE
rb_str_export_to_enc(VALUE str, rb_encoding *enc)
{
    return rb_str_conv_enc(str, rb_enc_get(str), enc);
}

struct conv_args {
    VALUE str, to, from;
};

static VALUE
conv_body(VALUE p)
{
    struct conv_args *a = (struct conv_args *)p;
    return BCALL(rb_cString, "encode", a->str, 2, a->to, a->from);
}

VALUE
rb_str_conv_enc(VALUE str, rb_encoding *from, rb_encoding *to)
{
    if (!to)
        return str;
    if (!from)
        from = rb_enc_get(str);
    if (from == to)
        return str;
    /* string.c's rb_str_conv_enc_opts: ASCII-only text needs no
     * conversion into an ASCII-compatible encoding (nor anything into
     * ASCII-8BIT), only a relabelled copy. */
    if ((rb_enc_asciicompat(to) && rb_enc_asciicompat(from) &&
         rb_enc_str_coderange(str) == ENC_CODERANGE_7BIT) ||
        to->ruby_encoding_index == 0) {
        if (rb_enc_get(str) != to) {
            str = rb_str_dup(str);
            rb_enc_associate(str, to);
        }
        return str;
    }
    struct conv_args a = {str, rb_str_new_cstr(to->name), rb_str_new_cstr(from->name)};
    int state;
    VALUE r = protect_quietly(conv_body, (VALUE)&a, &state);
    if (state)
        return str;
    return r;
}

/* transcode.c's: the ECONV_* flags become String#encode's options, on
 * top of the options Hash (whose :replace is the one other key a C
 * caller sets). ECONV_UNDEF_HEX_CHARREF has no option of its own and
 * is not passed on. */
VALUE
rb_str_encode(VALUE str, VALUE to, int ecflags, VALUE ecopts)
{
    VALUE opts = NIL_P(ecopts) ? rb_hash_new() : rb_hash_dup(ecopts);
    if ((ecflags & ECONV_INVALID_MASK) == ECONV_INVALID_REPLACE)
        rb_hash_aset(opts, ID2SYM(rb_intern("invalid")), ID2SYM(rb_intern("replace")));
    if ((ecflags & ECONV_UNDEF_MASK) == ECONV_UNDEF_REPLACE)
        rb_hash_aset(opts, ID2SYM(rb_intern("undef")), ID2SYM(rb_intern("replace")));
    if (ecflags & ECONV_UNIVERSAL_NEWLINE_DECORATOR)
        rb_hash_aset(opts, ID2SYM(rb_intern("universal_newline")), Qtrue);
    if (ecflags & ECONV_CRLF_NEWLINE_DECORATOR)
        rb_hash_aset(opts, ID2SYM(rb_intern("crlf_newline")), Qtrue);
    if (ecflags & ECONV_CR_NEWLINE_DECORATOR)
        rb_hash_aset(opts, ID2SYM(rb_intern("cr_newline")), Qtrue);
    if (ecflags & ECONV_LF_NEWLINE_DECORATOR)
        rb_hash_aset(opts, ID2SYM(rb_intern("lf_newline")), Qtrue);
    if (ecflags & ECONV_XML_TEXT_DECORATOR)
        rb_hash_aset(opts, ID2SYM(rb_intern("xml")), ID2SYM(rb_intern("text")));
    if (ecflags & ECONV_XML_ATTR_CONTENT_DECORATOR)
        rb_hash_aset(opts, ID2SYM(rb_intern("xml")), ID2SYM(rb_intern("attr")));
    VALUE r;
    if (RHASH_SIZE(opts) == 0)
        r = BCALL(rb_cString, "encode", str, 1, to);
    else
        r = BCALLK(rb_cString, "encode", str, 2, ((VALUE[]){to, opts}), MR_UNDEF, RB_PASS_KEYWORDS);
    /* A new String even when nothing changed. */
    return r == str ? rb_str_dup(str) : r;
}

/* Per encoding index: 0 not asked yet, 1 ASCII-compatible, 2 not. */
static signed char enc_asciicompat_cache[256];

int
rb_enc_asciicompat(rb_encoding *enc)
{
    if (!enc)
        return 0;
    int idx = enc->ruby_encoding_index;
    if (idx >= 0 && idx < 256 && enc_asciicompat_cache[idx])
        return enc_asciicompat_cache[idx] == 1;
    int r = RTEST(BCALL(rb_cEncoding, "ascii_compatible?", rb_enc_from_encoding(enc), 0));
    if (idx >= 0 && idx < 256)
        enc_asciicompat_cache[idx] = r ? 1 : 2;
    return r;
}

int
rb_enc_str_asciionly_p(VALUE str)
{
    if (HAVE_API(str_coderange) && RB_TYPE_P(str, T_STRING))
        return rb_enc_str_coderange(str) == ENC_CODERANGE_7BIT;
    return RTEST(BCALL(rb_cString, "ascii_only?", str, 0));
}

VALUE
rb_enc_sprintf(rb_encoding *enc, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    VALUE s = rb_vsprintf(fmt, ap);
    va_end(ap);
    return rb_enc_associate(s, enc);
}

/* ---------------------------------------------------------------------
 * Threads
 * --------------------------------------------------------------------- */

struct nogvl_call {
    void *(*func)(void *);
    void *data;
    void *result;
    int err;
    /* Where an exception raised by `rb_thread_call_with_gvl`'s function
     * leaves the region's to. */
    jmp_buf jb;
};

static int64_t
nogvl_trampoline(void *arg)
{
    struct nogvl_call *c = arg;
    if (_setjmp(c->jb) == 0) {
        c->result = c->func(c->data);
        c->err = errno;
    }
    return 0;
}

void *
rb_nogvl(void *(*func)(void *), void *data1, rb_unblock_function_t *ubf, void *data2, int flags)
{
    (void)flags;
    struct capi_frame *saved = frame();
    struct nogvl_call c; /* not zeroed as a whole: `jb` is large */
    c.func = func;
    c.data = data1;
    c.result = NULL;
    c.err = 0;
    int64_t out;
    /* RUBY_UBF_IO / RUBY_UBF_PROCESS are (void *)-1, the ABI's own spelling of "no function,
       interrupt the syscall"; an older monoruby without the entry drops the ubf. */
    int rc = (ubf && HAVE_API(call_blocking_ubf))
        ? api->call_blocking_ubf(saved->ctx, nogvl_trampoline, &c, (void *)ubf, data2, &out)
        : api->call_blocking(saved->ctx, nogvl_trampoline, &c, &out);
    frame_restore(saved);
    if (rc != 0)
        capi_unwind();
    /* As CRuby's: the caller reads errno of a failed syscall in func. */
    errno = c.err;
    return c.result;
}

void *
rb_thread_call_without_gvl(void *(*func)(void *), void *data1, rb_unblock_function_t *ubf, void *data2)
{
    return rb_nogvl(func, data1, ubf, data2, 0);
}

void *
rb_thread_call_without_gvl2(void *(*func)(void *), void *data1, rb_unblock_function_t *ubf, void *data2)
{
    return rb_nogvl(func, data1, ubf, data2, 0);
}

struct with_gvl_call {
    void *(*func)(void *);
    void *data;
    void *result;
};

/* Run by the interpreter, with the GVL. An exception ends here and is left
 * pending: the frames up to the region's function are the interpreter's
 * as well, and the GVL has to be released again. */
static int
with_gvl_trampoline(void *arg)
{
    struct with_gvl_call *c = arg;
    struct capi_frame *cur = capi_cur;
    struct capi_frame *outer = frame();
    struct capi_frame fr;
    volatile int failed = 1;
    frame_init(&fr, outer->ctx, outer->block, NULL, outer->owner);
    capi_own()->cur = &fr;
    if (_setjmp(fr.jb) == 0) {
        c->result = c->func(c->data);
        failed = 0;
    }
    capi_cur = cur;
    return failed;
}

/* Inside a blocking region (of this extension's, another's or a Fiddle
 * function declared blocking) the GVL is taken back for `func`. An
 * exception raised there leaves the region too, as in CRuby: the region's
 * function is left at once when the region is this extension's own;
 * another's goes on, with NULL for the result here, and the exception is
 * raised when it returns. */
void *
rb_thread_call_with_gvl(void *(*func)(void *), void *data1)
{
    struct with_gvl_call c = {func, data1, NULL};
    void *region = NULL;
    if (!HAVE_API(call_with_gvl))
        return NULL;
    switch (api->call_with_gvl(with_gvl_trampoline, &c, nogvl_trampoline, &region)) {
    case 1:
        return c.result;
    case 0:
        /* A bug in CRuby's eyes ("called by a thread which has GVL", or by
         * no Ruby thread). */
        return ruby_native_thread_p() ? func(data1) : NULL;
    }
    if (region)
        _longjmp(((struct nogvl_call *)region)->jb, 1);
    return NULL;
}

VALUE
rb_thread_current(void)
{
    if (HAVE_API(thread_current))
        return check(api->thread_current(ctx()));
    return BCALLS("current", rb_cThread, 0);
}

/* `Thread#[]` / `#[]=`: fiber-local, as CRuby's are. The read skips the
 * method call (bigdecimal reads its modes on every operation). */
VALUE
rb_thread_local_aref(VALUE thread, ID key)
{
    if (HAVE_API(thread_local_aref)) {
        /* The fallback inside may run Ruby, as rb_funcall's does. */
        struct capi_frame *saved = frame();
        struct capi_thread *t = frame_leave(saved);
        MrValue r = api->thread_local_aref(saved->ctx, M(thread), (MrSym)key);
        frame_return(t, saved);
        return check(r);
    }
    return BCALL(rb_cThread, "[]", thread, 1, ID2SYM(key));
}

VALUE
rb_thread_local_aset(VALUE thread, ID key, VALUE val)
{
    return BCALL(rb_cThread, "[]=", thread, 2, ID2SYM(key), val);
}

void
rb_thread_schedule(void)
{
    BCALLS("pass", rb_cThread, 0);
}

/* ---------------------------------------------------------------------
 * Interpreter
 * --------------------------------------------------------------------- */

const char *
rb_monoruby_ruby_version(void)
{
    return api->ruby_version();
}

void
ruby_init(void)
{
}

/* Whether this OS thread is a Ruby thread. Inside a call of this layer
 * it is; outside one (a function of the extension called through a
 * pointer, from Fiddle or from other C code) the interpreter is asked,
 * since the thread can be either. */
int
ruby_native_thread_p(void)
{
    if (capi_cur)
        return 1;
    return api && HAVE_API(foreign_ctx) && api->foreign_ctx(NULL, NULL) != 0;
}

/* ---------------------------------------------------------------------
 * Allocators, Data and TypedData
 * --------------------------------------------------------------------- */

/*
 * The payload of every Data / TypedData object; `struct RData` and
 * `struct RTypedData` in ruby.h are views of it. The object is a native
 * object of the interpreter's (`native_new`), of kind `data_ops`.
 */
struct capi_data {
    void *data;
    RUBY_DATA_FUNC dmark;
    RUBY_DATA_FUNC dfree;
    const rb_data_type_t *type;
    /* What `RBASIC(obj)` hands out: the object's FL_USER* bits, which
     * only this layer reads (`rb_monoruby_rbasic`). */
    struct RBasic basic;
};

static void
data_mark(void *p, MrMarker *marker)
{
    struct capi_data *d = p;
    if (!d->data)
        return;
    /* A collection can run on a thread that never entered this extension. */
    struct capi_thread *t = capi_own();
    MrMarker *saved = t->marker;
    t->marker = marker;
    if (d->type) {
        if (d->type->function.dmark)
            d->type->function.dmark(d->data);
    }
    else if (d->dmark) {
        d->dmark(d->data);
    }
    t->marker = saved;
}

static void
data_free(void *p)
{
    struct capi_data *d = p;
    RUBY_DATA_FUNC dfree = d->type ? d->type->function.dfree : d->dfree;
    if (d->data) {
        if (dfree == RUBY_DEFAULT_FREE)
            xfree(d->data);
        else if (dfree)
            dfree(d->data);
    }
    free(d);
}

/* For ObjectSpace.memsize_of. As in CRuby, what the C data takes is for
 * the type's `dsize` to say, and an untyped object has nobody to say it. */
static size_t
data_size(void *p)
{
    const struct capi_data *d = p;
    size_t size = sizeof(*d);
    if (d->data && d->type && d->type->function.dsize)
        size += d->type->function.dsize(d->data);
    return size;
}

/* Every extension links its own copy of this layer, so this table is a
 * different pointer in each; the interpreter matches it by this name
 * (`ext::same_payload_kind`), as CRuby has one T_DATA for every
 * extension (digest/md5.so wraps the metadata digest.so reads). The
 * number is `struct capi_data`'s layout: change it with the struct. */
static const MrNativeOps data_ops = { "monoruby_capi Data 1", data_mark, data_free, NULL };

static void
data_size_register(MrContext *c)
{
    if (HAVE_API(native_set_size))
        api->native_set_size(c, &data_ops, data_size);
}

/*
 * The classes that allocate through this layer: those given an alloc
 * function (`rb_define_alloc_func`), those a Data object was wrapped
 * with, and subclasses of either once an instance of them was filled.
 * `func` is NULL after `rb_undef_alloc_func`.
 */
struct capi_alloc {
    VALUE klass;
    rb_alloc_func_t func;
    int native;
};

static struct capi_alloc *alloc_table;
static size_t alloc_len, alloc_cap;

static struct capi_alloc *
alloc_entry(VALUE klass)
{
    for (size_t i = 0; i < alloc_len; i++)
        if (alloc_table[i].klass == klass)
            return &alloc_table[i];
    return NULL;
}

static struct capi_alloc *
alloc_entry_add(VALUE klass)
{
    struct capi_alloc *e = alloc_entry(klass);
    if (e)
        return e;
    if (alloc_len == alloc_cap) {
        alloc_cap = alloc_cap ? alloc_cap * 2 : 16;
        alloc_table = realloc(alloc_table, alloc_cap * sizeof(*alloc_table));
        if (!alloc_table)
            rb_memerror();
    }
    e = &alloc_table[alloc_len++];
    e->klass = klass;
    e->func = NULL;
    e->native = 0;
    api->gc_pin(ctx(), M(klass));
    return e;
}

/* Make `klass`'s instances native objects (once). An allocator that was
 * undefined stays undefined. */
static void
ensure_native(VALUE klass)
{
    struct capi_alloc *e = alloc_entry_add(klass);
    if (!e->native) {
        check_rc(api->class_set_alloc(ctx(), M(klass), MR_ALLOC_NATIVE));
        e->native = 1;
    }
}

void
rb_define_alloc_func(VALUE klass, rb_alloc_func_t func)
{
    /* Every time: it gives back an allocator `rb_undef_alloc_func` (or a
     * Data object, `data_class`) took away. */
    check_rc(api->class_set_alloc(ctx(), M(klass), MR_ALLOC_NATIVE | MR_ALLOC_DEFINE));
    struct capi_alloc *e = alloc_entry_add(klass);
    e->native = 1;
    e->func = func;
}

void
rb_undef_alloc_func(VALUE klass)
{
    check_rc(api->class_set_alloc(ctx(), M(klass), MR_ALLOC_UNDEF));
    alloc_entry_add(klass)->func = NULL;
}

/* The interpreter's own allocator (CRuby's rb_class_allocate_instance
 * and friends): `Class#allocate` as Class defines it. */
static VALUE
builtin_alloc(VALUE klass)
{
    return BCALL(rb_cClass, "allocate", klass, 0);
}

static rb_alloc_func_t alloc_func_lookup(VALUE klass);

/* CRuby answers the builtin allocator for a class that has no C one,
 * and NULL once it is undefined. */
rb_alloc_func_t
rb_get_alloc_func(VALUE klass)
{
    for (VALUE c = klass; c != Qnil; c = rb_class_superclass(c))
        if (alloc_entry(c))
            return alloc_func_lookup(klass);
    return builtin_alloc;
}

static rb_alloc_func_t
alloc_func_lookup(VALUE klass)
{
    for (VALUE c = klass; c != Qnil; c = rb_class_superclass(c)) {
        struct capi_alloc *e = alloc_entry(c);
        if (e) {
            if (c != klass) {
                /* Remember the inherited one on the subclass itself. */
                struct capi_alloc *sub = alloc_entry_add(klass);
                sub->func = e->func;
            }
            return e->func;
        }
    }
    return NULL;
}

/*
 * The class a Data object is made of: `0` is CRuby's hidden object.
 * The first one of a class is CRuby's `rb_data_object_check` too: a
 * class (not `Object`) that still has the default allocator loses it,
 * with a warning, since `new` would make an instance with no data. The
 * check needs doing once: the class keeps no default allocator after.
 */
static VALUE
data_class(VALUE klass)
{
    static VALUE hidden;
    if (!klass) {
        if (!hidden) {
            hidden = rb_class_new(rb_cObject);
            api->gc_pin(ctx(), M(hidden));
        }
        ensure_native(hidden);
        return hidden;
    }
    struct capi_alloc *e = alloc_entry_add(klass);
    if (!e->native) {
        int rc = api->class_set_alloc(ctx(), M(klass), MR_ALLOC_NATIVE | MR_ALLOC_DATA);
        if (rc < 0)
            capi_unwind();
        e->native = 1;
        if (rc == 1) {
            e->func = NULL;
            rb_warn("undefining the allocator of T_DATA class %" PRIsVALUE, klass);
        }
    }
    return klass;
}

/*
 * The instance whose payload an alloc function is making (data_of): its
 * first Data object of the instance's class is the instance itself, not a
 * fresh one the payload is then moved off. An alloc function that keeps a
 * reference to its object in the payload (liquid-c's `body->self = obj`,
 * which later reads the instance's frozen flag through it) must see the
 * object `allocate` returns. Keyed on the capi frame the alloc function
 * runs in, so a stale entry (the alloc function raised) is not taken by
 * another call.
 */
static struct {
    VALUE obj, klass;
    struct capi_frame *frame;
} pending_alloc;

static VALUE
data_wrap(VALUE klass, void *datap, RUBY_DATA_FUNC dmark, RUBY_DATA_FUNC dfree, const rb_data_type_t *type)
{
    klass = data_class(klass);
    if (pending_alloc.obj && klass == pending_alloc.klass && pending_alloc.frame == frame()) {
        VALUE obj = pending_alloc.obj;
        pending_alloc.obj = 0;
        struct capi_data *d = malloc(sizeof(*d));
        if (!d)
            rb_memerror();
        d->data = datap;
        d->dmark = dmark;
        d->dfree = dfree;
        d->type = type;
        d->basic.flags = 0;
        d->basic.klass = 0;
        if (api->native_set(ctx(), M(obj), d, &data_ops) != 0) {
            free(d);
            capi_unwind();
        }
        return obj;
    }
    struct capi_data *d = malloc(sizeof(*d));
    if (!d)
        rb_memerror();
    d->data = datap;
    d->dmark = dmark;
    d->dfree = dfree;
    d->type = type;
    d->basic.flags = 0;
    d->basic.klass = 0;
    MrValue obj = api->native_new(ctx(), M(klass), d, &data_ops);
    if (obj == MR_UNDEF) {
        free(d);
        capi_unwind();
    }
    return root(R(obj));
}

static const char *
displaying_class_of(VALUE obj)
{
    if (NIL_P(obj)) return "nil";
    if (obj == Qtrue) return "true";
    if (obj == Qfalse) return "false";
    return rb_obj_classname(obj);
}

static int
copy_ivar(ID id, VALUE val, st_data_t to)
{
    rb_ivar_set((VALUE)to, id, val);
    return ST_CONTINUE;
}

/*
 * The record behind `obj`, or NULL (`raise` = 0) / a TypeError when it
 * has none. An instance that `new` / `allocate` / `dup` made is
 * payload-less until something looks at its payload; then the alloc
 * function its class registered runs, as CRuby's `allocate` would have
 * run it, and the record it produced is moved onto the instance.
 */
static struct capi_data *
data_of(VALUE obj, int raise)
{
    struct capi_frame *f = frame(), *owner = f->owner;
    if (obj == owner->self_val && owner->self_data)
        return owner->self_data;
    struct capi_data *d = api->native_data(f->ctx, M(obj), &data_ops);
    if (d) {
        if (obj == owner->self_val)
            owner->self_data = d;
        return d;
    }
    if (api->type_of(ctx(), M(obj)) == MR_T_NATIVE) {
        VALUE klass = rb_obj_class(obj);
        rb_alloc_func_t alloc = alloc_func_lookup(klass);
        if (alloc) {
            pending_alloc.obj = obj;
            pending_alloc.klass = klass;
            pending_alloc.frame = frame();
            VALUE tmp = alloc(klass);
            pending_alloc.obj = 0;
            d = api->native_data(ctx(), M(tmp), &data_ops);
            if (d && tmp == obj)
                return d;
            if (!d)
                rb_raise(rb_eTypeError, "allocator of %s did not return a Data object", rb_class2name(klass));
            api->native_take(ctx(), M(tmp));
            check_rc(api->native_set(ctx(), M(obj), d, &data_ops));
            /* What else the alloc function did to its object (SWIG sets
             * the @__swigtype__ its type checks read) moves over too. */
            rb_ivar_foreach(tmp, copy_ivar, (st_data_t)obj);
            return d;
        }
    }
    if (raise)
        rb_raise(rb_eTypeError, "wrong argument type %s (expected Data)", displaying_class_of(obj));
    return NULL;
}

/*
 * A C method's receiver as CRuby's `allocate` would have left it: an
 * instance of a class with an alloc function that nothing has looked at
 * yet gets its payload, and the instance variables the alloc function
 * set, before the method runs, so a C `initialize` finds what the alloc
 * function prepared. Until a C method runs on it the instance stays as
 * `new` / `allocate` made it (doc/c_api.md §6).
 */
static void
materialize_payload(VALUE self)
{
    if (RB_SPECIAL_CONST_P(self))
        return;
    struct capi_frame *f = frame();
    struct capi_data *d = api->native_data(f->ctx, M(self), &data_ops);
    if (d) {
        /* What data_of would look up again for the method's own
         * GetTypedData / DATA_PTR. */
        if (self == f->owner->self_val)
            f->owner->self_data = d;
        return;
    }
    if (api->type_of(f->ctx, M(self)) == MR_T_NATIVE)
        data_of(self, 0);
}

VALUE
rb_data_object_wrap(VALUE klass, void *datap, RUBY_DATA_FUNC dmark, RUBY_DATA_FUNC dfree)
{
    return data_wrap(klass, datap, dmark, dfree, NULL);
}

VALUE
rb_data_object_zalloc(VALUE klass, size_t size, RUBY_DATA_FUNC dmark, RUBY_DATA_FUNC dfree)
{
    return data_wrap(klass, xcalloc(1, size), dmark, dfree, NULL);
}

VALUE
rb_data_object_make(VALUE klass, RUBY_DATA_FUNC dmark, RUBY_DATA_FUNC dfree, void **datap, size_t size)
{
    void *p = xcalloc(1, size);
    *datap = p;
    return data_wrap(klass, p, dmark, dfree, NULL);
}

void *
rb_data_object_get(VALUE obj)
{
    return data_of(obj, 1)->data;
}

VALUE
rb_data_typed_object_wrap(VALUE klass, void *datap, const rb_data_type_t *type)
{
    return data_wrap(klass, datap, NULL, NULL, type);
}

VALUE
rb_data_typed_object_zalloc(VALUE klass, size_t size, const rb_data_type_t *type)
{
    return data_wrap(klass, xcalloc(1, size), NULL, NULL, type);
}

VALUE
rb_data_typed_object_make(VALUE klass, const rb_data_type_t *type, void **datap, size_t size)
{
    void *p = xcalloc(1, size);
    *datap = p;
    return data_wrap(klass, p, NULL, NULL, type);
}

int
rb_typeddata_inherited_p(const rb_data_type_t *child, const rb_data_type_t *parent)
{
    for (; child; child = child->parent)
        if (child == parent)
            return 1;
    return 0;
}

int
rb_typeddata_is_kind_of(VALUE obj, const rb_data_type_t *type)
{
    struct capi_data *d = data_of(obj, 0);
    return d && d->type && rb_typeddata_inherited_p(d->type, type);
}

void *
rb_check_typeddata(VALUE obj, const rb_data_type_t *type)
{
    struct capi_data *d = data_of(obj, 0);
    const char *actual;
    if (!d || !d->type)
        actual = displaying_class_of(obj);
    else if (!rb_typeddata_inherited_p(d->type, type))
        actual = d->type->wrap_struct_name;
    else
        return d->data;
    rb_raise(rb_eTypeError, "wrong argument type %s (expected %s)", actual, type->wrap_struct_name);
}

void *
rb_monoruby_rdata(VALUE obj)
{
    return data_of(obj, 1);
}

/*
 * Object flags. monoruby keeps none of CRuby's flag word, so `RBASIC(obj)`
 * is a view the layer makes up: on a Data / TypedData object it is the
 * record's own `struct RBasic`, whose FL_USER* bits an extension may set
 * and read back (stringio keeps its open-for-read / -write state there);
 * on anything else it is a zeroed scratch copy whose writes go nowhere.
 * Neither carries FL_FREEZE (FL_TEST / OBJ_FROZEN read the frozen state),
 * and `klass` is 0: read the class with `rb_obj_class` / `RBASIC_CLASS`.
 * It is on every StringIO operation's path, so it is one payload lookup.
 */
struct RBasic *
rb_monoruby_rbasic(VALUE obj)
{
    static struct RBasic scratch;
    struct capi_data *d = SPECIAL_CONST_P(obj) ? NULL : data_of(obj, 0);
    if (d)
        return &d->basic;
    scratch.flags = 0;
    scratch.klass = 0;
    return &scratch;
}

VALUE
rb_monoruby_fl_test(VALUE obj, VALUE flags)
{
    if (SPECIAL_CONST_P(obj))
        return 0;
    VALUE f = 0;
    if (flags & ~(VALUE)RUBY_FL_FREEZE) {
        struct capi_data *d = data_of(obj, 0);
        if (d)
            f = d->basic.flags;
    }
    if ((flags & RUBY_FL_FREEZE) && OBJ_FROZEN(obj))
        f |= RUBY_FL_FREEZE;
    return f & flags;
}

void
rb_monoruby_fl_set(VALUE obj, VALUE flags)
{
    if (SPECIAL_CONST_P(obj))
        return;
    if (flags & ~(VALUE)RUBY_FL_FREEZE) {
        struct capi_data *d = data_of(obj, 0);
        if (d)
            d->basic.flags |= flags & ~(VALUE)RUBY_FL_FREEZE;
    }
    if (flags & RUBY_FL_FREEZE)
        rb_obj_freeze(obj);
}

void
rb_monoruby_fl_unset(VALUE obj, VALUE flags)
{
    if (SPECIAL_CONST_P(obj))
        return;
    struct capi_data *d = data_of(obj, 0);
    if (d)
        d->basic.flags &= ~flags;
}

int
rb_monoruby_typeddata_p(VALUE obj)
{
    struct capi_data *d = data_of(obj, 0);
    return d && d->type;
}

void
rb_obj_call_init(VALUE obj, int argc, const VALUE *argv)
{
    funcall_block(obj, rb_intern("initialize"), argc, argv, frame()->block);
}

void
rb_obj_call_init_kw(VALUE obj, int argc, const VALUE *argv, int kw_splat)
{
    funcall_block_kw(obj, rb_intern("initialize"), argc, argv, frame()->block, kw_splat);
}

VALUE
rb_class_new_instance_kw(int argc, const VALUE *argv, VALUE klass, int kw_splat)
{
    VALUE obj = rb_obj_alloc(klass);
    rb_obj_call_init_kw(obj, argc, argv, kw_splat);
    return obj;
}

VALUE
rb_class_new_instance_pass_kw(int argc, const VALUE *argv, VALUE klass)
{
    return rb_class_new_instance_kw(argc, argv, klass, rb_keyword_given_p());
}

/* class.c's */
void
rb_check_inheritable(VALUE super)
{
    if (!RB_TYPE_P(super, T_CLASS))
        rb_raise(rb_eTypeError, "superclass must be an instance of Class (given an instance of %" PRIsVALUE ")",
                 rb_obj_class(super));
    if (RTEST(BCALL(rb_cModule, "singleton_class?", super, 0)))
        rb_raise(rb_eTypeError, "can't make subclass of singleton class");
    if (super == rb_cClass)
        rb_raise(rb_eTypeError, "can't make subclass of Class");
}

VALUE
rb_class_new(VALUE super)
{
    Check_Type(super, T_CLASS);
    rb_check_inheritable(super);
    return check(api->class_new(ctx(), M(super)));
}

VALUE
rb_module_new(void)
{
    return BCALLS("new", rb_cModule, 0);
}

VALUE
rb_call_super_kw(int argc, const VALUE *argv, int kw_splat)
{
    if (__builtin_expect(kw_splat, 0))
        argv = kw_args(argc, argv, kw_splat);
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    MrValue r = api->call_super_kw(saved->ctx, argc, args, saved->block, kw_splat);
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    return check(r);
}

VALUE
rb_call_super(int argc, const VALUE *argv)
{
    return rb_call_super_kw(argc, argv, RB_PASS_CALLED_KEYWORDS);
}

/* ---------------------------------------------------------------------
 * Blocks from C
 * --------------------------------------------------------------------- */

/*
 * A C function as a block: an instance of a hidden class whose `call`
 * runs the function, turned into a Proc with `Method#to_proc`. The
 * function sees the block of the method that created it (`rb_yield`
 * inside an `rb_block_call` callback yields to the caller's block, as
 * in CRuby), kept as a Proc so the callback may outlive that call.
 */
struct capi_block {
    rb_block_call_func_t func;
    VALUE arg;
    VALUE block;
    /* The method that made the block (`last_func`), and the name it was
     * called by (`rb_frame_callee`). */
    const struct capi_method *method;
    ID callee;
    /* For `rb_block_call` / `rb_iterate`, which `rb_iter_break` leaves. */
    int iterates;
};

/* The block whose C function runs on the owner frame `f` of a call, where
 * it has the place of a method's Data record; NULL for a method's frame. */
static const struct capi_block *
running_block(const struct capi_frame *f)
{
    return f->method || f->self_val != Qundef ? NULL : (const struct capi_block *)f->self_data;
}

/* The method `f` runs, or for a C block's frame the one it was made in
 * (`block_dispatch`). */
static const struct capi_method *
last_func(const struct capi_frame *f)
{
    if (f->method)
        return f->method;
    const struct capi_block *b = running_block(f);
    return b ? b->method : NULL;
}

/* `rb_frame_callee` on the owner frame `f` of a call that is no method's. */
static ID
block_callee(const struct capi_frame *f)
{
    const struct capi_block *b = running_block(f);
    return b ? b->callee : 0;
}

static void
block_mark(void *p, MrMarker *marker)
{
    struct capi_block *b = p;
    api->gc_mark(marker, M(b->arg));
    api->gc_mark(marker, M(b->block));
}

static void
block_free(void *p)
{
    free(p);
}

static const MrNativeOps block_ops = { "block", block_mark, block_free, NULL };

static VALUE block_class;
static VALUE break_class;

static MrValue
block_dispatch(MrContext *c, MrValue self, int argc, const MrValue *argv, MrValue block, void *data)
{
    (void)data;
    struct capi_block *b = api->native_data(c, self, &block_ops);
    struct capi_frame fr;
    struct capi_frame *volatile fp = &fr;
    volatile MrValue result = MR_UNDEF;
    frame_init(&fr, c, NIL_P(b->block) ? MR_UNDEF : M(b->block), NULL, NULL);
    fr.self_data = (struct capi_data *)b;
    capi_own()->cur = &fr;
    if (_setjmp(fr.jb) == 0) {
        VALUE blockarg = Qnil;
        if (block != MR_UNDEF)
            blockarg = check(api->block_to_proc(c, block));
        VALUE small[CAPI_SMALL_ARGS];
        VALUE *a = rb_args(argc, argv, small);
        VALUE yielded = argc > 0 ? a[0] : Qnil;
        result = M(b->func(yielded, b->arg, argc, a, blockarg));
    }
    free_bufs(fp);
    capi_cur = fp->prev;
    return result;
}

static VALUE
block_proc_new(rb_block_call_func_t func, VALUE arg, VALUE block, int iterates)
{
    if (!block_class) {
        block_class = rb_class_new(rb_cObject);
        api->gc_pin(ctx(), M(block_class));
        check_rc(api->class_set_alloc(ctx(), M(block_class), MR_ALLOC_NATIVE));
        api->define_method_data(ctx(), M(block_class), "call", block_dispatch, NULL,
                                MR_ARGC_VARIADIC, 0);
        if (api->error_pending(ctx()))
            capi_unwind();
    }
    struct capi_block *b = malloc(sizeof(*b));
    if (!b)
        rb_memerror();
    b->func = func;
    b->arg = arg;
    b->block = block;
    b->method = last_func(frame()->owner);
    b->callee = rb_frame_callee();
    b->iterates = iterates;
    VALUE obj = check(api->native_new(ctx(), M(block_class), b, &block_ops));
    VALUE m = BCALL(rb_cObject, "method", obj, 1, ID2SYM(rb_intern("call")));
    VALUE proc = BCALL(rb_cMethod, "to_proc", m, 0);
    api->proc_no_lambda(ctx(), M(proc));
    return proc;
}

/* The current block as a Proc, or nil. */
static VALUE
current_block_proc(void)
{
    return rb_block_given_p() ? rb_block_proc() : Qnil;
}

/*
 * `rb_iter_break` in a method that Ruby code called does what `break`
 * would in the innermost Ruby block running (`iter_break` of the
 * interpreter). In the C function of an `rb_block_call` / `rb_iterate` it
 * leaves that iteration, through a hidden exception they catch; it is not
 * a StandardError, so a `rescue` in the iterating method's Ruby code does
 * not see it.
 */
static VALUE
break_exception(void)
{
    if (!break_class) {
        break_class = rb_class_new(rb_eException);
        api->gc_pin(ctx(), M(break_class));
    }
    return break_class;
}

void
rb_iter_break_value(VALUE val)
{
    const struct capi_frame *f = frame()->owner;
    const struct capi_block *b = running_block(f);
    if (!b) {
        api->iter_break(ctx(), M(val));
        capi_unwind();
    }
    if (!b->iterates)
        rb_raise(rb_eLocalJumpError, "unexpected break");
    capi_own()->break_value = val;
    api->gc_pin(ctx(), M(val));
    rb_exc_raise(rb_exc_new_cstr(break_exception(), "break"));
}

void
rb_iter_break(void)
{
    rb_iter_break_value(Qnil);
}

/* A call that may end by `rb_iter_break`: its value then. */
static VALUE
iterate_call(MrValue r)
{
    if (r == MR_UNDEF && break_class) {
        MrValue exc = api->error_take(ctx());
        if (rb_obj_class(R(exc)) == break_class) {
            struct capi_thread *t = capi_own();
            VALUE v = t->break_value;
            t->break_value = Qnil;
            api->gc_unpin(ctx(), M(v));
            return root(v);
        }
        api->raise_exception(ctx(), exc);
    }
    return check(r);
}

VALUE
rb_block_call(VALUE obj, ID mid, int argc, const VALUE *argv, rb_block_call_func_t bl_proc, VALUE data2)
{
    if (!bl_proc)
        return rb_funcall_passing_block(obj, mid, argc, argv);
    VALUE proc = block_proc_new(bl_proc, data2, current_block_proc(), 1);
    struct capi_frame *saved = frame();
    MrValue small[CAPI_SMALL_ARGS];
    if (capi_ios)
        io_out_all();
    const MrValue *args = mr_args(argc, argv, small);
    struct capi_thread *t = frame_leave(saved);
    MrValue r = api->funcall_sym(saved->ctx, M(obj), (MrSym)mid, argc,
                                 args, M(proc));
    frame_return(t, saved);
    if (t->ios)
        io_in_all();
    return iterate_call(r);
}

VALUE
rb_block_call_kw(VALUE obj, ID mid, int argc, const VALUE *argv, rb_block_call_func_t bl_proc, VALUE data2, int kw_splat)
{
    (void)kw_splat;
    return rb_block_call(obj, mid, argc, argv, bl_proc, data2);
}

/*
 * catch / throw are Kernel's own: `throw` raises the interpreter's throw
 * error, which unwinds through the C frames like any exception, and
 * `catch` with a matching tag swallows it and returns the thrown value.
 */
VALUE
rb_catch_obj(VALUE tag, rb_block_call_func_t func, VALUE data)
{
    return rb_block_call(rb_mKernel, rb_intern("catch"), 1, &tag, func, data);
}

VALUE
rb_catch(const char *tag, rb_block_call_func_t func, VALUE data)
{
    return rb_catch_obj(ID2SYM(rb_intern(tag)), func, data);
}

void
rb_throw_obj(VALUE tag, VALUE val)
{
    BCALLS("throw", rb_mKernel, 2, tag, val);
    rb_bug("rb_throw_obj: throw returned");
}

void
rb_throw(const char *tag, VALUE val)
{
    rb_throw_obj(ID2SYM(rb_intern(tag)), val);
}

struct iterate_args {
    VALUE (*it_proc)(VALUE);
    VALUE data1;
};

static VALUE
iterate_body(VALUE a)
{
    struct iterate_args *ia = (struct iterate_args *)a;
    return ia->it_proc(ia->data1);
}

VALUE
rb_iterate(VALUE (*it_proc)(VALUE), VALUE data1, rb_block_call_func_t bl_proc, VALUE data2)
{
    volatile VALUE proc = block_proc_new(bl_proc, data2, current_block_proc(), 1);
    struct iterate_args ia = { it_proc, data1 };
    capi_own()->pass_block = M(proc);
    int state;
    VALUE r = rb_protect(iterate_body, (VALUE)&ia, &state);
    capi_own()->pass_block = MR_UNDEF;
    if (state) {
        api->raise_exception(ctx(), M(errinfo_get(1)));
        return iterate_call(MR_UNDEF);
    }
    return r;
}

VALUE
rb_each(VALUE obj)
{
    return rb_funcallv(obj, rb_intern("each"), 0, NULL);
}

VALUE
rb_proc_new(rb_block_call_func_t func, VALUE callback_arg)
{
    return block_proc_new(func, callback_arg, Qnil, 0);
}

void
rb_gc_mark_locations(const VALUE *start, const VALUE *end)
{
    for (const VALUE *p = start; p < end; p++)
        rb_gc_mark(*p);
}

/* ---------------------------------------------------------------------
 * Struct
 * --------------------------------------------------------------------- */

static VALUE
struct_define(VALUE outer, const char *name, va_list ap)
{
    VALUE args = rb_ary_new();
    if (name && outer == Qundef)
        rb_ary_push(args, rb_str_new_cstr(name));
    for (const char *m; (m = va_arg(ap, const char *)) != NULL;)
        rb_ary_push(args, ID2SYM(rb_intern(m)));
    VALUE klass = rb_apply(rb_cStruct, rb_intern("new"), args);
    if (name && outer != Qundef)
        rb_define_const(outer, name, klass);
    return klass;
}

VALUE
rb_struct_define(const char *name, ...)
{
    va_list ap;
    va_start(ap, name);
    VALUE klass = struct_define(Qundef, name, ap);
    va_end(ap);
    return klass;
}

VALUE
rb_struct_define_under(VALUE outer, const char *name, ...)
{
    va_list ap;
    va_start(ap, name);
    VALUE klass = struct_define(outer, name, ap);
    va_end(ap);
    return klass;
}

VALUE
rb_struct_s_members(VALUE klass)
{
    return BCALLS("members", klass, 0);
}

VALUE
rb_struct_members(VALUE st)
{
    return BCALL(rb_cStruct, "members", st, 0);
}

VALUE
rb_struct_new(VALUE klass, ...)
{
    long n = RARRAY_LEN(rb_struct_s_members(klass));
    VALUE *argv = ALLOCA_N(VALUE, n > 0 ? n : 1);
    va_list ap;
    va_start(ap, klass);
    for (long i = 0; i < n; i++)
        argv[i] = va_arg(ap, VALUE);
    va_end(ap);
    return rb_class_new_instance((int)n, argv, klass);
}

VALUE
rb_struct_alloc(VALUE klass, VALUE values)
{
    return rb_apply(klass, rb_intern("new"), values);
}

VALUE
rb_struct_initialize(VALUE self, VALUE values)
{
    /* struct.c's rb_struct_modify: a frozen struct or Data is not
     * refilled (Data#initialize itself does not check). */
    rb_check_frozen(self);
    VALUE data = rb_const_get(rb_cObject, rb_intern("Data"));
    if (!RTEST(rb_obj_is_kind_of(self, data))) {
        rb_apply(self, rb_intern("initialize"), values);
        return Qnil;
    }
    /* struct.c fills a Data positionally, as Struct#initialize would,
     * and freezes it: Data#initialize takes the members by keyword. */
    VALUE members = BCALLS("members", rb_obj_class(self), 0);
    long n = RARRAY_LEN(members), argc = RARRAY_LEN(values);
    if (argc > n)
        rb_raise(rb_eArgError, "struct size differs");
    VALUE kw = rb_hash_new();
    for (long i = 0; i < n; i++)
        rb_hash_aset(kw, RARRAY_AREF(members, i), i < argc ? RARRAY_AREF(values, i) : Qnil);
    BCALLK(rb_cStruct, "initialize", self, 1, &kw, MR_UNDEF, RB_PASS_KEYWORDS);
    rb_obj_freeze(self);
    return Qnil;
}

VALUE
rb_struct_aref(VALUE st, VALUE idx)
{
    return BCALL(rb_cStruct, "[]", st, 1, idx);
}

VALUE
rb_struct_aset(VALUE st, VALUE idx, VALUE val)
{
    return BCALL(rb_cStruct, "[]=", st, 2, idx, val);
}

VALUE
rb_struct_getmember(VALUE st, ID id)
{
    return rb_struct_aref(st, ID2SYM(id));
}

VALUE
rb_struct_size(VALUE st)
{
    return BCALL(rb_cStruct, "size", st, 0);
}

/* ---- stage 4: what bcrypt, msgpack and json asked for ------------------ */

void
rb_ext_ractor_safe(bool flag)
{
    (void)flag;
}

/* ---- ruby/ractor.h ---------------------------------------------------- */

/*
 * Ractor-local storage. The main Ractor's is in the key. That of another is
 * in the Ractor object, a hidden instance variable per key, so it goes with
 * the Ractor: a VALUE in an Array of its own (which tells nil from unset),
 * a pointer in a TypedData that marks and frees it.
 *
 * A key is never freed, as in CRuby.
 */
struct rb_ractor_local_key_struct {
    ID ivar;
    bool main_set;
    VALUE main_value;
    void *main_ptr;
    /* The main Ractor's pointer, for its mark function. */
    VALUE main_holder;
    rb_data_type_t type;
    rb_data_type_t main_type;
};

const struct rb_ractor_local_storage_type rb_ractor_local_storage_type_free = {
    NULL,
    ruby_xfree,
};

/* The current Ractor, nil for the main one (`Ractor` is not loaded for it). */
static VALUE
ractor_unless_main(void)
{
    return BCALLS("__current_ractor", rb_cThread, 0);
}

static rb_ractor_local_key_t
ractor_local_newkey(void)
{
    struct rb_ractor_local_key_struct *key = xcalloc(1, sizeof(*key));
    char name[48];
    snprintf(name, sizeof(name), "__capi_ractor_local_%p", (void *)key);
    key->ivar = rb_intern(name);
    key->main_value = key->main_holder = Qnil;
    return key;
}

rb_ractor_local_key_t
rb_ractor_local_storage_value_newkey(void)
{
    rb_ractor_local_key_t key = ractor_local_newkey();
    rb_gc_register_address(&key->main_value);
    return key;
}

bool
rb_ractor_local_storage_value_lookup(rb_ractor_local_key_t key, VALUE *val)
{
    VALUE ractor = ractor_unless_main();
    if (NIL_P(ractor)) {
        if (key->main_set)
            *val = key->main_value;
        return key->main_set;
    }
    VALUE cell = rb_ivar_get(ractor, key->ivar);
    if (NIL_P(cell))
        return false;
    *val = rb_ary_entry(cell, 0);
    return true;
}

VALUE
rb_ractor_local_storage_value(rb_ractor_local_key_t key)
{
    VALUE val = Qnil;
    rb_ractor_local_storage_value_lookup(key, &val);
    return val;
}

void
rb_ractor_local_storage_value_set(rb_ractor_local_key_t key, VALUE val)
{
    VALUE ractor = ractor_unless_main();
    if (NIL_P(ractor)) {
        key->main_value = val;
        key->main_set = true;
    }
    else {
        rb_ivar_set(ractor, key->ivar, rb_ary_new_from_args(1, val));
    }
}

rb_ractor_local_key_t
rb_ractor_local_storage_ptr_newkey(const struct rb_ractor_local_storage_type *type)
{
    rb_ractor_local_key_t key = ractor_local_newkey();
    key->type.wrap_struct_name = key->main_type.wrap_struct_name = "ractor-local storage";
    key->type.function.dmark = key->main_type.function.dmark = type->mark;
    key->type.function.dfree = type->free;
    if (type->mark)
        rb_gc_register_address(&key->main_holder);
    return key;
}

void *
rb_ractor_local_storage_ptr(rb_ractor_local_key_t key)
{
    VALUE ractor = ractor_unless_main();
    if (NIL_P(ractor))
        return key->main_ptr;
    VALUE holder = rb_ivar_get(ractor, key->ivar);
    return NIL_P(holder) ? NULL : rb_check_typeddata(holder, &key->type);
}

void
rb_ractor_local_storage_ptr_set(rb_ractor_local_key_t key, void *ptr)
{
    VALUE ractor = ractor_unless_main();
    if (NIL_P(ractor)) {
        key->main_ptr = ptr;
        if (!key->main_type.function.dmark)
            return;
        if (NIL_P(key->main_holder))
            key->main_holder = rb_data_typed_object_wrap(0, ptr, &key->main_type);
        else
            DATA_PTR(key->main_holder) = ptr;
        return;
    }
    /* The pointer that was there is the caller's again, not freed. */
    VALUE holder = rb_ivar_get(ractor, key->ivar);
    if (NIL_P(holder))
        rb_ivar_set(ractor, key->ivar, rb_data_typed_object_wrap(0, ptr, &key->type));
    else
        DATA_PTR(holder) = ptr;
}

VALUE rb_ractor_stdin(void) { return rb_gv_get("$stdin"); }
VALUE rb_ractor_stdout(void) { return rb_gv_get("$stdout"); }
VALUE rb_ractor_stderr(void) { return rb_gv_get("$stderr"); }
void rb_ractor_stdin_set(VALUE io) { rb_gv_set("$stdin", io); }
void rb_ractor_stdout_set(VALUE io) { rb_gv_set("$stdout", io); }
void rb_ractor_stderr_set(VALUE io) { rb_gv_set("$stderr", io); }

VALUE
rb_ractor_make_shareable(VALUE obj)
{
    return rb_funcall(rb_cRactor, rb_intern("make_shareable"), 1, obj);
}

VALUE
rb_ractor_make_shareable_copy(VALUE obj)
{
    VALUE args[2] = { obj, rb_hash_new() };
    rb_hash_aset(args[1], ID2SYM(rb_intern("copy")), Qtrue);
    return rb_funcallv_kw(rb_cRactor, rb_intern("make_shareable"), 2, args, RB_PASS_KEYWORDS);
}

bool
rb_ractor_shareable_p_continue(VALUE obj)
{
    return RTEST(rb_funcall(rb_cRactor, rb_intern("shareable?"), 1, obj));
}

/* ---- Bignum ----------------------------------------------------------- */

long long
rb_big2ll(VALUE big)
{
    return rb_num2ll(big);
}

unsigned long long
rb_big2ull(VALUE big)
{
    return rb_num2ull(big);
}

long
rb_big2long(VALUE big)
{
    return rb_num2long(big);
}

unsigned long
rb_big2ulong(VALUE big)
{
    return rb_num2ulong(big);
}

double
rb_big2dbl(VALUE big)
{
    return rb_num2dbl(big);
}

VALUE
rb_big2str(VALUE big, int base)
{
    return BCALL(rb_cInteger, "to_s", big, 1, INT2FIX(base));
}

VALUE
rb_dbl2big(double d)
{
    return BCALL(rb_cFloat, "to_i", rb_float_new(d), 0);
}

#define BIG_BINOP(name, op) \
    VALUE name(VALUE x, VALUE y) { return BCALL(rb_cInteger, op, x, 1, y); }
BIG_BINOP(rb_big_cmp, "<=>")
BIG_BINOP(rb_big_eq, "==")
BIG_BINOP(rb_big_plus, "+")
BIG_BINOP(rb_big_minus, "-")
BIG_BINOP(rb_big_mul, "*")
BIG_BINOP(rb_big_div, "/")
BIG_BINOP(rb_big_modulo, "%")
BIG_BINOP(rb_big_pow, "**")
BIG_BINOP(rb_big_and, "&")
BIG_BINOP(rb_big_or, "|")
BIG_BINOP(rb_big_xor, "^")
BIG_BINOP(rb_big_lshift, "<<")
BIG_BINOP(rb_big_rshift, ">>")
#undef BIG_BINOP

VALUE
rb_big_norm(VALUE x)
{
    return x;
}

int
rb_monoruby_integer_positive_p(VALUE i)
{
    if (FIXNUM_P(i))
        return FIX2LONG(i) >= 0;
    return !RTEST(BCALL(rb_cInteger, "negative?", i, 0));
}

size_t
rb_absint_size(VALUE val, int *nlz_bits_ret)
{
    long bits;
    if (HAVE_API(int_abs_bit_length) && RB_INTEGER_TYPE_P(val)) {
        int64_t b = api->int_abs_bit_length(ctx(), M(val));
        if (b < 0)
            capi_unwind();
        bits = (long)b;
    } else {
        VALUE abs = BCALL(rb_cInteger, "abs", val, 0);
        bits = NUM2LONG(BCALL(rb_cInteger, "bit_length", abs, 0));
    }
    size_t size = (size_t)((bits + 7) / 8);
    if (nlz_bits_ret)
        *nlz_bits_ret = (int)(size * 8 - (size_t)bits);
    return size;
}

/* bignum.c's rb_integer_pack: the low numwords * wordsize bytes of val
 * (two's complement with INTEGER_PACK_2COMP, the absolute value
 * otherwise) in the requested word and byte order. Returns val's sign,
 * doubled when its absolute value does not fit. */
int
rb_integer_pack(VALUE val, void *words, size_t numwords, size_t wordsize, size_t nails, int flags)
{
    if (nails != 0)
        rb_raise(rb_eNotImpError, "rb_integer_pack: nails are not supported");
    val = rb_to_int(val);
    size_t n = numwords * wordsize;
    int msword = flags & INTEGER_PACK_MSWORD_FIRST;
    int msbyte = (flags & INTEGER_PACK_MSBYTE_FIRST)
        || ((flags & INTEGER_PACK_NATIVE_BYTE_ORDER) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__);
    if (HAVE_API(int_pack_le)) {
        /* The interpreter writes the low n bytes, least significant
           first; only the word and byte order is left to do here. */
        unsigned char small[64];
        unsigned char *out = (unsigned char *)words;
        unsigned char *le = (!msword && !msbyte) ? out
                          : n <= sizeof(small) ? small
                                               : (unsigned char *)frame_buf(n);
        int sign = api->int_pack_le(ctx(), M(val), le, n, (flags & INTEGER_PACK_2COMP) != 0);
        if (sign == INT_MIN)
            capi_unwind();
        if (le != out) {
            for (size_t i = 0; i < n; i++) {
                size_t w = i / wordsize, b = i % wordsize;
                size_t wi = msword ? numwords - 1 - w : w;
                size_t bi = msbyte ? wordsize - 1 - b : b;
                out[wi * wordsize + bi] = le[i];
            }
        }
        return sign;
    }
    int sign = FIXNUM_P(val) ? (FIX2LONG(val) > 0) - (FIX2LONG(val) < 0)
                             : NUM2INT(BCALL(rb_cInteger, "<=>", val, 1, INT2FIX(0)));
    VALUE abs = BCALL(rb_cInteger, "abs", val, 0);
    VALUE limit = BCALL(rb_cInteger, "<<", INT2FIX(1), 1, SIZET2NUM(n * 8));
    int cmp = NUM2INT(BCALL(rb_cInteger, "<=>", abs, 1, limit));
    int overflow = cmp > 0 || (cmp == 0 && !(sign < 0 && (flags & INTEGER_PACK_2COMP)));
    VALUE src = (flags & INTEGER_PACK_2COMP) ? val : abs;
    VALUE mask = BCALL(rb_cInteger, "-", limit, 1, INT2FIX(1));
    VALUE bytes = BCALL(rb_cInteger, "digits", BCALL(rb_cInteger, "&", src, 1, mask), 1, INT2FIX(256));
    long have = RARRAY_LEN(bytes);
    unsigned char *out = (unsigned char *)words;
    for (size_t i = 0; i < n; i++) {
        size_t w = i / wordsize, b = i % wordsize;
        unsigned char byte = (long)i < have ? (unsigned char)NUM2INT(rb_ary_entry(bytes, (long)i)) : 0;
        size_t wi = msword ? numwords - 1 - w : w;
        size_t bi = msbyte ? wordsize - 1 - b : b;
        out[wi * wordsize + bi] = byte;
    }
    return overflow ? sign * 2 : sign;
}

int
rb_absint_singlebit_p(VALUE val)
{
    VALUE abs = BCALL(rb_cInteger, "abs", val, 0);
    if (!RTEST(BCALL(rb_cInteger, ">", abs, 1, INT2FIX(0))))
        return 0;
    VALUE below = BCALL(rb_cInteger, "-", abs, 1, INT2FIX(1));
    VALUE and = BCALL(rb_cInteger, "&", abs, 1, below);
    return RTEST(BCALL(rb_cInteger, "==", and, 1, INT2FIX(0)));
}

/* ---- Proc / IO -------------------------------------------------------- */

int
rb_proc_arity(VALUE proc)
{
    return NUM2INT(BCALL(rb_cProc, "arity", proc, 0));
}

VALUE
rb_proc_lambda_p(VALUE proc)
{
    return BCALL(rb_cProc, "lambda?", proc, 0);
}

VALUE
rb_io_write(VALUE io, VALUE str)
{
    return rb_funcall(io, rb_intern("write"), 1, str);
}

VALUE
rb_io_flush(VALUE io)
{
    return BCALL(rb_cIO, "flush", io, 0);
}

/* io.c's rb_io_puts / rb_io_print / rb_io_printf: written over `write`
 * alone, so they serve any object that has one, as CRuby's do. An
 * extension's own `puts` (StringIO's, through IO::generic_writable) is
 * this function, so forwarding to `io.puts` would recurse. */
static VALUE
io_puts_ary(VALUE ary, VALUE out, int recur)
{
    if (recur) {
        VALUE s = rb_str_new_cstr("[...]");
        return rb_io_puts(1, &s, out);
    }
    for (long i = 0; i < RARRAY_LEN(ary); i++) {
        VALUE e = rb_ary_entry(ary, i);
        rb_io_puts(1, &e, out);
    }
    return Qtrue;
}

static VALUE
io_puts_ary_protected(VALUE argp)
{
    VALUE *args = (VALUE *)argp;
    return io_puts_ary(args[0], args[1], 0);
}

static int
io_puts_on_stack(VALUE ary, VALUE *stack, int depth)
{
    for (int i = 0; i < depth; i++)
        if (stack[i] == ary)
            return 1;
    return 0;
}

/* The arrays being printed, innermost last: a nested reference to one of
 * them prints as "[...]" (rb_exec_recursive's protocol for io_puts_ary). */
static VALUE io_puts_stack[64];
static int io_puts_depth;

VALUE
rb_io_puts(int argc, const VALUE *argv, VALUE out)
{
    if (argc == 0) {
        rb_io_write(out, rb_default_rs);
        return Qnil;
    }
    for (int i = 0; i < argc; i++) {
        VALUE line = rb_check_array_type(argv[i]);
        if (!NIL_P(line)) {
            if (io_puts_on_stack(line, io_puts_stack, io_puts_depth)) {
                io_puts_ary(line, out, 1);
            }
            else if (io_puts_depth < (int)(sizeof(io_puts_stack) / sizeof(io_puts_stack[0]))) {
                int state = 0;
                io_puts_stack[io_puts_depth++] = line;
                VALUE args[2] = {line, out};
                rb_protect(io_puts_ary_protected, (VALUE)args, &state);
                io_puts_depth--;
                if (state)
                    rb_jump_tag(state);
            }
            else {
                io_puts_ary(line, out, 0);
            }
            continue;
        }
        line = rb_obj_as_string(argv[i]);
        long len = RSTRING_LEN(line);
        if (len == 0 || RSTRING_PTR(line)[len - 1] != '\n') {
            VALUE args[2] = {line, rb_default_rs};
            rb_funcallv(out, rb_intern("write"), 2, args);
        }
        else {
            rb_io_write(out, line);
        }
    }
    return Qnil;
}

VALUE
rb_io_print(int argc, const VALUE *argv, VALUE out)
{
    VALUE line;
    if (argc == 0) {
        argc = 1;
        line = rb_lastline_get();
        argv = &line;
    }
    VALUE ofs = rb_gv_get("$,");
    VALUE ors = rb_output_rs;
    if (argc > 1 && !NIL_P(ofs))
        rb_category_warn(RB_WARN_CATEGORY_DEPRECATED, "$, is set to non-nil value");
    for (int i = 0; i < argc; i++) {
        if (!NIL_P(ofs) && i > 0)
            rb_io_write(out, ofs);
        rb_io_write(out, argv[i]);
    }
    if (argc > 0 && !NIL_P(ors))
        rb_io_write(out, ors);
    return Qnil;
}

VALUE
rb_f_sprintf(int argc, const VALUE *argv)
{
    return BCALLVS("format", rb_mKernel, argc, argv);
}

VALUE
rb_io_printf(int argc, const VALUE *argv, VALUE out)
{
    rb_io_write(out, rb_f_sprintf(argc, argv));
    return Qnil;
}

VALUE
rb_io_gets(VALUE io)
{
    return BCALL(rb_cIO, "gets", io, 0);
}

VALUE
rb_io_getbyte(VALUE io)
{
    return BCALL(rb_cIO, "getbyte", io, 0);
}

VALUE
rb_io_close(VALUE io)
{
    return BCALL(rb_cIO, "close", io, 0);
}

VALUE
rb_io_eof(VALUE io)
{
    return BCALL(rb_cIO, "eof?", io, 0);
}

VALUE
rb_io_binmode(VALUE io)
{
    return BCALL(rb_cIO, "binmode", io, 0);
}

VALUE
rb_io_addstr(VALUE io, VALUE str)
{
    rb_io_write(io, str);
    return io;
}

VALUE
rb_io_get_io(VALUE io)
{
    return rb_convert_type(io, T_FILE, "IO", "to_io");
}

VALUE
rb_io_check_io(VALUE io)
{
    return rb_check_convert_type(io, T_FILE, "IO", "to_io");
}

VALUE
rb_io_taint_check(VALUE io)
{
    rb_check_frozen(io);
    return io;
}

/* ---- io.c's mode and encoding parsing -----------------------------------
 * Ports of io.c's rb_io_modestr_fmode, rb_io_oflags_fmode,
 * rb_io_extract_encoding_option and rb_io_extract_modeenc (with their
 * helpers), so an extension that opens a stream of its own (stringio)
 * takes a mode string, `mode:` / `flags:` / `binmode:` / `textmode:` and
 * the encoding options exactly as IO.new does. */

static const char bom_prefix[] = "bom|";
static const char utf_prefix[] = "utf-";
enum { bom_prefix_len = (int)sizeof(bom_prefix) - 1 };
enum { utf_prefix_len = (int)sizeof(utf_prefix) - 1 };

static int
io_encname_bom_p(const char *name, long len)
{
    return len > bom_prefix_len && strncasecmp(name, bom_prefix, bom_prefix_len) == 0;
}

int
rb_io_modestr_fmode(const char *modestr)
{
    int fmode = 0;
    const char *m = modestr, *p = NULL;

    switch (*m++) {
      case 'r':
        fmode |= FMODE_READABLE;
        break;
      case 'w':
        fmode |= FMODE_WRITABLE | FMODE_TRUNC | FMODE_CREATE;
        break;
      case 'a':
        fmode |= FMODE_WRITABLE | FMODE_APPEND | FMODE_CREATE;
        break;
      default:
        goto error;
    }

    while (*m) {
        switch (*m++) {
          case 'b':
            fmode |= FMODE_BINMODE;
            break;
          case 't':
            fmode |= FMODE_TEXTMODE;
            break;
          case '+':
            fmode |= FMODE_READWRITE;
            break;
          case 'x':
            if (modestr[0] != 'w')
                goto error;
            fmode |= FMODE_EXCL;
            break;
          default:
            goto error;
          case ':':
            p = strchr(m, ':');
            if (io_encname_bom_p(m, p ? (long)(p - m) : (long)strlen(m)))
                fmode |= FMODE_SETENC_BY_BOM;
            goto finished;
        }
    }

  finished:
    if ((fmode & FMODE_BINMODE) && (fmode & FMODE_TEXTMODE))
        goto error;

    return fmode;

  error:
    rb_raise(rb_eArgError, "invalid access mode %s", modestr);
}

int
rb_io_oflags_fmode(int oflags)
{
    int fmode = 0;

    switch (oflags & O_ACCMODE) {
      case O_RDONLY:
        fmode = FMODE_READABLE;
        break;
      case O_WRONLY:
        fmode = FMODE_WRITABLE;
        break;
      case O_RDWR:
        fmode = FMODE_READWRITE;
        break;
    }
    if (oflags & O_APPEND)
        fmode |= FMODE_APPEND;
    if (oflags & O_TRUNC)
        fmode |= FMODE_TRUNC;
    if (oflags & O_CREAT)
        fmode |= FMODE_CREATE;
    if (oflags & O_EXCL)
        fmode |= FMODE_EXCL;
    return fmode;
}

static int
io_fmode_oflags(int fmode)
{
    int oflags = 0;

    switch (fmode & FMODE_READWRITE) {
      case FMODE_READABLE:
        oflags |= O_RDONLY;
        break;
      case FMODE_WRITABLE:
        oflags |= O_WRONLY;
        break;
      case FMODE_READWRITE:
        oflags |= O_RDWR;
        break;
    }
    if (fmode & FMODE_APPEND)
        oflags |= O_APPEND;
    if (fmode & FMODE_TRUNC)
        oflags |= O_TRUNC;
    if (fmode & FMODE_CREATE)
        oflags |= O_CREAT;
    if (fmode & FMODE_EXCL)
        oflags |= O_EXCL;
    return oflags;
}

int
rb_io_modestr_oflags(const char *modestr)
{
    return io_fmode_oflags(rb_io_modestr_fmode(modestr));
}

/* NULL => the default encoding; Qnil => none given (internal only). */
static void
io_ext_int_to_encs(rb_encoding *ext, rb_encoding *intern, rb_encoding **enc, rb_encoding **enc2, int fmode)
{
    int default_ext = 0;

    if (ext == NULL) {
        ext = rb_default_external_encoding();
        default_ext = 1;
    }
    if (rb_is_ascii8bit_enc(ext)) {
        intern = NULL;
    }
    else if (intern == NULL) {
        intern = rb_default_internal_encoding();
    }
    if (intern == NULL || intern == (rb_encoding *)Qnil ||
        (!(fmode & FMODE_SETENC_BY_BOM) && (intern == ext))) {
        *enc = (default_ext && intern != ext) ? NULL : ext;
        *enc2 = NULL;
    }
    else {
        *enc = intern;
        *enc2 = ext;
    }
}

static void
unsupported_encoding(const char *name, rb_encoding *enc)
{
    rb_enc_warn(enc, "Unsupported encoding %s ignored", name);
}

static void
parse_mode_enc(const char *estr, rb_encoding *estr_enc,
               rb_encoding **enc_p, rb_encoding **enc2_p, int *fmode_p)
{
    const char *p;
    char encname[ENCODING_MAXNAMELEN + 1];
    int idx, idx2;
    int fmode = fmode_p ? *fmode_p : 0;
    rb_encoding *ext_enc, *int_enc;
    long len;

    p = strrchr(estr, ':');
    len = p ? (p++ - estr) : (long)strlen(estr);
    if ((fmode & FMODE_SETENC_BY_BOM) || io_encname_bom_p(estr, len)) {
        estr += bom_prefix_len;
        len -= bom_prefix_len;
        if (!strncasecmp(estr, utf_prefix, utf_prefix_len)) {
            fmode |= FMODE_SETENC_BY_BOM;
        }
        else {
            rb_enc_warn(estr_enc, "BOM with non-UTF encoding %s is nonsense", estr);
            fmode &= ~FMODE_SETENC_BY_BOM;
        }
    }
    if (len == 0 || len > ENCODING_MAXNAMELEN) {
        idx = -1;
    }
    else {
        if (p) {
            memcpy(encname, estr, len);
            encname[len] = '\0';
            estr = encname;
        }
        idx = rb_enc_find_index(estr);
    }
    if (fmode_p)
        *fmode_p = fmode;

    if (idx >= 0) {
        ext_enc = rb_enc_from_index(idx);
    }
    else {
        if (idx != -2)
            unsupported_encoding(estr, estr_enc);
        ext_enc = NULL;
    }

    int_enc = NULL;
    if (p) {
        if (*p == '-' && *(p + 1) == '\0') {
            int_enc = (rb_encoding *)Qnil;
        }
        else {
            idx2 = rb_enc_find_index(p);
            if (idx2 < 0)
                unsupported_encoding(p, estr_enc);
            else if (!(fmode & FMODE_SETENC_BY_BOM) && (idx2 == idx))
                int_enc = (rb_encoding *)Qnil;
            else
                int_enc = rb_enc_from_index(idx2);
        }
    }

    io_ext_int_to_encs(ext_enc, int_enc, enc_p, enc2_p, fmode);
}

int
rb_io_extract_encoding_option(VALUE opt, rb_encoding **enc_p, rb_encoding **enc2_p, int *fmode_p)
{
    VALUE encoding = Qnil, extenc = Qundef, intenc = Qundef, tmp;
    int extracted = 0;
    rb_encoding *extencoding = NULL;
    rb_encoding *intencoding = NULL;

    if (!NIL_P(opt)) {
        VALUE v;
        v = rb_hash_lookup2(opt, ID2SYM(rb_intern("encoding")), Qnil);
        if (v != Qnil) encoding = v;
        v = rb_hash_lookup2(opt, ID2SYM(rb_intern("external_encoding")), Qundef);
        if (v != Qnil) extenc = v;
        v = rb_hash_lookup2(opt, ID2SYM(rb_intern("internal_encoding")), Qundef);
        if (!UNDEF_P(v)) intenc = v;
    }
    if ((!UNDEF_P(extenc) || !UNDEF_P(intenc)) && !NIL_P(encoding)) {
        if (!NIL_P(rb_gv_get("$VERBOSE"))) {
            int idx = rb_to_encoding_index(encoding);
            if (idx >= 0) encoding = rb_enc_from_encoding(rb_enc_from_index(idx));
            rb_warn("Ignoring encoding parameter '%"PRIsVALUE"': %s_encoding is used",
                    encoding, UNDEF_P(extenc) ? "internal" : "external");
        }
        encoding = Qnil;
    }
    if (!UNDEF_P(extenc) && !NIL_P(extenc)) {
        extencoding = rb_to_encoding(extenc);
    }
    if (!UNDEF_P(intenc)) {
        if (NIL_P(intenc)) {
            intencoding = (rb_encoding *)Qnil;
        }
        else if (!NIL_P(tmp = rb_check_string_type(intenc))) {
            char *p = StringValueCStr(tmp);
            if (*p == '-' && *(p + 1) == '\0')
                intencoding = (rb_encoding *)Qnil;
            else
                intencoding = rb_to_encoding(intenc);
        }
        else {
            intencoding = rb_to_encoding(intenc);
        }
        if (extencoding == intencoding)
            intencoding = (rb_encoding *)Qnil;
    }
    if (!NIL_P(encoding)) {
        extracted = 1;
        if (!NIL_P(tmp = rb_check_string_type(encoding)))
            parse_mode_enc(StringValueCStr(tmp), rb_enc_get(tmp), enc_p, enc2_p, fmode_p);
        else
            io_ext_int_to_encs(rb_to_encoding(encoding), NULL, enc_p, enc2_p, 0);
    }
    else if (!UNDEF_P(extenc) || !UNDEF_P(intenc)) {
        extracted = 1;
        io_ext_int_to_encs(extencoding, intencoding, enc_p, enc2_p, 0);
    }
    return extracted;
}

static void
validate_enc_binmode(int *fmode_p, int ecflags, rb_encoding *enc, rb_encoding *enc2)
{
    int fmode = *fmode_p;

    if ((fmode & FMODE_READABLE) && !enc2 && !(fmode & FMODE_BINMODE) &&
        !rb_enc_asciicompat(enc ? enc : rb_default_external_encoding()))
        rb_raise(rb_eArgError, "ASCII incompatible encoding needs binmode");

    if ((fmode & FMODE_BINMODE) && (ecflags & ECONV_NEWLINE_DECORATOR_MASK))
        rb_raise(rb_eArgError, "newline decorator with binary mode");
    if (!(fmode & FMODE_BINMODE) && (ecflags & ECONV_NEWLINE_DECORATOR_MASK)) {
        fmode |= FMODE_TEXTMODE;
        *fmode_p = fmode;
    }
    else if (!(ecflags & ECONV_NEWLINE_DECORATOR_MASK)) {
        fmode &= ~FMODE_TEXTMODE;
        *fmode_p = fmode;
    }
}

static void
extract_binmode(VALUE opthash, int *fmode)
{
    if (!NIL_P(opthash)) {
        VALUE v;
        v = rb_hash_aref(opthash, ID2SYM(rb_intern("textmode")));
        if (!NIL_P(v)) {
            if (*fmode & FMODE_TEXTMODE)
                rb_raise(rb_eArgError, "textmode specified twice");
            if (*fmode & FMODE_BINMODE)
                rb_raise(rb_eArgError, "both textmode and binmode specified");
            if (RTEST(v))
                *fmode |= FMODE_TEXTMODE;
        }
        v = rb_hash_aref(opthash, ID2SYM(rb_intern("binmode")));
        if (!NIL_P(v)) {
            if (*fmode & FMODE_BINMODE)
                rb_raise(rb_eArgError, "binmode specified twice");
            if (*fmode & FMODE_TEXTMODE)
                rb_raise(rb_eArgError, "both textmode and binmode specified");
            if (RTEST(v))
                *fmode |= FMODE_BINMODE;
        }
        if ((*fmode & FMODE_BINMODE) && (*fmode & FMODE_TEXTMODE))
            rb_raise(rb_eArgError, "both textmode and binmode specified");
    }
}

void
rb_io_extract_modeenc(VALUE *vmode_p, VALUE *vperm_p, VALUE opthash,
                      int *oflags_p, int *fmode_p, struct rb_io_encoding *convconfig_p)
{
    VALUE vmode;
    int oflags;
    int fmode;
    rb_encoding *enc, *enc2;
    int ecflags;
    VALUE ecopts;
    int has_enc = 0, has_vmode = 0;
    VALUE intmode;

    vmode = *vmode_p;

    io_ext_int_to_encs(NULL, NULL, &enc, &enc2, 0);

  vmode_handle:
    if (NIL_P(vmode)) {
        fmode = FMODE_READABLE;
        oflags = O_RDONLY;
    }
    else if (!NIL_P(intmode = rb_check_to_integer(vmode, "to_int"))) {
        vmode = intmode;
        oflags = NUM2INT(intmode);
        fmode = rb_io_oflags_fmode(oflags);
    }
    else {
        const char *p;

        StringValue(vmode);
        p = StringValueCStr(vmode);
        fmode = rb_io_modestr_fmode(p);
        oflags = io_fmode_oflags(fmode);
        p = strchr(p, ':');
        if (p) {
            has_enc = 1;
            parse_mode_enc(p + 1, rb_enc_get(vmode), &enc, &enc2, &fmode);
        }
        else {
            rb_encoding *e = (fmode & FMODE_BINMODE) ? rb_ascii8bit_encoding() : NULL;
            io_ext_int_to_encs(e, NULL, &enc, &enc2, fmode);
        }
    }

    if (NIL_P(opthash)) {
        ecflags = 0;
        if (enc2 && (fmode & FMODE_READABLE) && !(fmode & FMODE_BINMODE))
            ; /* SET_UNIVERSAL_NEWLINE_DECORATOR_IF_ENC2: Windows only */
        ecopts = Qnil;
        if (fmode & FMODE_BINMODE) {
            if (!has_enc)
                io_ext_int_to_encs(rb_ascii8bit_encoding(), NULL, &enc, &enc2, fmode);
        }
    }
    else {
        VALUE v;
        if (!has_vmode) {
            v = rb_hash_aref(opthash, ID2SYM(rb_intern("mode")));
            if (!NIL_P(v)) {
                if (!NIL_P(vmode))
                    rb_raise(rb_eArgError, "mode specified twice");
                has_vmode = 1;
                vmode = v;
                goto vmode_handle;
            }
        }
        v = rb_hash_aref(opthash, ID2SYM(rb_intern("flags")));
        if (!NIL_P(v)) {
            v = rb_to_int(v);
            oflags |= NUM2INT(v);
            vmode = INT2NUM(oflags);
            fmode = rb_io_oflags_fmode(oflags);
        }
        extract_binmode(opthash, &fmode);
        if (fmode & FMODE_BINMODE) {
            if (!has_enc)
                io_ext_int_to_encs(rb_ascii8bit_encoding(), NULL, &enc, &enc2, fmode);
        }
        v = rb_hash_aref(opthash, ID2SYM(rb_intern("perm")));
        if (!NIL_P(v)) {
            if (vperm_p) {
                if (!NIL_P(*vperm_p))
                    rb_raise(rb_eArgError, "perm specified twice");
                *vperm_p = v;
            }
        }
        ecflags = 0;
        if (rb_io_extract_encoding_option(opthash, &enc, &enc2, &fmode)) {
            if (has_enc)
                rb_raise(rb_eArgError, "encoding specified twice");
        }
        ecflags = rb_econv_prepare_options(opthash, &ecopts, ecflags);
    }

    validate_enc_binmode(&fmode, ecflags, enc, enc2);

    *vmode_p = vmode;
    *oflags_p = oflags;
    *fmode_p = fmode;
    convconfig_p->enc = enc;
    convconfig_p->enc2 = enc2;
    convconfig_p->ecflags = ecflags;
    convconfig_p->ecopts = ecopts;
}

/* transcode.c's econv_opts + rb_econv_prepare_options: the converter
 * option keys as flags, and the `replace:` / `fallback:` values as a
 * frozen hash (Qnil when there are none). */
static int
econv_opts(VALUE opt, int ecflags)
{
    VALUE v;
    int newlineflag = 0;
    VALUE sym_replace = ID2SYM(rb_intern("replace"));

    v = rb_hash_aref(opt, ID2SYM(rb_intern("invalid")));
    if (NIL_P(v))
        ;
    else if (v == sym_replace)
        ecflags |= ECONV_INVALID_REPLACE;
    else
        rb_raise(rb_eArgError, "unknown value for invalid character option");

    v = rb_hash_aref(opt, ID2SYM(rb_intern("undef")));
    if (NIL_P(v))
        ;
    else if (v == sym_replace)
        ecflags |= ECONV_UNDEF_REPLACE;
    else
        rb_raise(rb_eArgError, "unknown value for undefined character option");

    v = rb_hash_aref(opt, sym_replace);
    if (!NIL_P(v) && !(ecflags & ECONV_INVALID_REPLACE))
        ecflags |= ECONV_UNDEF_REPLACE;

    v = rb_hash_aref(opt, ID2SYM(rb_intern("xml")));
    if (!NIL_P(v)) {
        if (v == ID2SYM(rb_intern("text")))
            ecflags |= ECONV_XML_TEXT_DECORATOR | ECONV_UNDEF_HEX_CHARREF;
        else if (v == ID2SYM(rb_intern("attr")))
            ecflags |= ECONV_XML_ATTR_CONTENT_DECORATOR | ECONV_XML_ATTR_QUOTE_DECORATOR | ECONV_UNDEF_HEX_CHARREF;
        else if (SYMBOL_P(v))
            rb_raise(rb_eArgError, "unexpected value for xml option: %"PRIsVALUE, rb_sym2str(v));
        else
            rb_raise(rb_eArgError, "unexpected value for xml option");
    }

    v = rb_hash_aref(opt, ID2SYM(rb_intern("newline")));
    if (!NIL_P(v)) {
        newlineflag = 2;
        ecflags &= ~ECONV_NEWLINE_DECORATOR_MASK;
        if (v == ID2SYM(rb_intern("universal")))
            ecflags |= ECONV_UNIVERSAL_NEWLINE_DECORATOR;
        else if (v == ID2SYM(rb_intern("crlf")))
            ecflags |= ECONV_CRLF_NEWLINE_DECORATOR;
        else if (v == ID2SYM(rb_intern("cr")))
            ecflags |= ECONV_CR_NEWLINE_DECORATOR;
        else if (v == ID2SYM(rb_intern("lf")))
            ecflags |= ECONV_LF_NEWLINE_DECORATOR;
        else if (SYMBOL_P(v))
            rb_raise(rb_eArgError, "unexpected value for newline option: %"PRIsVALUE, rb_sym2str(v));
        else
            rb_raise(rb_eArgError, "unexpected value for newline option");
    }
    {
        int setflags = 0;
        static const struct { const char *key; int flag; } keys[] = {
            {"universal_newline", ECONV_UNIVERSAL_NEWLINE_DECORATOR},
            {"crlf_newline", ECONV_CRLF_NEWLINE_DECORATOR},
            {"cr_newline", ECONV_CR_NEWLINE_DECORATOR},
            {"lf_newline", ECONV_LF_NEWLINE_DECORATOR},
        };
        for (size_t i = 0; i < sizeof(keys) / sizeof(keys[0]); i++) {
            v = rb_hash_aref(opt, ID2SYM(rb_intern(keys[i].key)));
            if (RTEST(v))
                setflags |= keys[i].flag;
            newlineflag |= !NIL_P(v);
        }
        switch (newlineflag) {
          case 1:
            ecflags &= ~ECONV_NEWLINE_DECORATOR_MASK;
            ecflags |= setflags;
            break;
          case 3:
            rb_warning(":newline option precedes other newline options");
            break;
        }
    }
    return ecflags;
}

int
rb_econv_prepare_options(VALUE opthash, VALUE *opts, int ecflags)
{
    VALUE newhash = Qnil;
    VALUE v;

    if (NIL_P(opthash)) {
        *opts = Qnil;
        return ecflags;
    }
    ecflags = econv_opts(opthash, ecflags);

    v = rb_hash_aref(opthash, ID2SYM(rb_intern("replace")));
    if (!NIL_P(v)) {
        StringValue(v);
        if (!RTEST(BCALL(rb_cString, "valid_encoding?", v, 0))) {
            VALUE dumped = BCALL(rb_cString, "dump", v, 0);
            rb_raise(rb_eArgError, "replacement string is broken: %s as %s",
                     StringValueCStr(dumped), rb_enc_name(rb_enc_get(v)));
        }
        v = rb_str_new_frozen(v);
        newhash = rb_hash_new();
        rb_hash_aset(newhash, ID2SYM(rb_intern("replace")), v);
    }
    v = rb_hash_aref(opthash, ID2SYM(rb_intern("fallback")));
    if (!NIL_P(v)) {
        VALUE h = rb_check_hash_type(v);
        if (NIL_P(h) ? (RTEST(rb_obj_is_proc(v)) || RTEST(rb_obj_is_method(v)) || rb_respond_to(v, rb_intern("[]")))
                     : (v = h, 1)) {
            if (NIL_P(newhash))
                newhash = rb_hash_new();
            rb_hash_aset(newhash, ID2SYM(rb_intern("fallback")), v);
        }
    }
    if (!NIL_P(newhash))
        rb_hash_freeze(newhash);
    *opts = newhash;
    return ecflags;
}

int
rb_econv_prepare_opts(VALUE opthash, VALUE *opts)
{
    return rb_econv_prepare_options(opthash, opts, 0);
}

void
rb_enc_warn(rb_encoding *enc, const char *fmt, ...)
{
    if (NIL_P(rb_gv_get("$VERBOSE")))
        return;
    va_list ap;
    va_start(ap, fmt);
    vwarn(enc, fmt, ap);
    va_end(ap);
}

VALUE
rb_str_replace(VALUE str, VALUE str2)
{
    return BCALL(rb_cString, "replace", str, 1, str2);
}

/* CRuby's fstring table deduplicates; `String#-@` is monoruby's
 * equivalent (a frozen, deduplicated copy). */
VALUE
rb_str_to_interned_str(VALUE str)
{
    return BCALL(rb_cString, "-@", str, 0);
}

/* ---- encoding --------------------------------------------------------- */

int
rb_enc_str_coderange(VALUE str)
{
    if (HAVE_API(str_coderange) && RB_TYPE_P(str, T_STRING)) {
        int cr = api->str_coderange(ctx(), M(str));
        if (cr < 0)
            capi_unwind();
        return cr == 1 ? ENC_CODERANGE_7BIT : cr == 2 ? ENC_CODERANGE_VALID : ENC_CODERANGE_BROKEN;
    }
    if (!RTEST(BCALL(rb_cString, "valid_encoding?", str, 0)))
        return ENC_CODERANGE_BROKEN;
    if (RTEST(BCALL(rb_cString, "ascii_only?", str, 0)))
        return ENC_CODERANGE_7BIT;
    return ENC_CODERANGE_VALID;
}

ID
rb_intern3(const char *name, long len, rb_encoding *enc)
{
    (void)enc;
    return rb_intern2(name, len);
}

VALUE
rb_enc_interned_str(const char *ptr, long len, rb_encoding *enc)
{
    return rb_str_to_interned_str(rb_enc_str_new(ptr, len, enc));
}

VALUE
rb_enc_interned_str_cstr(const char *ptr, rb_encoding *enc)
{
    return rb_enc_interned_str(ptr, (long)strlen(ptr), enc);
}

rb_encoding *
rb_enc_compatible(VALUE str1, VALUE str2)
{
    /* Two Strings: encoding.c's enc_compatible_latter, on the encodings
     * and the cached code ranges, without a call into Ruby. strscan
     * checks its whole subject against every String pattern this way,
     * so this must not cost anything proportional to the subject. */
    if (RB_TYPE_P(str1, T_STRING) && RB_TYPE_P(str2, T_STRING)) {
        rb_encoding *enc1 = rb_enc_get(str1), *enc2 = rb_enc_get(str2);
        if (enc1 && enc2) {
            if (enc1 == enc2)
                return enc1;
            if (RSTRING_LEN(str2) == 0)
                return enc1;
            if (RSTRING_LEN(str1) == 0)
                return rb_enc_asciicompat(enc1) && rb_enc_str_coderange(str2) == ENC_CODERANGE_7BIT ? enc1 : enc2;
            if (!rb_enc_asciicompat(enc1) || !rb_enc_asciicompat(enc2))
                return NULL;
            int cr1 = rb_enc_str_coderange(str1), cr2 = rb_enc_str_coderange(str2);
            if (cr1 != cr2) {
                if (cr1 == ENC_CODERANGE_7BIT)
                    return enc2;
                if (cr2 == ENC_CODERANGE_7BIT)
                    return enc1;
            }
            if (cr2 == ENC_CODERANGE_7BIT)
                return enc1;
            return NULL;
        }
    }
    VALUE e = BCALLS("compatible?", rb_cEncoding, 2, str1, str2);
    return NIL_P(e) ? NULL : rb_to_encoding(e);
}

rb_encoding *
rb_enc_check(VALUE str1, VALUE str2)
{
    rb_encoding *enc = rb_enc_compatible(str1, str2);
    if (!enc) {
        rb_encoding *e1 = rb_enc_get(str1), *e2 = rb_enc_get(str2);
        rb_raise(rb_eEncCompatError, "incompatible character encodings: %s and %s",
                 e1 ? rb_enc_name(e1) : "?", e2 ? rb_enc_name(e2) : "?");
    }
    return enc;
}

/* The byte walks below know UTF-8 (index 1) and treat every other
 * encoding as single-byte, which is right for ASCII-8BIT / US-ASCII and
 * the ISO-8859 family; a multibyte legacy encoding (EUC-JP, Shift_JIS,
 * UTF-16) would need the interpreter's tables. */
static int
enc_is_utf8(rb_encoding *enc)
{
    return enc && enc->ruby_encoding_index == rb_utf8_encindex();
}

int
rb_enc_precise_mbclen(const char *p, const char *e, rb_encoding *enc)
{
    if (p >= e)
        return ONIGENC_CONSTRUCT_MBCLEN_NEEDMORE(1);
    /* monoruby's own walkers (UTF-8, the CJK multibyte sets, the wide
     * forms), answering in Onigmo's encoding; a byte per character for
     * everything else, as on CRuby. */
    return api->enc_precise_mbclen(ctx(), enc ? enc->name : "ASCII-8BIT",
                                   (const unsigned char *)p, (const unsigned char *)e);
}

int
rb_enc_mbclen(const char *p, const char *e, rb_encoding *enc)
{
    int n = rb_enc_precise_mbclen(p, e, enc);
    if (n > 0 && p + n <= e)
        return n;
    /* CRuby: an invalid or truncated character counts as one byte. */
    return 1;
}

long
rb_enc_strlen(const char *p, const char *e, rb_encoding *enc)
{
    /* A fixed-width encoding counts a trailing partial character as one,
     * as CRuby's enc_strlen does. */
    int minlen = rb_enc_mbminlen(enc);
    if (p < e && minlen > 1 && minlen == rb_enc_mbmaxlen(enc))
        return (long)((e - p + minlen - 1) / minlen);
    long n = 0;
    while (p < e) {
        p += rb_enc_mbclen(p, e, enc);
        n++;
    }
    return n;
}

int
rb_enc_codelen(int code, rb_encoding *enc)
{
    if (!enc)
        enc = rb_ascii8bit_encoding();
    int n = ONIGENC_CODE_TO_MBCLEN(enc, (OnigCodePoint)code);
    if (n == 0)
        rb_raise(rb_eArgError, "invalid codepoint 0x%x in %s", (unsigned int)code, rb_enc_name(enc));
    return n;
}

unsigned int
rb_enc_codepoint_len(const char *p, const char *e, int *len_p, rb_encoding *enc)
{
    int len = 0;
    int64_t cp;
    if (p >= e)
        rb_raise(rb_eArgError, "empty string");
    /* monoruby's own decoders, for every encoding it walks. */
    cp = api->enc_codepoint(ctx(), enc ? enc->name : "ASCII-8BIT",
                            (const unsigned char *)p, (const unsigned char *)e, &len);
    if (cp < 0)
        rb_raise(rb_eArgError, "invalid byte sequence in %s", enc ? rb_enc_name(enc) : "ASCII-8BIT");
    if (len_p)
        *len_p = len;
    return (unsigned int)cp;
}

int
rb_enc_mbminlen(rb_encoding *enc)
{
    if (!enc)
        return 1;
    if (!strncasecmp(enc->name, "UTF-16", 6))
        return 2;
    if (!strncasecmp(enc->name, "UTF-32", 6))
        return 4;
    return 1;
}

int
rb_enc_mbmaxlen(rb_encoding *enc)
{
    /* Onigmo's max_enc_len of the multibyte encodings; 1 for the rest. */
    static const struct { const char *name; int len; } multibyte[] = {
        {"UTF-8", 4}, {"UTF8-MAC", 4}, {"UTF8-DoCoMo", 4}, {"UTF8-KDDI", 4},
        {"UTF8-SoftBank", 4}, {"CESU-8", 6}, {"UTF-16BE", 4}, {"UTF-16LE", 4},
        {"UTF-32BE", 4}, {"UTF-32LE", 4}, {"UTF-16", 4}, {"UTF-32", 4},
        {"EUC-JP", 3}, {"eucJP-ms", 3}, {"CP51932", 3}, {"EUC-JIS-2004", 3},
        {"stateless-ISO-2022-JP", 3}, {"stateless-ISO-2022-JP-KDDI", 3},
        {"Shift_JIS", 2}, {"Windows-31J", 2}, {"SJIS-DoCoMo", 2}, {"SJIS-KDDI", 2},
        {"SJIS-SoftBank", 2}, {"MacJapanese", 2}, {"EUC-KR", 2}, {"CP949", 2},
        {"Big5", 2}, {"Big5-HKSCS", 2}, {"Big5-UAO", 2}, {"CP950", 2}, {"CP951", 2},
        {"GBK", 2}, {"GB2312", 2}, {"GB12345", 2}, {"GB18030", 4}, {"EUC-TW", 4},
        {"Emacs-Mule", 4},
    };
    if (!enc)
        return 1;
    if (enc_is_utf8(enc))
        return 4;
    for (size_t i = 0; i < sizeof(multibyte) / sizeof(multibyte[0]); i++)
        if (strcasecmp(enc->name, multibyte[i].name) == 0)
            return multibyte[i].len;
    return 1;
}

int
rb_enc_unicode_p(rb_encoding *enc)
{
    return enc && ONIGENC_IS_UNICODE(enc);
}

int
rb_enc_dummy_p(rb_encoding *enc)
{
    return enc && RTEST(BCALL(rb_cEncoding, "dummy?", rb_enc_from_encoding(enc), 0));
}

void
rb_must_asciicompat(VALUE str)
{
    rb_encoding *enc = rb_enc_get(str);
    if (enc && !rb_enc_asciicompat(enc))
        rb_raise(rb_eEncCompatError, "ASCII incompatible encoding: %s", rb_enc_name(enc));
}

void
rb_enc_raise(rb_encoding *enc, VALUE exc, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    VALUE msg = rb_vsprintf(fmt, ap);
    va_end(ap);
    /* The message is in enc, as CRuby's rb_enc_vsprintf makes it. */
    if (enc)
        rb_enc_associate(msg, enc);
    rb_exc_raise(rb_exc_new_str(exc, msg));
}

int
rb_locale_encindex(void)
{
    return rb_enc_to_index(rb_locale_encoding());
}

int
rb_filesystem_encindex(void)
{
    return rb_enc_to_index(rb_filesystem_encoding());
}

/* The start of the nth character from p (e when there are fewer), as
 * CRuby's str_nth_len finds it. */
char *
rb_enc_nth(const char *p, const char *e, long nth, rb_encoding *enc)
{
    int maxlen = rb_enc_mbmaxlen(enc);
    if (maxlen == 1) {
        p += nth;
    } else if (maxlen == rb_enc_mbminlen(enc)) {
        p += nth * maxlen;
    } else {
        while (p < e && nth-- > 0)
            p += rb_enc_mbclen(p, e, enc);
    }
    return (char *)(p > e ? e : p);
}

/* A replica of ASCII-8BIT flagged dummy, appended to `Encoding.list`
 * (so its index is the list's last), as CRuby defines one. */
int
rb_define_dummy_encoding(const char *name)
{
    if (!HAVE_API(enc_define_dummy))
        rb_raise(rb_eNotImpError, "rb_define_dummy_encoding() is not supported by this monoruby");
    int idx = api->enc_define_dummy(ctx(), name);
    if (idx < 0)
        capi_unwind();
    return idx;
}

/* CRuby's order: an alias that is already a name is an ArgumentError
 * before `orig` is looked at, and an unknown `orig` is -1. */
int
rb_enc_alias(const char *alias, const char *orig)
{
    if (!HAVE_API(enc_alias))
        rb_raise(rb_eNotImpError, "rb_enc_alias() is not supported by this monoruby");
    int idx = api->enc_alias(ctx(), alias, orig);
    if (idx == -2)
        capi_unwind();
    return idx;
}

/* ---- ruby/util.h ------------------------------------------------------ */

char *
ruby_strdup(const char *str)
{
    size_t len = strlen(str) + 1;
    char *p = ruby_xmalloc(len);
    memcpy(p, str, len);
    return p;
}

/* ---- ruby/missing.h --------------------------------------------------- */

/*
 * CRuby's libruby carries these for the C libraries without them (glibc
 * before 2.38), and the extensions taken from CRuby call them (date's
 * strftime). Weak: a libc that has them keeps its own. Apple's has them
 * as fortification macros (ruby.h), so there they are not defined.
 */
#ifndef __APPLE__
__attribute__((weak)) size_t
strlcpy(char *dst, const char *src, size_t size)
{
    size_t len = strlen(src);
    if (size) {
        size_t n = len < size - 1 ? len : size - 1;
        memcpy(dst, src, n);
        dst[n] = '\0';
    }
    return len;
}

__attribute__((weak)) size_t
strlcat(char *dst, const char *src, size_t size)
{
    size_t dlen = strnlen(dst, size);
    if (dlen == size)
        return size + strlen(src);
    return dlen + strlcpy(dst + dlen, src, size - dlen);
}
#endif

unsigned long
ruby_strtoul(const char *str, char **endptr, int base)
{
    return strtoul(str, endptr, base);
}

double
ruby_strtod(const char *str, char **endptr)
{
    return strtod(str, endptr);
}

unsigned long
ruby_scan_digits(const char *str, ssize_t len, int base, size_t *retlen, int *overflow)
{
    const char *start = str;
    unsigned long ret = 0, mul_overflow = (~(unsigned long)0) / (unsigned long)base;
    *overflow = 0;
    if (!len)
        len = -1;
    while (len < 0 || len-- > 0) {
        int c = (unsigned char)*str;
        int d;
        if (rb_isdigit(c))
            d = c - '0';
        else if (rb_isalpha(c))
            d = rb_tolower(c) - 'a' + 10;
        else
            break;
        if (d >= base)
            break;
        if (mul_overflow < ret)
            *overflow = 1;
        ret *= (unsigned long)base;
        {
            unsigned long x = ret;
            ret += (unsigned long)d;
            if (ret < x)
                *overflow = 1;
        }
        str++;
    }
    *retlen = (size_t)(str - start);
    return ret;
}

const char ruby_hexdigits[] = "0123456789abcdef0123456789ABCDEF";

const signed char ruby_digit36_to_number_table[] = {
    /*     0  1  2  3  4  5  6  7  8  9  a  b  c  d  e  f */
    /*0*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*1*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*2*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*3*/  0, 1, 2, 3, 4, 5, 6, 7, 8, 9,-1,-1,-1,-1,-1,-1,
    /*4*/ -1,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,
    /*5*/ 25,26,27,28,29,30,31,32,33,34,35,-1,-1,-1,-1,-1,
    /*6*/ -1,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,
    /*7*/ 25,26,27,28,29,30,31,32,33,34,35,-1,-1,-1,-1,-1,
    /*8*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*9*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*a*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*b*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*c*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*d*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*e*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    /*f*/ -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
};

unsigned long
ruby_scan_oct(const char *start, size_t len, size_t *retlen)
{
    const char *s = start;
    unsigned long v = 0;
    while (len-- && *s >= '0' && *s <= '7')
        v = (v << 3) | (unsigned long)(*s++ - '0');
    *retlen = (size_t)(s - start);
    return v;
}

unsigned long
ruby_scan_hex(const char *start, size_t len, size_t *retlen)
{
    const char *s = start;
    unsigned long v = 0;
    while (len-- && rb_isxdigit((unsigned char)*s)) {
        int c = (unsigned char)*s++;
        v = (v << 4) | (unsigned long)(rb_isdigit(c) ? c - '0' : rb_tolower(c) - 'a' + 10);
    }
    *retlen = (size_t)(s - start);
    return v;
}

/* A merge sort, so the comparator's third argument needs no thread-local
 * trampoline into qsort(3). */
static void
qsort_merge(char *base, char *tmp, size_t lo, size_t hi, size_t size,
            int (*cmp)(const void *, const void *, void *), void *d)
{
    if (hi - lo < 2)
        return;
    size_t mid = lo + (hi - lo) / 2;
    qsort_merge(base, tmp, lo, mid, size, cmp, d);
    qsort_merge(base, tmp, mid, hi, size, cmp, d);
    size_t i = lo, j = mid, k = lo;
    while (i < mid && j < hi) {
        if (cmp(base + i * size, base + j * size, d) <= 0)
            memcpy(tmp + (k++) * size, base + (i++) * size, size);
        else
            memcpy(tmp + (k++) * size, base + (j++) * size, size);
    }
    while (i < mid)
        memcpy(tmp + (k++) * size, base + (i++) * size, size);
    while (j < hi)
        memcpy(tmp + (k++) * size, base + (j++) * size, size);
    memcpy(base + lo * size, tmp + lo * size, (hi - lo) * size);
}

void
ruby_qsort(void *base, const size_t nel, const size_t size,
           int (*cmp)(const void *, const void *, void *), void *d)
{
    if (nel < 2)
        return;
    char *tmp = ruby_xmalloc(nel * size);
    qsort_merge(base, tmp, 0, nel, size, cmp, d);
    ruby_xfree(tmp);
}

char *
ruby_getcwd(void)
{
    VALUE cwd = BCALLS("pwd", rb_path2class("Dir"), 0);
    return ruby_strdup(StringValueCStr(cwd));
}

/* ---- ALLOCV ----------------------------------------------------------- */

void *
rb_alloc_tmp_buffer_with_count(volatile VALUE *store, size_t len, size_t count)
{
    (void)count;
    void *p = ruby_xmalloc(len);
    /* A pointer-sized integer the GC never looks at; ALLOCV_END reads
     * it back, and Qfalse means "nothing allocated". */
    *store = (VALUE)(uintptr_t)p;
    return p;
}

void *
rb_alloc_tmp_buffer(volatile VALUE *store, long len)
{
    if (len < 0)
        rb_raise(rb_eArgError, "negative buffer size (or size too big)");
    return rb_alloc_tmp_buffer_with_count(store, (size_t)len, (size_t)len);
}

void
rb_free_tmp_buffer(volatile VALUE *store)
{
    VALUE v = *store;
    *store = Qfalse;
    if (v != Qfalse && v != 0)
        ruby_xfree((void *)(uintptr_t)v);
}

/* ---------------------------------------------------------------------
 * ruby/re.h — Onigmo through the table, and the regexp helpers strscan
 * needs. The onig_* wrappers carry onigmo.h's signatures; the table's
 * are the same with regex_t / OnigRegion erased to void.
 * --------------------------------------------------------------------- */

#include "ruby/re.h"

static const MrOnigApi *
onig(void)
{
    static const MrOnigApi *t;
    if (!t)
        t = api->onig_api();
    return t;
}

OnigPosition
onig_search(OnigRegex reg, const OnigUChar *str, const OnigUChar *end,
            const OnigUChar *start, const OnigUChar *range, OnigRegion *region,
            OnigOptionType option)
{
    return onig()->search(reg, str, end, start, range, region, option);
}

OnigPosition
onig_match(OnigRegex reg, const OnigUChar *str, const OnigUChar *end,
           const OnigUChar *at, OnigRegion *region, OnigOptionType option)
{
    return onig()->match_at(reg, str, end, at, region, option);
}

OnigRegion *
onig_region_new(void)
{
    return onig()->region_new();
}

void
onig_region_init(OnigRegion *region)
{
    onig()->region_init(region);
}

/* CRuby's Onigmo clears a region it frees in place (`memset` to zero), so
 * a later onig_region_clear / onig_region_set on it starts from nothing.
 * The library monoruby links is older: it frees `beg` / `end` and zeroes
 * `allocated` but leaves `num_regs` and the dangling pointers, and the
 * next onig_region_clear writes through them (strscan's getch after a
 * failed scan, where rb_reg_onig_match freed the registers). */
void
onig_region_free(OnigRegion *region, int free_self)
{
    onig()->region_free(region, free_self);
    if (region && !free_self)
        memset(region, 0, sizeof(*region));
}

void
onig_region_copy(OnigRegion *to, const OnigRegion *from)
{
    onig()->region_copy(to, from);
}

void
onig_region_clear(OnigRegion *region)
{
    onig()->region_clear(region);
}

int
onig_region_resize(OnigRegion *region, int n)
{
    return onig()->region_resize(region, n);
}

int
onig_region_set(OnigRegion *region, int at, int beg, int end)
{
    return onig()->region_set(region, at, beg, end);
}

void
onig_free(OnigRegex reg)
{
    onig()->free(reg);
}

int
onig_name_to_backref_number(OnigRegex reg, const OnigUChar *name,
                            const OnigUChar *name_end, const OnigRegion *region)
{
    return onig()->name_to_backref_number(reg, name, name_end, region);
}

int
onig_foreach_name(OnigRegex reg,
                  int (*func)(const OnigUChar *, const OnigUChar *, int, int *, OnigRegex, void *),
                  void *arg)
{
    return onig()->foreach_name(reg, (int (*)(const uint8_t *, const uint8_t *, int, int *, void *, void *))func, arg);
}

int
onig_number_of_names(const OnigRegexType *reg)
{
    return onig()->number_of_names(reg);
}

int
onig_number_of_captures(const OnigRegexType *reg)
{
    return onig()->number_of_captures(reg);
}

int
onig_number_of_capture_histories(const OnigRegexType *reg)
{
    return onig()->number_of_capture_histories(reg);
}

/* The optional OnigErrorInfo is ignored: only onig_new produces one, and
 * an extension never compiles through this layer. */
int
onig_error_code_to_str(OnigUChar *s, OnigPosition err_code, ...)
{
    return onig()->error_code_to_str(s, err_code);
}

size_t
onig_region_memsize(const OnigRegion *regs)
{
    size_t size = sizeof(*regs);
    if (!regs->allocated)
        return size;
    size += regs->allocated * (sizeof(regs->beg[0]) + sizeof(regs->end[0]));
    return size;
}

/* ---------------------------------------------------------------------
 * Time (ruby/intern.h): each is a call into Time's own methods, so a
 * value an extension builds is exactly what `Time.at` would make.
 * --------------------------------------------------------------------- */

static VALUE
check_time(VALUE t)
{
    if (!RTEST(rb_obj_is_kind_of(t, rb_cTime)))
        rb_raise(rb_eTypeError, "wrong argument type %s (expected time)", displaying_class_of(t));
    return t;
}

VALUE
rb_time_new(time_t sec, long usec)
{
    if (HAVE_API(time_new) && usec > -1000000000L && usec < 1000000000L)
        return check(api->time_new(ctx(), (int64_t)sec, (int64_t)usec * 1000));
    return BCALLS("at", rb_cTime, 3, TIMET2NUM(sec), LONG2NUM(usec),
                      ID2SYM(rb_intern("microsecond")));
}

VALUE
rb_time_nano_new(time_t sec, long nsec)
{
    if (HAVE_API(time_new))
        return check(api->time_new(ctx(), (int64_t)sec, (int64_t)nsec));
    return BCALLS("at", rb_cTime, 3, TIMET2NUM(sec), LONG2NUM(nsec),
                      ID2SYM(rb_intern("nanosecond")));
}

/* `offset` as CRuby reads it: INT_MAX is the local zone, INT_MAX-1 UTC,
 * anything within a day a fixed offset in seconds. */
VALUE
rb_time_timespec_new(const struct timespec *ts, int offset)
{
    VALUE t = rb_time_nano_new(ts->tv_sec, ts->tv_nsec);
    if (offset == INT_MAX)
        return t;
    if (offset == INT_MAX - 1)
        return BCALL(rb_cTime, "utc", t, 0);
    if (-86400 < offset && offset < 86400)
        return BCALL(rb_cTime, "localtime", t, 1, INT2FIX(offset));
    rb_raise(rb_eArgError, "utc_offset out of range");
}

/* `off` is nil for the local zone, else what `Time#localtime` takes (an
 * offset in seconds, "+09:00", "UTC"). */
VALUE
rb_time_num_new(VALUE timev, VALUE off)
{
    VALUE t = BCALLS("at", rb_cTime, 1, timev);
    if (NIL_P(off) || off == Qundef)
        return t;
    return BCALL(rb_cTime, "localtime", t, 1, off);
}

static struct timespec
num_to_timespec(VALUE num, int interval)
{
    const char *tstr = interval ? "time interval" : "time";
    struct timespec ts;
    VALUE t;
    if (RTEST(rb_obj_is_kind_of(num, rb_cTime))) {
        if (interval)
            rb_raise(rb_eTypeError, "can't convert Time into %s", tstr);
        t = num;
    }
    else if (RB_FLOAT_TYPE_P(num)) {
        /* CRuby rounds a Float to the nearest nanosecond rather than
         * keeping its exact binary value as `Time.at` does. */
        double f, d = modf(NUM2DBL(num), &f);
        long nsec;
        if (interval && (f < 0 || d < 0))
            rb_raise(rb_eArgError, "%s must not be negative", tstr);
        if (d >= 0) {
            nsec = (long)(d * 1e9 + 0.5);
            if (nsec >= 1000000000L) {
                nsec -= 1000000000L;
                f += 1;
            }
        }
        else if ((nsec = (long)(-d * 1e9 + 0.5)) > 0) {
            nsec = 1000000000L - nsec;
            f -= 1;
        }
        ts.tv_sec = NUM2TIMET(BCALL(rb_cFloat, "to_i", rb_float_new(f), 0));
        ts.tv_nsec = nsec;
        return ts;
    }
    else if (RB_INTEGER_TYPE_P(num) || RTEST(rb_obj_is_kind_of(num, rb_cRational))) {
        if (interval && RTEST(BCALLC("<", num, 1, INT2FIX(0))))
            rb_raise(rb_eArgError, "%s must not be negative", tstr);
        t = BCALLS("at", rb_cTime, 1, num);
    }
    else {
        rb_raise(rb_eTypeError, "can't convert %" PRIsVALUE " into %s", rb_obj_class(num), tstr);
    }
    ts.tv_sec = NUM2TIMET(BCALL(rb_cTime, "to_i", t, 0));
    ts.tv_nsec = NUM2LONG(BCALL(rb_cTime, "nsec", t, 0));
    return ts;
}

struct timespec
rb_time_timespec(VALUE time)
{
    return num_to_timespec(time, 0);
}

struct timespec
rb_time_timespec_interval(VALUE num)
{
    return num_to_timespec(num, 1);
}

static struct timeval
timespec_to_timeval(struct timespec ts)
{
    struct timeval tv;
    tv.tv_sec = ts.tv_sec;
    tv.tv_usec = (suseconds_t)(ts.tv_nsec / 1000);
    return tv;
}

struct timeval
rb_time_timeval(VALUE time)
{
    return timespec_to_timeval(num_to_timespec(time, 0));
}

struct timeval
rb_time_interval(VALUE num)
{
    return timespec_to_timeval(num_to_timespec(num, 1));
}

VALUE
rb_time_utc_offset(VALUE time)
{
    return BCALL(rb_cTime, "utc_offset", check_time(time), 0);
}

/* Weak: strptime's ruby_time.c carries a definition of its own, which
 * links against the archive only when this one yields. */
__attribute__((weak)) void
rb_timespec_now(struct timespec *ts)
{
    if (clock_gettime(CLOCK_REALTIME, ts) == -1)
        rb_sys_fail("clock_gettime");
}

static regex_t *
check_reg(void *p)
{
    if (!p)
        capi_unwind();
    return (regex_t *)p;
}

regex_t *
rb_reg_ptr(VALUE re)
{
    return check_reg(api->regexp_ptr(ctx(), M(re)));
}

VALUE
rb_reg_source(VALUE re)
{
    return BCALL(rb_cRegexp, "source", re, 0);
}

regex_t *
rb_reg_prepare_re(VALUE re, VALUE str)
{
    return check_reg(api->regexp_prepare(ctx(), M(re), M(str)));
}

OnigPosition
rb_reg_onig_match(VALUE re, VALUE str,
                  OnigPosition (*match)(regex_t *reg, VALUE str, struct re_registers *regs, void *args),
                  void *args, struct re_registers *regs)
{
    regex_t *reg = rb_reg_prepare_re(re, str);
    OnigPosition result = match(reg, str, regs, args);
    if (result < 0) {
        onig_region_free(regs, 0);
        switch (result) {
          case ONIG_MISMATCH:
            break;
          case ONIGERR_TIMEOUT:
            rb_raise(rb_const_get(rb_cRegexp, rb_intern("TimeoutError")), "regexp match timeout");
          default: {
            OnigUChar err[ONIG_MAX_ERROR_MESSAGE_LEN] = "";
            onig_error_code_to_str(err, result);
            rb_raise(rb_eRegexpError, "%s: %s", (const char *)err, RSTRING_PTR(BCALL(rb_cRegexp, "source", re, 0)));
          }
        }
    }
    return result;
}

int
rb_reg_region_copy(struct re_registers *to, const struct re_registers *from)
{
    onig_region_copy(to, from);
    if (to->allocated)
        return 0;
    rb_gc();
    onig_region_copy(to, from);
    if (to->allocated)
        return 0;
    return ONIGERR_MEMORY;
}

long
rb_memsearch(const void *x0, long m, const void *y0, long n, rb_encoding *enc)
{
    const unsigned char *x = x0, *y = y0;
    (void)enc;
    if (m > n)
        return -1;
    if (m == n)
        return memcmp(x0, y0, m) == 0 ? 0 : -1;
    if (m < 1)
        return 0;
    if (m == 1) {
        const unsigned char *ys = memchr(y, *x, n);
        return ys ? ys - y : -1;
    }
    for (long i = 0; i + m <= n; i++) {
        if (y[i] == x[0] && memcmp(y + i, x, m) == 0)
            return i;
    }
    return -1;
}

VALUE
rb_reg_regcomp(VALUE str)
{
    return BCALLS("new", rb_cRegexp, 1, str);
}

VALUE
rb_reg_new_str(VALUE src, int options)
{
    return BCALLS("new", rb_cRegexp, 2, src, INT2FIX(options));
}

VALUE
rb_reg_new(const char *src, long len, int options)
{
    return rb_reg_new_str(rb_str_new(src, len), options);
}

VALUE
rb_reg_quote(VALUE str)
{
    return BCALLS("escape", rb_cRegexp, 1, str);
}

VALUE
rb_reg_match(VALUE re, VALUE str)
{
    return BCALL(rb_cRegexp, "=~", re, 1, str);
}

VALUE
rb_reg_nth_match(int n, VALUE md)
{
    if (NIL_P(md))
        return Qnil;
    if (HAVE_API(match_nth))
        return check(api->match_nth(ctx(), M(md), n));
    return BCALL(rb_cMatch, "[]", md, 1, INT2FIX(n));
}

VALUE
rb_reg_last_match(VALUE md)
{
    return rb_reg_nth_match(0, md);
}

VALUE
rb_reg_match_pre(VALUE md)
{
    if (NIL_P(md))
        return Qnil;
    return BCALL(rb_cMatch, "pre_match", md, 0);
}

VALUE
rb_reg_match_post(VALUE md)
{
    if (NIL_P(md))
        return Qnil;
    return BCALL(rb_cMatch, "post_match", md, 0);
}

int
rb_reg_options(VALUE re)
{
    return (int)NUM2INT(BCALL(rb_cRegexp, "options", re, 0));
}

void
rb_match_busy(VALUE md)
{
    (void)md;
}

int
rb_long2int(long n)
{
    if ((long)(int)n != n)
        rb_raise(rb_eRangeError, "integer %ld too big to convert to 'int'", n);
    return (int)n;
}

void
rb_deprecate_constant(VALUE mod, const char *name)
{
    BCALL(rb_cModule, "deprecate_constant", mod, 1, ID2SYM(rb_intern(name)));
}

/* ---- characters (encoding.h) ------------------------------------------ */

VALUE
rb_enc_uint_chr(unsigned int code, rb_encoding *enc)
{
    return BCALL(rb_cInteger, "chr", UINT2NUM(code), 1, rb_enc_from_encoding(enc));
}

int
rb_monoruby_enc_mbcput(unsigned int c, void *buf, rb_encoding *enc)
{
    VALUE s = rb_enc_uint_chr(c, enc);
    long len = RSTRING_LEN(s);
    memcpy(buf, RSTRING_PTR(s), len);
    return (int)len;
}

rb_encoding *
rb_find_encoding(VALUE enc)
{
    if (RTEST(rb_obj_is_kind_of(enc, rb_cEncoding)))
        return rb_to_encoding(enc);
    VALUE name = rb_check_string_type(enc);
    if (NIL_P(name))
        return rb_to_encoding(enc);
    int idx = rb_enc_find_index(StringValueCStr(name));
    return idx < 0 ? NULL : rb_enc_from_index(idx);
}

/* The head of the character `p` is in, for `s <= p < e`. A UTF-8 lead is
 * found by stepping back over continuation bytes; any other multibyte
 * encoding walks forward from `s`, as Onigmo's left_adjust_char_head does
 * for the encodings without a backward scan. */
char *
rb_enc_left_char_head(const char *s, const char *p, const char *e, rb_encoding *enc)
{
    if (p <= s)
        return (char *)p;
    if (enc_is_utf8(enc)) {
        const char *q = p;
        while (q > s && ((unsigned char)*q & 0xc0) == 0x80 && p - q < 3)
            q--;
        return (char *)q;
    }
    if (enc == NULL || rb_enc_mbmaxlen(enc) == 1)
        return (char *)p;
    const char *q = s;
    while (q < p) {
        int n = rb_enc_mbclen(q, e, enc);
        if (q + n > p)
            return (char *)q;
        q += n;
    }
    return (char *)q;
}

char *
rb_enc_right_char_head(const char *s, const char *p, const char *e, rb_encoding *enc)
{
    char *q = rb_enc_left_char_head(s, p, e, enc);
    if (q == p)
        return q;
    return q + rb_enc_mbclen(q, e, enc);
}

char *
rb_enc_prev_char(const char *s, const char *p, const char *e, rb_encoding *enc)
{
    if (p <= s)
        return NULL;
    return rb_enc_left_char_head(s, p - 1, e, enc);
}

/* ---- io helpers -------------------------------------------------------- */

void
rb_eof_error(void)
{
    rb_raise(rb_eEOFError, "end of file reached");
}

/* `$/`, `$\`, `$;` and the default record separator: CRuby exposes the
 * variables' storage (rb_rs, ...); here they are read from the globals
 * when used. */
VALUE
rb_monoruby_rs(void)
{
    return rb_gv_get("$/");
}

VALUE
rb_monoruby_output_rs(void)
{
    return rb_gv_get("$\\");
}

VALUE
rb_monoruby_stdin(void)
{
    return rb_gv_get("$stdin");
}

VALUE
rb_monoruby_stdout(void)
{
    return rb_gv_get("$stdout");
}

VALUE
rb_monoruby_stderr(void)
{
    return rb_gv_get("$stderr");
}

VALUE
rb_monoruby_output_fs(void)
{
    return rb_gv_get("$,");
}

VALUE
rb_get_argv(void)
{
    return rb_const_get(rb_cObject, rb_intern("ARGV"));
}

VALUE
rb_monoruby_fs(void)
{
    return rb_gv_get("$;");
}

VALUE
rb_monoruby_default_rs(void)
{
    static VALUE rs;
    if (!rs) {
        rs = rb_str_new_frozen(rb_str_new_cstr("\n"));
        api->gc_pin(ctx(), M(rs));
    }
    return rs;
}

/* `$_` of the Ruby frame the running extension method was called from,
 * as a C method shares its caller's in CRuby. */
VALUE
rb_lastline_get(void)
{
    if (HAVE_API(lastline_get))
        return root(R(api->lastline_get(ctx())));
    return Qnil;
}

void
rb_lastline_set(VALUE val)
{
    if (HAVE_API(lastline_set))
        api->lastline_set(ctx(), M(val));
}

/* ---------------------------------------------------------------------
 * What zlib.c needs beyond the rest: buffer capacity, Thread::Mutex,
 * File.open, and transcode.h's converter.
 * --------------------------------------------------------------------- */

size_t
rb_str_capacity(VALUE str)
{
    if (HAVE_API(str_capacity)) {
        int64_t c = api->str_capacity(ctx(), M(str));
        if (c < 0)
            capi_unwind();
        return (size_t)c;
    }
    return (size_t)RSTRING_LEN(str);
}

VALUE
rb_str_locktmp(VALUE str)
{
    rb_check_frozen(str);
    check_rc(api->str_tmplock(ctx(), M(str), 1));
    return str;
}

VALUE
rb_str_unlocktmp(VALUE str)
{
    rb_check_frozen(str);
    check_rc(api->str_tmplock(ctx(), M(str), 0));
    return str;
}

VALUE
rb_f_notimplement(int argc, const VALUE *argv, VALUE obj, VALUE marker)
{
    (void)argc;
    (void)argv;
    (void)obj;
    (void)marker;
    rb_notimplement();
}

static VALUE
mutex_class(void)
{
    static VALUE klass;
    if (!klass) {
        klass = rb_path2class("Thread::Mutex");
        rb_gc_register_address(&klass);
    }
    return klass;
}

VALUE
rb_mutex_new(void)
{
    return BCALLS("new", mutex_class(), 0);
}

VALUE
rb_mutex_locked_p(VALUE mutex)
{
    return BCALL(mutex_class(), "locked?", mutex, 0);
}

VALUE
rb_mutex_trylock(VALUE mutex)
{
    return BCALL(mutex_class(), "try_lock", mutex, 0);
}

VALUE
rb_mutex_lock(VALUE mutex)
{
    return BCALL(mutex_class(), "lock", mutex, 0);
}

VALUE
rb_mutex_unlock(VALUE mutex)
{
    return BCALL(mutex_class(), "unlock", mutex, 0);
}

VALUE
rb_mutex_sleep(VALUE mutex, VALUE timeout)
{
    return BCALL(mutex_class(), "sleep", mutex, 1, timeout);
}

VALUE
rb_mutex_synchronize(VALUE mutex, VALUE (*func)(VALUE arg), VALUE arg)
{
    rb_mutex_lock(mutex);
    return rb_ensure(func, arg, rb_mutex_unlock, mutex);
}

VALUE
rb_file_open_str(VALUE fname, const char *modestr)
{
    FilePathValue(fname);
    return BCALLS("open", rb_cFile, 2, fname, rb_str_new_cstr(modestr));
}

VALUE
rb_file_open(const char *fname, const char *modestr)
{
    return rb_file_open_str(rb_str_new_cstr(fname), modestr);
}

/* The keyword arguments `String#encode` and `Encoding::Converter.new`
 * take for `ecflags` and the `ecopts` hash rb_econv_prepare_options made. */
static VALUE
econv_kwargs(int ecflags, VALUE ecopts)
{
    VALUE h = rb_hash_new();
    VALUE replace = ID2SYM(rb_intern("replace"));
    if ((ecflags & ECONV_INVALID_MASK) == ECONV_INVALID_REPLACE)
        rb_hash_aset(h, ID2SYM(rb_intern("invalid")), replace);
    switch (ecflags & ECONV_UNDEF_MASK) {
    case ECONV_UNDEF_REPLACE:
        rb_hash_aset(h, ID2SYM(rb_intern("undef")), replace);
        break;
    case ECONV_UNDEF_HEX_CHARREF:
        rb_hash_aset(h, ID2SYM(rb_intern("xml")), ID2SYM(rb_intern("text")));
        break;
    }
    static const struct { int flag; const char *key; } newlines[] = {
        {ECONV_UNIVERSAL_NEWLINE_DECORATOR, "universal_newline"},
        {ECONV_CRLF_NEWLINE_DECORATOR, "crlf_newline"},
        {ECONV_CR_NEWLINE_DECORATOR, "cr_newline"},
        {ECONV_LF_NEWLINE_DECORATOR, "lf_newline"},
    };
    for (size_t i = 0; i < sizeof(newlines) / sizeof(newlines[0]); i++) {
        if (ecflags & newlines[i].flag)
            rb_hash_aset(h, ID2SYM(rb_intern(newlines[i].key)), Qtrue);
    }
    if (ecflags & ECONV_XML_TEXT_DECORATOR)
        rb_hash_aset(h, ID2SYM(rb_intern("xml")), ID2SYM(rb_intern("text")));
    if (ecflags & ECONV_XML_ATTR_CONTENT_DECORATOR)
        rb_hash_aset(h, ID2SYM(rb_intern("xml")), ID2SYM(rb_intern("attr")));
    if (RB_TYPE_P(ecopts, T_HASH)) {
        VALUE v = rb_hash_aref(ecopts, replace);
        if (!NIL_P(v))
            rb_hash_aset(h, replace, v);
        v = rb_hash_aref(ecopts, ID2SYM(rb_intern("fallback")));
        if (!NIL_P(v))
            rb_hash_aset(h, ID2SYM(rb_intern("fallback")), v);
    }
    return h;
}

struct rb_econv_t {
    /* The Encoding::Converter, rooted while the struct lives. */
    VALUE conv;
    /* What the last rb_econv_convert ended with, for check_error. */
    rb_econv_result_t last;
};

/* Encoding::Converter, looked up once. */
static VALUE
econv_class(void)
{
    static VALUE klass;
    if (!klass) {
        klass = rb_path2class("Encoding::Converter");
        rb_gc_register_address(&klass);
    }
    return klass;
}

static VALUE
econv_new_body(VALUE argp)
{
    VALUE *a = (VALUE *)argp;
    VALUE klass = econv_class();
    return BCALLK(klass, "new", klass, 3, a, MR_UNDEF, RB_PASS_KEYWORDS);
}

rb_econv_t *
rb_econv_open_opts(const char *senc, const char *denc, int ecflags, VALUE ecopts)
{
    VALUE a[3] = {rb_str_new_cstr(senc), rb_str_new_cstr(denc), econv_kwargs(ecflags, ecopts)};
    int state;
    VALUE conv = protect_quietly(econv_new_body, (VALUE)a, &state);
    if (state) {
        return NULL;
    }
    rb_econv_t *ec = malloc(sizeof(*ec));
    if (!ec)
        rb_memerror();
    ec->conv = conv;
    ec->last = econv_source_buffer_empty;
    rb_gc_register_address(&ec->conv);
    return ec;
}

rb_econv_t *
rb_econv_open(const char *senc, const char *denc, int ecflags)
{
    return rb_econv_open_opts(senc, denc, ecflags, Qnil);
}

VALUE
rb_econv_open_exc(const char *senc, const char *denc, int ecflags)
{
    (void)ecflags;
    return rb_exc_new_str(rb_path2class("Encoding::ConverterNotFoundError"),
                          rb_sprintf("code converter not found (%s to %s)", senc, denc));
}

void
rb_econv_close(rb_econv_t *ec)
{
    if (!ec)
        return;
    rb_gc_unregister_address(&ec->conv);
    free(ec);
}

static const struct {
    const char *name;
    rb_econv_result_t res;
} econv_results[] = {
    {"invalid_byte_sequence", econv_invalid_byte_sequence},
    {"undefined_conversion", econv_undefined_conversion},
    {"destination_buffer_full", econv_destination_buffer_full},
    {"source_buffer_empty", econv_source_buffer_empty},
    {"finished", econv_finished},
    {"after_output", econv_after_output},
    {"incomplete_input", econv_incomplete_input},
};

rb_econv_result_t
rb_econv_convert(rb_econv_t *ec, const unsigned char **sp, const unsigned char *se,
                 unsigned char **dp, unsigned char *de, int flags)
{
    VALUE src = sp ? rb_str_new((const char *)*sp, se - *sp) : Qnil;
    VALUE dst = rb_str_new(0, 0);
    VALUE opts = rb_hash_new();
    if (flags & ECONV_PARTIAL_INPUT)
        rb_hash_aset(opts, ID2SYM(rb_intern("partial_input")), Qtrue);
    if (flags & ECONV_AFTER_OUTPUT)
        rb_hash_aset(opts, ID2SYM(rb_intern("after_output")), Qtrue);
    VALUE args[5] = {src, dst, Qnil, LONG2NUM(de - *dp), opts};
    VALUE r = BCALLK(econv_class(), "primitive_convert", ec->conv, 5, args, MR_UNDEF, RB_PASS_KEYWORDS);
    long out = RSTRING_LEN(dst);
    if (out > de - *dp)
        out = de - *dp;
    memcpy(*dp, RSTRING_PTR(dst), out);
    *dp += out;
    if (sp)
        *sp = se - RSTRING_LEN(src);
    ec->last = econv_source_buffer_empty;
    const char *name = rb_id2name(SYM2ID(r));
    for (size_t i = 0; i < sizeof(econv_results) / sizeof(econv_results[0]); i++) {
        if (strcmp(econv_results[i].name, name) == 0)
            ec->last = econv_results[i].res;
    }
    return ec->last;
}

VALUE
rb_econv_str_convert(rb_econv_t *ec, VALUE src, int flags)
{
    VALUE r = BCALL(econv_class(), "convert", ec->conv, 1, src);
    if (!(flags & ECONV_PARTIAL_INPUT))
        rb_str_buf_append(r, BCALL(econv_class(), "finish", ec->conv, 0));
    ec->last = econv_finished;
    return r;
}

void
rb_econv_check_error(rb_econv_t *ec)
{
    if (ec->last == econv_invalid_byte_sequence || ec->last == econv_undefined_conversion ||
        ec->last == econv_incomplete_input) {
        VALUE err = BCALL(econv_class(), "last_error", ec->conv, 0);
        if (!NIL_P(err))
            rb_exc_raise(err);
    }
}

struct conv_opts_args {
    VALUE str, to, from, kw;
};

static VALUE
conv_opts_body(VALUE argp)
{
    struct conv_opts_args *a = (struct conv_opts_args *)argp;
    VALUE args[3] = {a->to, a->from, a->kw};
    return BCALLK(rb_cString, "encode", a->str, 3, args, MR_UNDEF, RB_PASS_KEYWORDS);
}

VALUE
rb_str_conv_enc_opts(VALUE str, rb_encoding *from, rb_encoding *to, int ecflags, VALUE ecopts)
{
    if (!to)
        return str;
    if (!from)
        from = rb_enc_get(str);
    if (from == to)
        return str;
    if ((rb_enc_asciicompat(to) && rb_enc_asciicompat(from) &&
         rb_enc_str_coderange(str) == ENC_CODERANGE_7BIT) ||
        to->ruby_encoding_index == 0) {
        if (rb_enc_get(str) != to) {
            str = rb_str_dup(str);
            rb_enc_associate(str, to);
        }
        return str;
    }
    struct conv_opts_args a = {str, rb_str_new_cstr(to->name), rb_str_new_cstr(from->name),
                               econv_kwargs(ecflags, ecopts)};
    int state;
    VALUE r = protect_quietly(conv_opts_body, (VALUE)&a, &state);
    if (state) {
        return str;
    }
    return r;
}

/* ---------------------------------------------------------------------
 * ruby_snprintf / ruby_vsnprintf (ruby/subst.h)
 * --------------------------------------------------------------------- */

/* What it takes to format `fmt` as CRuby does. SUBST_SIMPLE: every
 * conversion is one of %%, %c, %s and d/i/u with an optional l, ll or z,
 * without flags, width or precision, which `ruby_vsnprintf` does itself.
 * SUBST_LIBC: some have more to them, but all are of integers, where libc
 * agrees with CRuby. SUBST_OTHER: `capi_vformat`. */
enum { SUBST_SIMPLE, SUBST_LIBC, SUBST_OTHER };

static int
subst_classify(const char *fmt)
{
    int kind = SUBST_SIMPLE;
    for (const char *p = fmt; *p; p++) {
        if (*p != '%')
            continue;
        p++;
        if (*p == '%' || *p == 'c' || *p == 's')
            continue;
        const char *q = p;
        if (*p == 'z')
            p++;
        else if (*p == 'l') {
            p++;
            if (*p == 'l')
                p++;
        }
        if (*p == 'd' || *p == 'i' || *p == 'u')
            continue;
        /* strspn / strchr would cost more than the formatting. */
        for (p = q; (*p >= '0' && *p <= '9') || *p == '-' || *p == '+' || *p == ' ' || *p == '#' ||
                    *p == '.' || *p == '*' || *p == 'h' || *p == 'l' || *p == 'z' || *p == 'j' || *p == 't';
             p++)
            ;
        if (*p != 'd' && *p != 'i' && *p != 'u' && *p != 'x' && *p != 'X' && *p != 'o')
            return SUBST_OTHER;
        kind = SUBST_LIBC;
    }
    return kind;
}

int
ruby_vsnprintf(char *str, size_t n, const char *fmt, va_list ap)
{
    int kind = subst_classify(fmt);
    if (kind == SUBST_LIBC)
        return vsnprintf(str, n, fmt, ap);
    if (kind == SUBST_OTHER) {
        char small[256];
        struct sbuf b = {small, 0, sizeof(small), 0};
        capi_vformat(&b, fmt, ap, 0);
        if (n) {
            size_t m = b.len < n ? b.len : n - 1;
            memcpy(str, b.p, m);
            str[m] = '\0';
        }
        sb_free(&b);
        return (int)b.len;
    }
    size_t len = 0;
    /* `ch` is evaluated exactly once, whether or not it fits: the
       arguments below have side effects (va_arg, --nd). */
#define SUBST_PUT(ch) do { char subst_c_ = (ch); if (len + 1 < n) str[len] = subst_c_; len++; } while (0)
    for (const char *p = fmt; *p; p++) {
        if (*p != '%') {
            SUBST_PUT(*p);
            continue;
        }
        p++;
        if (*p == '%') {
            SUBST_PUT('%');
            continue;
        }
        if (*p == 'c') {
            SUBST_PUT((char)va_arg(ap, int));
            continue;
        }
        if (*p == 's') {
            const char *s = va_arg(ap, const char *);
            if (!s)
                s = "(null)";
            for (; *s; s++)
                SUBST_PUT(*s);
            continue;
        }
        int size = 0; /* 0 int, 1 long, 2 long long, 3 size_t */
        if (*p == 'z') {
            size = 3;
            p++;
        }
        else if (*p == 'l') {
            size = 1;
            p++;
            if (*p == 'l') {
                size = 2;
                p++;
            }
        }
        unsigned long long u;
        int neg = 0;
        if (*p == 'u') {
            switch (size) {
              case 0: u = va_arg(ap, unsigned int); break;
              case 1: u = va_arg(ap, unsigned long); break;
              case 2: u = va_arg(ap, unsigned long long); break;
              default: u = va_arg(ap, size_t); break;
            }
        }
        else {
            long long v;
            switch (size) {
              case 0: v = va_arg(ap, int); break;
              case 1: v = va_arg(ap, long); break;
              case 2: v = va_arg(ap, long long); break;
              default: v = (long long)va_arg(ap, ssize_t); break;
            }
            neg = v < 0;
            u = neg ? 0ULL - (unsigned long long)v : (unsigned long long)v;
        }
        char digits[24];
        int nd = 0;
        do {
            digits[nd++] = (char)('0' + u % 10);
            u /= 10;
        } while (u);
        if (neg)
            SUBST_PUT('-');
        while (nd)
            SUBST_PUT(digits[--nd]);
    }
#undef SUBST_PUT
    if (n)
        str[len < n ? len : n - 1] = '\0';
    return (int)len;
}

int
ruby_snprintf(char *str, size_t n, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    int r = ruby_vsnprintf(str, n, fmt, ap);
    va_end(ap);
    return r;
}

/* ---------------------------------------------------------------------
 * rb_io_t
 *
 * monoruby's IO has no `struct rb_io` an extension could point into, so
 * `GetOpenFile` / `MakeOpenFile` hand out one the layer keeps for the
 * Ruby call that asked (its owner frame): filled from the object through
 * `io_state` (descriptor, the FMODE bits, the buffered input), and
 * written back through `io_update` -- a descriptor stored into a fresh
 * object's `fd`, the mode bits an extension changed (`close_read` clears
 * FMODE_READABLE; FMODE bits the interpreter has no use for are kept for
 * it), the buffered bytes it consumed. The write-back happens
 * before any call into Ruby and when the owner frame ends; after a call
 * into Ruby the struct is refreshed, so a close the Ruby code did shows
 * as `fd == -1`, as it does in CRuby.
 * --------------------------------------------------------------------- */

#include "ruby/fiber/scheduler.h"

struct capi_io {
    struct capi_io *next;
    struct capi_frame *owner;
    VALUE obj;
    rb_io_t fptr;
    /* What the object said at the last sync. */
    int fd0, mode0, rlen0;
    /* Allocated and never initialized: CRuby has no fptr at all for
     * such an object, and rb_io_check_initialized says so. */
    int uninit;
};

static void
io_fill(struct capi_io *e, const MrIoState *st)
{
    int mode = st->mode & ~MR_IO_UNINIT;
    e->uninit = (st->mode & MR_IO_UNINIT) != 0;
    e->fptr.fd = st->fd;
    e->fptr.mode = mode;
    e->fptr.rbuf.ptr = (char *)st->rbuf;
    e->fptr.rbuf.off = 0;
    e->fptr.rbuf.len = (int)st->rbuf_len;
    e->fptr.rbuf.capa = (int)st->rbuf_len;
    /* Only a duplex popen stream (FMODE_DUPLEX, and no FMODE_WRITABLE of
     * its own) has another IO for what is written to it. */
    e->fptr.tied_io_for_writing = Qfalse;
    if ((mode & (FMODE_DUPLEX | FMODE_WRITABLE)) == FMODE_DUPLEX) {
        VALUE w = rb_io_get_write_io(e->obj);
        if (w != e->obj)
            e->fptr.tied_io_for_writing = w;
    }
    e->fd0 = st->fd;
    e->mode0 = mode;
    e->rlen0 = (int)st->rbuf_len;
}

static int
io_sync_in(struct capi_io *e)
{
    MrIoState st;
    if (api->io_state(ctx(), M(e->obj), &st) != 0)
        return -1;
    io_fill(e, &st);
    return 0;
}

/* Write `e` back if the extension changed it; nonzero on failure (the
 * error is pending). */
static int
io_sync_out(struct capi_io *e)
{
    int consumed = e->rlen0 - e->fptr.rbuf.len;
    if (consumed < 0)
        consumed = 0;
    if (e->fptr.fd == e->fd0 && e->fptr.mode == e->mode0 && consumed == 0)
        return 0;
    if (e->fptr.fd == e->fd0) {
        /* The extension kept the descriptor. If the object no longer has
         * it -- Ruby code closed or reopened the IO since the last sync,
         * on a path that did not refresh this struct -- the object's state
         * wins: writing the stale descriptor back would attach a closed
         * (or by now reused) fd to it (#2358). */
        MrIoState st;
        if (api->io_state(ctx(), M(e->obj), &st) != 0)
            return -1;
        if (st.fd != e->fd0) {
            io_fill(e, &st);
            return 0;
        }
    }
    if (api->io_update(ctx(), M(e->obj), e->fptr.fd, e->fptr.mode, (size_t)consumed) != 0)
        return -1;
    return io_sync_in(e);
}

static void
io_out_all(void)
{
    for (struct capi_io *e = capi_ios; e; e = e->next)
        io_sync_out(e);
}

static void
io_in_all(void)
{
    for (struct capi_io *e = capi_ios; e; e = e->next)
        io_sync_in(e);
}

static void io_free_entry(struct capi_io *e);

/* The frame `f` ends: write back and drop the structs it owns. Inner
 * frames end first, so they are the newest entries. */
static void
io_release(struct capi_frame *f)
{
    struct capi_frame *saved = capi_cur;
    capi_cur = f;
    struct capi_io **pp = &capi_ios;
    while (*pp) {
        struct capi_io *e = *pp;
        if (e->owner == f) {
            io_sync_out(e);
            *pp = e->next;
            io_free_entry(e);
        } else {
            pp = &e->next;
        }
    }
    capi_cur = saved;
}

/* Freed entries are kept for the next GetOpenFile (one per C method call
 * on a socket): a few, per thread. */
static void
io_free_entry(struct capi_io *e)
{
    struct capi_thread *t = capi_own();
    if (t->io_nspare < CAPI_IO_SPARE)
        t->io_spare[t->io_nspare++] = e;
    else
        free(e);
}

static struct capi_io *
io_find(VALUE obj)
{
    for (struct capi_io *e = capi_ios; e; e = e->next)
        if (e->obj == obj)
            return e;
    return NULL;
}

static struct capi_io *
io_entry(VALUE obj)
{
    struct capi_io *e = io_find(obj);
    if (e)
        return e;
    if (!HAVE_API(io_update))
        rb_raise(rb_eNotImpError, "rb_io_t needs a newer monoruby");
    MrIoState st;
    if (api->io_state(ctx(), M(obj), &st) != 0)
        capi_unwind();
    struct capi_thread *t = capi_own();
    if (t->io_nspare > 0) {
        e = t->io_spare[--t->io_nspare];
        memset(e, 0, sizeof(*e));
    } else if (!(e = calloc(1, sizeof(*e)))) {
        rb_memerror();
    }
    e->obj = obj;
    e->owner = frame()->owner;
    e->fptr.self = obj;
    e->fptr.pathv = Qnil;
    e->fptr.timeout = Qnil;
    e->fptr.encs.ecopts = Qnil;
    e->fptr.writeconv_asciicompat = Qnil;
    e->fptr.writeconv_pre_ecopts = Qnil;
    e->fptr.write_lock = Qnil;
    e->fptr.pid = 0;
    io_fill(e, &st);
    e->next = t->ios;
    t->ios = e;
    return e;
}

rb_io_t *
rb_io_get_fptr(VALUE io)
{
    return &io_entry(io)->fptr;
}

struct RFile *
rb_monoruby_rfile(VALUE io)
{
    /* Only `->fptr` is meant to be read; the struct lives with the
     * entry, which lives as long as the frame. */
    struct capi_io *e = io_entry(io);
    struct RFile *rfile = &capi_own()->rfile;
    rfile->basic.flags = T_FILE;
    rfile->basic.klass = rb_obj_class(io);
    rfile->fptr = &e->fptr;
    return rfile;
}

rb_io_t *
rb_io_make_open_file(VALUE obj)
{
    struct capi_io *e = io_entry(obj);
    if (e->fptr.fd >= 0) {
        /* CRuby closes what the object had open first. */
        rb_io_close(obj);
        io_sync_in(e);
    }
    e->fptr.mode = 0;
    e->mode0 = 0;
    e->fptr.rbuf.len = e->rlen0 = 0;
    /* MakeOpenFile is what gives the object its fptr. */
    e->uninit = 0;
    return &e->fptr;
}

void
rb_io_check_initialized(rb_io_t *fptr)
{
    /* Every fptr handed out is the one inside its capi_io. */
    if (!fptr
        || (fptr->fd < 0
            && ((struct capi_io *)((char *)fptr - offsetof(struct capi_io, fptr)))->uninit))
        rb_raise(rb_eIOError, "uninitialized stream");
}

void
rb_io_check_closed(rb_io_t *fptr)
{
    rb_io_check_initialized(fptr);
    if (fptr->fd < 0)
        rb_raise(rb_eIOError, "closed stream");
}

void
rb_io_check_readable(rb_io_t *fptr)
{
    rb_io_check_closed(fptr);
    if (!(fptr->mode & FMODE_READABLE))
        rb_raise(rb_eIOError, "not opened for reading");
    /* What is still buffered for the peer goes out ahead of the read, as
     * in CRuby. A stream that has read ahead has nothing to write, and a
     * flush would give those bytes back. */
    if (fptr->tied_io_for_writing)
        rb_io_flush(fptr->tied_io_for_writing);
    else if ((fptr->mode & (FMODE_WRITABLE | FMODE_SYNC)) == FMODE_WRITABLE && fptr->rbuf.len == 0)
        rb_io_flush(fptr->self);
}

void
rb_io_check_char_readable(rb_io_t *fptr)
{
    rb_io_check_readable(fptr);
}

void
rb_io_check_byte_readable(rb_io_t *fptr)
{
    rb_io_check_readable(fptr);
}

void
rb_io_check_writable(rb_io_t *fptr)
{
    rb_io_check_closed(fptr);
    if (!(fptr->mode & FMODE_WRITABLE))
        rb_raise(rb_eIOError, "not opened for writing");
}

void
rb_io_synchronized(rb_io_t *fptr)
{
    fptr->mode |= FMODE_SYNC;
}

void
rb_io_set_nonblock(rb_io_t *fptr)
{
    int flags = fcntl(fptr->fd, F_GETFL);
    if (flags == -1)
        rb_sys_fail("fcntl(F_GETFL)");
    if ((flags & O_NONBLOCK) == 0 && fcntl(fptr->fd, F_SETFL, flags | O_NONBLOCK) == -1)
        rb_sys_fail("fcntl(F_SETFL)");
}

int
rb_io_read_pending(rb_io_t *fptr)
{
    return fptr->rbuf.len > 0;
}

void
rb_io_read_check(rb_io_t *fptr)
{
    if (!rb_io_read_pending(fptr))
        rb_thread_wait_fd(fptr->fd);
}

int
rb_io_descriptor(VALUE io)
{
    rb_io_t *fptr;
    GetOpenFile(rb_io_get_io(io), fptr);
    return fptr->fd;
}

int
rb_io_mode(VALUE io)
{
    rb_io_t *fptr;
    GetOpenFile(rb_io_get_io(io), fptr);
    int mode = fptr->mode;
    /* The interpreter does not keep the open flags; append mode is the
     * descriptor's own (FMODE_CREATE / FMODE_TRUNC are not known). */
    int fl = fcntl(fptr->fd, F_GETFL);
    if (fl != -1 && (fl & O_APPEND))
        mode |= FMODE_APPEND;
    return mode;
}

VALUE
rb_io_get_write_io(VALUE io)
{
    MrValue w = api->io_write_io(ctx(), M(io));
    if (w == MR_UNDEF)
        capi_unwind();
    return R(w);
}

VALUE
rb_io_ascii8bit_binmode(VALUE io)
{
    BCALL(rb_cIO, "binmode", io, 0);
    return io;
}

VALUE
rb_io_fdopen(int fd, int flags, const char *path)
{
    (void)path;
    return BCALLS("new", rb_cIO, 2, INT2FIX(fd), INT2FIX(flags));
}

/* io.c's: a fiber scheduler answers for itself (nil, false or the
 * events); otherwise the wait on the descriptor (what the stream has
 * read ahead does not count), bounded by the IO's own timeout when the
 * caller gives none, and false once that runs out. */
VALUE
rb_io_wait(VALUE io, VALUE events, VALUE timeout)
{
    VALUE scheduler = rb_fiber_scheduler_current();
    /* The scheduler's io_wait, with the wait entered in what IO#close
     * interrupts. */
    if (!NIL_P(scheduler))
        return BCALLS("__scheduler_wait", rb_cIO, 3, io, events, timeout);
    return BCALLS("__wait", rb_cIO, 3, io, events, timeout);
}

VALUE
rb_io_maybe_wait(int error, VALUE io, VALUE events, VALUE timeout)
{
    /* io.c's: the descriptor may have been closed while the GVL was
     * released. */
    rb_io_check_closed(rb_io_get_fptr(io));
    switch (error) {
    case EINTR:
#ifdef ERESTART
    case ERESTART:
#endif
        rb_thread_check_ints();
        return events;
    case EAGAIN:
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
    case EWOULDBLOCK:
#endif
        return rb_io_wait(io, events, timeout);
    default:
        /* No event is ready. */
        return Qnil;
    }
}

int
rb_io_maybe_wait_readable(int error, VALUE io, VALUE timeout)
{
    VALUE r = rb_io_maybe_wait(error, io, INT2FIX(RUBY_IO_READABLE), timeout);
    if (RTEST(r))
        return NUM2INT(r);
    if (r == Qfalse)
        rb_raise(rb_eIOTimeoutError, "Timed out waiting for IO to become readable!");
    return 0;
}

int
rb_io_maybe_wait_writable(int error, VALUE io, VALUE timeout)
{
    VALUE r = rb_io_maybe_wait(error, io, INT2FIX(RUBY_IO_WRITABLE), timeout);
    if (RTEST(r))
        return NUM2INT(r);
    if (r == Qfalse)
        rb_raise(rb_eIOTimeoutError, "Timed out waiting for IO to become writable!");
    return 0;
}

/* thread.c's rb_thread_wait_for_single_fd: poll(2) on Linux and select(2)
 * elsewhere, which differ in what a hangup or an error counts as (macOS's
 * poll(2) also reports POLLPRI for any data in a pipe). With poll(2) the
 * answer is not cut down to `events`. */
#ifdef __linux__
#include <poll.h>

struct poll_call {
    struct pollfd pfd;
    int timeout_ms;
    int result;
    int err;
};

static void *
poll_nogvl(void *arg)
{
    struct poll_call *c = arg;
    c->result = poll(&c->pfd, 1, c->timeout_ms);
    c->err = errno;
    return NULL;
}

/* poll(2) on one descriptor with the interpreter released; EINTR is an
 * interrupt (delivered on the way back) or a retry. */
static int
poll_fd(int fd, short events, int timeout_ms)
{
    struct poll_call c;
    for (;;) {
        c.pfd.fd = fd;
        c.pfd.events = events;
        c.pfd.revents = 0;
        c.timeout_ms = timeout_ms;
        rb_thread_call_without_gvl(poll_nogvl, &c, RUBY_UBF_IO, NULL);
        if (c.result >= 0 || c.err != EINTR)
            break;
        rb_thread_check_ints();
    }
    if (c.result < 0) {
        errno = c.err;
        return -1;
    }
    return c.result == 0 ? 0 : c.pfd.revents;
}

int
rb_wait_for_single_fd(int fd, int events, struct timeval *tv)
{
    int ms = tv ? (int)(tv->tv_sec * 1000 + (tv->tv_usec + 999) / 1000) : -1;
    int r = poll_fd(fd, (short)events, ms);
    if (r <= 0)
        return r;
    if (r & POLLNVAL) {
        errno = EBADF;
        return -1;
    }
    int out = 0;
    if (r & (POLLRDNORM | POLLRDBAND | POLLIN | POLLHUP | POLLERR))
        out |= RB_WAITFD_IN;
    if (r & (POLLWRBAND | POLLWRNORM | POLLOUT | POLLERR))
        out |= RB_WAITFD_OUT;
    if (r & POLLPRI)
        out |= RB_WAITFD_PRI;
    return out;
}
#else
int
rb_wait_for_single_fd(int fd, int events, struct timeval *tv)
{
    rb_fdset_t sets[3];
    static const int bits[3] = { RB_WAITFD_IN, RB_WAITFD_OUT, RB_WAITFD_PRI };
    for (int i = 0; i < 3; i++) {
        rb_fd_init(&sets[i]);
        if (events & bits[i])
            rb_fd_set(fd, &sets[i]);
    }
    int out = rb_thread_fd_select(fd + 1, &sets[0], &sets[1], &sets[2], tv);
    int err = errno;
    if (out > 0) {
        out = 0;
        for (int i = 0; i < 3; i++)
            if (rb_fd_isset(fd, &sets[i]))
                out |= bits[i];
    }
    for (int i = 0; i < 3; i++)
        rb_fd_term(&sets[i]);
    errno = err;
    return out;
}
#endif

int
rb_thread_wait_fd(int fd)
{
    return rb_wait_for_single_fd(fd, RB_WAITFD_IN, NULL);
}

int
rb_thread_fd_writable(int fd)
{
    return rb_wait_for_single_fd(fd, RB_WAITFD_OUT, NULL);
}

int
rb_io_wait_readable(int fd)
{
    rb_thread_check_ints();
    switch (errno) {
    case EINTR:
#ifdef ERESTART
    case ERESTART:
#endif
        return 1;
    case EAGAIN:
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
    case EWOULDBLOCK:
#endif
        rb_thread_wait_fd(fd);
        return 1;
    default:
        return 0;
    }
}

int
rb_io_wait_writable(int fd)
{
    rb_thread_check_ints();
    switch (errno) {
    case EINTR:
#ifdef ERESTART
    case ERESTART:
#endif
        return 1;
    case EAGAIN:
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
    case EWOULDBLOCK:
#endif
        rb_thread_fd_writable(fd);
        return 1;
    default:
        return 0;
    }
}

struct io_blocking_call {
    VALUE (*func)(void *);
    void *arg;
    VALUE result;
    int err;
};

static void *
io_blocking_trampoline(void *p)
{
    struct io_blocking_call *c = p;
    c->result = c->func(c->arg);
    c->err = errno;
    return NULL;
}

/* On a non-blocking descriptor (every socket the extension makes) the
 * call returns at once, EAGAIN sending the caller to rb_io_wait, so it
 * runs with the interpreter held: that saves the release and re-acquire
 * on every recv / send, and `func` may read a String (RSTRING_PTR, an
 * ABI call here) as CRuby lets it. A blocking descriptor's call runs
 * released. The caller reads errno after a failed syscall in `func`, so
 * it is carried across re-entering the interpreter. */
VALUE
rb_io_blocking_region(rb_io_t *fptr, VALUE (*func)(void *), void *arg)
{
    int fl = fptr ? fcntl(fptr->fd, F_GETFL) : -1;
    if (fl != -1 && (fl & O_NONBLOCK))
        return func(arg);
    struct io_blocking_call c = {func, arg, 0, 0};
    rb_thread_call_without_gvl(io_blocking_trampoline, &c, RUBY_UBF_IO, NULL);
    errno = c.err;
    return c.result;
}

static int64_t
check_ints_noop(void *arg)
{
    (void)arg;
    return 0;
}

/* Leaving and re-entering the interpreter is where it delivers what is
 * pending for the thread (Thread#raise / #kill, a trapped signal). */
void
rb_thread_check_ints(void)
{
    struct capi_frame *saved = frame();
    int64_t out;
    int e = errno;
    struct capi_thread *t = frame_leave(saved);
    int rc = api->call_blocking(saved->ctx, check_ints_noop, NULL, &out);
    frame_return(t, saved);
    errno = e;
    if (rc != 0)
        capi_unwind();
}

void *
rb_thread_prevent_fork(void *(*func)(void *), void *arg)
{
    return func(arg);
}

/* CRuby 4.0.9's raddrinfo.c runs getaddrinfo on a *joinable* pthread and
 * has the thread announce its exit so the VM can join it before a fork.
 * monoruby does not track those threads (the layer's prevent_fork above
 * is a plain call), so there is nothing to register. */
void
rb_thread_register_exiting(void)
{
}

/* ---- rb_fdset_t ------------------------------------------------------ */

/* The bytes of a set that holds descriptors `0 .. count - 1`: CRuby's
 * `howmany(count, NFDBITS)` words, never less than a plain fd_set. A set's
 * buffer always holds at least `fdset_bytes(fds->maxfd)` bytes, so this is
 * what rb_fd_zero clears and rb_thread_fd_select copies. (It once took a
 * count but rounded as for an index, one word more than `fdset_resize`
 * had allocated whenever `maxfd` was a multiple of 64: past FD_SETSIZE,
 * those calls wrote 8 bytes beyond the buffer, #2376.) */
static size_t
fdset_bytes(int count)
{
    size_t words = ((size_t)(count < 0 ? 0 : count) + NFDBITS - 1) / NFDBITS;
    size_t n = words * sizeof(fd_mask);
    return n < sizeof(fd_set) ? sizeof(fd_set) : n;
}

void
rb_fd_init(rb_fdset_t *fds)
{
    fds->maxfd = 0;
    fds->fdset = calloc(1, sizeof(fd_set));
    if (!fds->fdset)
        rb_memerror();
}

void
rb_fd_term(rb_fdset_t *fds)
{
    free(fds->fdset);
    fds->fdset = NULL;
    fds->maxfd = 0;
}

void
rb_fd_zero(rb_fdset_t *fds)
{
    if (fds->fdset)
        memset(fds->fdset, 0, fdset_bytes(fds->maxfd));
}

/* Make room for descriptor `n` (an index, so `n + 1` descriptors). */
static void
fdset_resize(int n, rb_fdset_t *fds)
{
    size_t m = fdset_bytes(n + 1);
    size_t o = fdset_bytes(fds->maxfd);
    if (m > o) {
        fd_set *p = realloc(fds->fdset, m);
        if (!p)
            rb_memerror();
        memset((char *)p + o, 0, m - o);
        fds->fdset = p;
    }
    if (n >= fds->maxfd)
        fds->maxfd = n + 1;
}

void
rb_fd_set(int fd, rb_fdset_t *fds)
{
    fdset_resize(fd, fds);
    ((fd_mask *)fds->fdset)[fd / NFDBITS] |= (fd_mask)1 << (fd % NFDBITS);
}

void
rb_fd_clr(int fd, rb_fdset_t *fds)
{
    if (fd < fds->maxfd)
        ((fd_mask *)fds->fdset)[fd / NFDBITS] &= ~((fd_mask)1 << (fd % NFDBITS));
}

int
rb_fd_isset(int fd, const rb_fdset_t *fds)
{
    if (fd < 0 || fd >= fds->maxfd)
        return 0;
    return (((const fd_mask *)fds->fdset)[fd / NFDBITS] >> (fd % NFDBITS)) & 1;
}

void
rb_fd_copy(rb_fdset_t *dst, const fd_set *src, int max)
{
    size_t n = fdset_bytes(max);
    fd_set *p = realloc(dst->fdset, n);
    if (!p)
        rb_memerror();
    memset(p, 0, n);
    memcpy(p, src, n < sizeof(fd_set) ? n : sizeof(fd_set));
    dst->fdset = p;
    dst->maxfd = max;
}

void
rb_fd_dup(rb_fdset_t *dst, const rb_fdset_t *src)
{
    size_t n = fdset_bytes(src->maxfd);
    fd_set *p = realloc(dst->fdset, n);
    if (!p)
        rb_memerror();
    memcpy(p, src->fdset, n);
    dst->fdset = p;
    dst->maxfd = src->maxfd;
}

struct select_call {
    int n;
    fd_set *r, *w, *e;
    struct timeval *tv;
    int result;
    int err;
};

static void *
select_nogvl(void *arg)
{
    struct select_call *c = arg;
    c->result = select(c->n, c->r, c->w, c->e, c->tv);
    c->err = errno;
    return NULL;
}

int
rb_thread_fd_select(int max, rb_fdset_t *read, rb_fdset_t *write, rb_fdset_t *except, struct timeval *timeout)
{
    if (read)
        fdset_resize(max - 1, read);
    if (write)
        fdset_resize(max - 1, write);
    if (except)
        fdset_resize(max - 1, except);
    size_t n = fdset_bytes(max);
    fd_set *r0 = NULL, *w0 = NULL, *e0 = NULL;
    if (read && (r0 = malloc(n)))
        memcpy(r0, read->fdset, n);
    if (write && (w0 = malloc(n)))
        memcpy(w0, write->fdset, n);
    if (except && (e0 = malloc(n)))
        memcpy(e0, except->fdset, n);
    struct timeval tv, *tvp = NULL;
    if (timeout) {
        tv = *timeout;
        tvp = &tv;
    }
    struct select_call c;
    for (;;) {
        c.n = max;
        c.r = read ? read->fdset : NULL;
        c.w = write ? write->fdset : NULL;
        c.e = except ? except->fdset : NULL;
        c.tv = tvp;
        rb_thread_call_without_gvl(select_nogvl, &c, RUBY_UBF_IO, NULL);
        if (c.result >= 0 || c.err != EINTR)
            break;
        /* Linux leaves the time left in tv; elsewhere it is a retry with
         * the whole timeout, as a spurious wakeup would be. */
        if (r0)
            memcpy(read->fdset, r0, n);
        if (w0)
            memcpy(write->fdset, w0, n);
        if (e0)
            memcpy(except->fdset, e0, n);
        free(r0); free(w0); free(e0);
        r0 = w0 = e0 = NULL;
        rb_thread_check_ints();
        if (read && (r0 = malloc(n)))
            memcpy(r0, read->fdset, n);
        if (write && (w0 = malloc(n)))
            memcpy(w0, write->fdset, n);
        if (except && (e0 = malloc(n)))
            memcpy(e0, except->fdset, n);
    }
    free(r0); free(w0); free(e0);
    if (c.result < 0)
        errno = c.err;
    return c.result;
}

/* ---- descriptors and errors io.c / internal headers give ext/socket -- */

void
rb_update_max_fd(int fd)
{
    (void)fd;
}

void
rb_maygvl_fd_fix_cloexec(int fd)
{
    if (fd <= 2)
        return;
    int flags = fcntl(fd, F_GETFD);
    if (flags != -1 && !(flags & FD_CLOEXEC))
        fcntl(fd, F_SETFD, flags | FD_CLOEXEC);
}

void
rb_fd_fix_cloexec(int fd)
{
    rb_maygvl_fd_fix_cloexec(fd);
}

int
rb_reserved_fd_p(int fd)
{
    (void)fd;
    return 0;
}

/* Out of descriptors or memory: collect, which may close some. */
int
rb_gc_for_fd(int err)
{
    if (err == EMFILE || err == ENFILE || err == ENOMEM) {
        rb_gc();
        return 1;
    }
    return 0;
}

void
rb_syserr_fail_path(int err, VALUE path)
{
    if (NIL_P(path))
        rb_syserr_fail(err, NULL);
    rb_syserr_fail_str(err, path);
}

void
rb_readwrite_syserr_fail(enum rb_io_wait_readwrite waiting, int n, const char *mesg)
{
    const char *name = NULL;
    if (n == EAGAIN || n == EWOULDBLOCK)
        name = waiting == RB_IO_WAIT_READABLE ? "EAGAINWaitReadable" : "EAGAINWaitWritable";
    else if (n == EINPROGRESS)
        name = waiting == RB_IO_WAIT_READABLE ? "EINPROGRESSWaitReadable" : "EINPROGRESSWaitWritable";
    if (name && rb_const_defined(rb_cIO, rb_intern(name))) {
        VALUE klass = rb_const_get(rb_cIO, rb_intern(name));
        VALUE m = mesg ? rb_str_new_cstr(mesg) : Qnil;
        rb_exc_raise(rb_class_new_instance(1, &m, klass));
    }
    rb_syserr_fail(n, mesg);
}

void
rb_readwrite_sys_fail(enum rb_io_wait_readwrite waiting, const char *mesg)
{
    rb_readwrite_syserr_fail(waiting, errno, mesg);
}

VALUE
rb_str_tmp_frozen_acquire(VALUE str)
{
    return rb_str_new_frozen(str);
}

void
rb_str_tmp_frozen_release(VALUE orig, VALUE tmp)
{
    (void)orig;
    (void)tmp;
}

/* CRuby 4.1's two functions for a String handed to a call that runs
 * without the GVL. What they guard against there is a buffer embedded in
 * a heap slot, which the compactor may protect or move; the collector here
 * does neither, so a frozen String is enough. */
VALUE
rb_str_no_gvl_safe_acquire(VALUE orig)
{
    return rb_str_new_frozen(orig);
}

void
rb_str_no_gvl_safe_release(VALUE orig, VALUE tmp)
{
    (void)orig;
    (void)tmp;
}

/* internal/string.h: moves an embedded buffer out of its heap slot. */
void
rb_str_make_heap(VALUE str)
{
    (void)str;
}

/* ---- the fiber scheduler -------------------------------------------- */

VALUE
rb_fiber_scheduler_get(void)
{
    VALUE fiber = rb_const_get(rb_cObject, rb_intern("Fiber"));
    return BCALLS("scheduler", fiber, 0);
}

VALUE
rb_fiber_scheduler_current(void)
{
    VALUE s = rb_fiber_scheduler_get();
    if (NIL_P(s))
        return Qnil;
    VALUE fiber = rb_const_get(rb_cObject, rb_intern("Fiber"));
    if (RTEST(BCALLS("blocking?", fiber, 0)))
        return Qnil;
    return s;
}

VALUE
rb_fiber_scheduler_address_resolve(VALUE scheduler, VALUE hostname)
{
    return rb_check_funcall(scheduler, rb_intern("address_resolve"), 1, &hostname);
}

VALUE
rb_fiber_scheduler_io_wait(VALUE scheduler, VALUE io, VALUE events, VALUE timeout)
{
    return rb_funcall(scheduler, rb_intern("io_wait"), 3, io, events, timeout);
}

VALUE
rb_fiber_scheduler_kernel_sleep(VALUE scheduler, VALUE duration)
{
    return rb_funcall(scheduler, rb_intern("kernel_sleep"), 1, duration);
}

/* ------------------------------------------------------------------ */
/* What CRuby's ext/openssl needs besides the above.                   */

void
rb_attr(VALUE klass, ID id, int need_reader, int need_writer, int honour_visibility)
{
    /* Called from an Init function, where CRuby's visibility in scope is
       public: both spellings define public accessors (rb_define_attr). */
    (void)honour_visibility;
    rb_define_attr(klass, rb_id2name(id), need_reader, need_writer);
}

VALUE
rb_str_drop_bytes(VALUE str, long len)
{
    BCALL(rb_cString, "bytesplice", str, 3, LONG2NUM(0), LONG2NUM(len), rb_str_new(NULL, 0));
    return str;
}

VALUE *
rb_ruby_verbose_ptr(void)
{
    VALUE v = rb_gv_get("$VERBOSE");
    struct capi_thread *t = capi_own();
    t->verbose = v;
    return &t->verbose;
}

VALUE *
rb_ruby_debug_ptr(void)
{
    VALUE v = rb_gv_get("$DEBUG");
    struct capi_thread *t = capi_own();
    t->debug = v;
    return &t->debug;
}

/* ---------------------------------------------------------------------
 * ruby/vm.h
 * --------------------------------------------------------------------- */

/* CRuby runs these when the VM is destructed, after the at_exit handlers;
   here, when the process exits (libc atexit, which runs after monoruby's
   exit sequence), last registered first. They get no VM: a NULL handle. */
static void (*vm_at_exit_fns[32])(ruby_vm_t *);
static int vm_at_exit_len;

static void
run_vm_at_exit(void)
{
    while (vm_at_exit_len > 0)
        vm_at_exit_fns[--vm_at_exit_len](NULL);
}

void
ruby_vm_at_exit(void (*func)(ruby_vm_t *))
{
    if (vm_at_exit_len == (int)(sizeof(vm_at_exit_fns) / sizeof(vm_at_exit_fns[0])))
        return;
    if (vm_at_exit_len == 0)
        atexit(run_vm_at_exit);
    vm_at_exit_fns[vm_at_exit_len++] = func;
}

/* ---------------------------------------------------------------------
 * Reflection: the C sides of Module / Class / Object methods. CRuby's
 * read the class tables directly; here each is the Ruby method it
 * implements, so they agree with Ruby by construction.
 * --------------------------------------------------------------------- */

VALUE
rb_define_class_id(ID id, VALUE super)
{
    /* CRuby: an anonymous subclass, neither named nor assigned to a
       constant, and `inherited` is not called (the caller does it). */
    (void)id;
    return rb_class_new(super ? super : rb_cObject);
}

VALUE
rb_define_class_id_under(VALUE outer, ID id, VALUE super)
{
    return rb_define_class_under(outer, rb_id2name(id), super);
}

VALUE
rb_define_module_id(ID id)
{
    (void)id;
    return rb_module_new();
}

VALUE
rb_define_module_id_under(VALUE outer, ID id)
{
    return rb_define_module_under(outer, rb_id2name(id));
}

/* CRuby answers the raw super pointer: 0 (false) above BasicObject. */
VALUE
rb_class_get_superclass(VALUE klass)
{
    if (TYPE(klass) == T_MODULE)
        return Qfalse;
    VALUE super = rb_class_superclass(klass);
    return NIL_P(super) ? Qfalse : super;
}

VALUE
rb_class_attached_object(VALUE klass)
{
    return BCALL(rb_cClass, "attached_object", klass, 0);
}

VALUE
rb_class_subclasses(VALUE klass)
{
    return BCALL(rb_cClass, "subclasses", klass, 0);
}

/* The permanent name, or nil for an anonymous class or module. */
VALUE
rb_class_path_cached(VALUE mod)
{
    return rb_mod_name(mod);
}

VALUE
rb_class_instance_methods(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLV(rb_cModule, "instance_methods", mod, argc, argv);
}

VALUE
rb_class_public_instance_methods(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLV(rb_cModule, "public_instance_methods", mod, argc, argv);
}

VALUE
rb_class_protected_instance_methods(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLV(rb_cModule, "protected_instance_methods", mod, argc, argv);
}

VALUE
rb_class_private_instance_methods(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLV(rb_cModule, "private_instance_methods", mod, argc, argv);
}

VALUE
rb_obj_singleton_methods(int argc, const VALUE *argv, VALUE obj)
{
    return BCALLV(rb_cObject, "singleton_methods", obj, argc, argv);
}

VALUE
rb_mod_ancestors(VALUE mod)
{
    return BCALL(rb_cModule, "ancestors", mod, 0);
}

VALUE
rb_mod_include_p(VALUE child, VALUE parent)
{
    return BCALL(rb_cModule, "include?", child, 1, parent);
}

VALUE
rb_mod_included_modules(VALUE mod)
{
    return BCALL(rb_cModule, "included_modules", mod, 0);
}

VALUE
rb_mod_constants(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLV(rb_cModule, "constants", mod, argc, argv);
}

VALUE
rb_mod_class_variables(int argc, const VALUE *argv, VALUE mod)
{
    return BCALLV(rb_cModule, "class_variables", mod, argc, argv);
}

VALUE
rb_mod_remove_const(VALUE space, VALUE name)
{
    return BCALL(rb_cModule, "remove_const", space, 1, name);
}

VALUE
rb_const_remove(VALUE space, ID name)
{
    if (!rb_is_const_id(name)) {
        rb_check_frozen(space);
        MrValue v = api->const_remove(ctx(), M(space), rb_id2name(name));
        if (v == MR_UNDEF)
            rb_name_error(name, "constant %" PRIsVALUE "::%" PRIsVALUE " not defined", rb_class_name(space),
                          ID2SYM(name));
        return root(R(v));
    }
    return rb_mod_remove_const(space, ID2SYM(name));
}

VALUE
rb_mod_remove_cvar(VALUE mod, VALUE name)
{
    return BCALL(rb_cModule, "remove_class_variable", mod, 1, name);
}

/* CRuby's rb_const_get_from / rb_const_defined_from: `space` and its
 * ancestors, but not Object (nor what Object includes) unless `space`
 * is Object itself; a miss calls `const_missing`. */
static VALUE
const_owner_from(VALUE space, ID name)
{
    VALUE sym = ID2SYM(name);
    VALUE ancestors = rb_mod_ancestors(space);
    long n = RARRAY_LEN(ancestors);
    for (long i = 0; i < n; i++) {
        VALUE mod = rb_ary_entry(ancestors, i);
        if (mod == rb_cObject && space != rb_cObject)
            break;
        if (RTEST(BCALL(rb_cModule, "const_defined?", mod, 2, sym, Qfalse)))
            return mod;
    }
    return Qundef;
}

VALUE
rb_const_get_from(VALUE space, ID name)
{
    if (!rb_is_const_id(name))
        return hidden_const_get(space, name, 1, 1);
    VALUE owner = const_owner_from(space, name);
    if (owner == Qundef)
        return rb_funcall(space, rb_intern("const_missing"), 1, ID2SYM(name));
    return BCALL(rb_cModule, "const_get", owner, 2, ID2SYM(name), Qfalse);
}

int
rb_const_defined_from(VALUE space, ID name)
{
    if (!rb_is_const_id(name))
        return hidden_const(space, name, 1, 1) != Qundef;
    return const_owner_from(space, name) != Qundef;
}

VALUE
rb_obj_remove_instance_variable(VALUE obj, VALUE name)
{
    return BCALL(rb_cObject, "remove_instance_variable", obj, 1, name);
}

/* CRuby frees the ivar table of an object that keeps its instance
 * variables outside itself (a String, an Array, ...): every instance
 * variable is gone. */
void
rb_free_generic_ivar(VALUE obj)
{
    VALUE names = rb_obj_instance_variables(obj);
    long n = RARRAY_LEN(names);
    for (long i = 0; i < n; i++)
        rb_obj_remove_instance_variable(obj, rb_ary_entry(names, i));
}

st_index_t
rb_ivar_count(VALUE obj)
{
    return (st_index_t)RARRAY_LEN(rb_obj_instance_variables(obj));
}

/* Whether *klass* lists *sym* among the instance methods *list* names
 * ("public_instance_methods", …). */
static int
method_listed(VALUE klass, const char *list, VALUE sym)
{
    return RTEST(rb_ary_includes(builtin_call(rb_cModule, rb_intern(list), klass, 0), sym));
}

/* CRuby's vm_method.c: `ex` & 1 (BOUND_PRIVATE) leaves private methods
 * out, and with `ex` & 2 (BOUND_RESPONDS) protected ones too. A function
 * the platform lacks (rb_f_notimplement) is not bound, except that under
 * BOUND_RESPONDS the answer for one that passed the visibility test is 2,
 * which is how CRuby's respond_to? tells it from a method that is
 * missing. */
int
rb_method_boundp(VALUE klass, ID id, int ex)
{
    VALUE sym = ID2SYM(id);
    int pub = RTEST(BCALL(rb_cModule, "public_method_defined?", klass, 1, sym));
    int prot = !pub && RTEST(BCALL(rb_cModule, "protected_method_defined?", klass, 1, sym));
    int priv = !pub && !prot && RTEST(BCALL(rb_cModule, "private_method_defined?", klass, 1, sym));
    if (!pub && !prot && !priv) {
        /* Not defined for `method_defined?`, yet listed: not implemented.
         * Only BOUND_RESPONDS asks, so the lists are built for it alone. */
        if (!(ex & 2))
            return 0;
        if (method_listed(klass, "public_instance_methods", sym))
            return 2;
        if (ex & ~2)
            return 0;
        return (method_listed(klass, "protected_instance_methods", sym) ||
                method_listed(klass, "private_instance_methods", sym))
                   ? 2
                   : 0;
    }
    if (ex & ~2) {
        if (priv)
            return 0;
        if (prot && (ex & 2))
            return 0;
    }
    return 1;
}

VALUE
rb_obj_method(VALUE recv, VALUE mid)
{
    return BCALL(rb_cObject, "method", recv, 1, mid);
}

int
rb_obj_method_arity(VALUE obj, ID mid)
{
    return NUM2INT(BCALL(rb_cMethod, "arity", rb_obj_method(obj, ID2SYM(mid)), 0));
}

int
rb_mod_method_arity(VALUE mod, ID mid)
{
    VALUE m = BCALL(rb_cModule, "instance_method", mod, 1, ID2SYM(mid));
    return NUM2INT(BCALL(rb_cUnboundMethod, "arity", m, 0));
}

VALUE
rb_cvar_defined(VALUE klass, ID id)
{
    if (!rb_is_class_id(id)) {
        /* CRuby keeps class variables in the class's instance variable
         * table and looks the name up there, whatever it is. */
        if (!rb_is_instance_id(id))
            return Qfalse;
        VALUE ancestors = rb_mod_ancestors(klass);
        long n = RARRAY_LEN(ancestors);
        for (long i = 0; i < n; i++)
            if (RTEST(rb_ivar_defined(rb_ary_entry(ancestors, i), id)))
                return Qtrue;
        return Qfalse;
    }
    return RTEST(BCALL(rb_cModule, "class_variable_defined?", klass, 1, ID2SYM(id))) ? Qtrue
                                                                                        : Qfalse;
}

void
rb_define_class_variable(VALUE klass, const char *name, VALUE val)
{
    rb_cv_set(klass, name, val);
}

VALUE
rb_f_global_variables(void)
{
    return BCALLS("global_variables", rb_mKernel, 0);
}

/* ---------------------------------------------------------------------
 * rb_exec_recursive: CRuby's thread.c. The objects each method is
 * working on are kept per method name in a fiber-local Hash (Thread#[]
 * is fiber-local, as CRuby's ec-local storage is), so a call that comes
 * back to an object already in progress sees `recursive` set.
 * --------------------------------------------------------------------- */

struct exec_recursive_params {
    VALUE (*func)(VALUE, VALUE, int);
    VALUE list;
    VALUE obj;
    VALUE pairid;
    VALUE arg;
};

static VALUE
identity_hash_new(void)
{
    VALUE h = rb_hash_new();
    BCALL(rb_cHash, "compare_by_identity", h, 0);
    return h;
}

static VALUE
recursive_list(void)
{
    ID key = rb_intern("__recursive_key__");
    VALUE th = rb_thread_current();
    VALUE hash = rb_thread_local_aref(th, key);
    if (!RB_TYPE_P(hash, T_HASH)) {
        hash = rb_hash_new();
        rb_thread_local_aset(th, key, hash);
    }
    /* CRuby's rb_frame_last_func: the innermost C method, through the
       frames of C blocks (an `_outer` call runs its function in one). */
    ID mid = 0;
    for (const struct capi_frame *f = capi_cur; f && !mid; f = f->prev)
        if (last_func(f))
            mid = last_func(f)->mid;
    VALUE sym = ID2SYM(mid ? mid : key);
    VALUE list = rb_hash_lookup2(hash, sym, Qundef);
    if (list == Qundef || !RB_TYPE_P(list, T_HASH)) {
        list = identity_hash_new();
        rb_hash_aset(hash, sym, list);
    }
    return list;
}

static int
recursive_check(VALUE list, VALUE obj, VALUE paired)
{
    VALUE pair_list = rb_hash_lookup2(list, obj, Qundef);
    if (pair_list == Qundef)
        return 0;
    if (paired != Qundef) {
        if (!RB_TYPE_P(pair_list, T_HASH))
            return 0;
        if (rb_hash_lookup2(pair_list, paired, Qundef) == Qundef)
            return 0;
    }
    return 1;
}

static void
recursive_push(VALUE list, VALUE obj, VALUE paired)
{
    if (paired == Qundef) {
        rb_hash_aset(list, obj, Qtrue);
        return;
    }
    VALUE pair_list = rb_hash_lookup2(list, obj, Qundef);
    if (pair_list == Qundef || !RB_TYPE_P(pair_list, T_HASH)) {
        pair_list = identity_hash_new();
        rb_hash_aset(list, obj, pair_list);
    }
    rb_hash_aset(pair_list, paired, Qtrue);
}

static void
recursive_pop(VALUE list, VALUE obj, VALUE paired)
{
    if (paired != Qundef) {
        VALUE pair_list = rb_hash_lookup2(list, obj, Qundef);
        if (RB_TYPE_P(pair_list, T_HASH)) {
            rb_hash_delete(pair_list, paired);
            if (RHASH_SIZE(pair_list) > 0)
                return;
        }
    }
    rb_hash_delete(list, obj);
}

static VALUE
exec_recursive_body(VALUE data)
{
    struct exec_recursive_params *p = (struct exec_recursive_params *)data;
    return p->func(p->obj, p->arg, 0);
}

static VALUE
exec_recursive_pop(VALUE data)
{
    struct exec_recursive_params *p = (struct exec_recursive_params *)data;
    recursive_pop(p->list, p->obj, p->pairid);
    return Qnil;
}

/* The outermost call of an `_outer` family catches the inner call that
 * found recursion; `p` travels as an Integer, since a block's data is
 * marked as a VALUE. */
static VALUE
exec_recursive_outer_i(VALUE tag, VALUE data, int argc, const VALUE *argv, VALUE blockarg)
{
    (void)tag;
    (void)argc;
    (void)argv;
    (void)blockarg;
    VALUE p = (VALUE)(intptr_t)NUM2LONG(data);
    return rb_ensure(exec_recursive_body, p, exec_recursive_pop, p);
}

static VALUE
exec_recursive_catch(VALUE data)
{
    struct exec_recursive_params *p = (struct exec_recursive_params *)data;
    return rb_catch_obj(p->list, exec_recursive_outer_i, LONG2NUM((long)(intptr_t)p));
}

static VALUE
exec_recursive(VALUE (*func)(VALUE, VALUE, int), VALUE obj, VALUE pairid, VALUE arg, int outer)
{
    struct exec_recursive_params p;
    VALUE outer_key = ID2SYM(rb_intern("__recursive_key__"));
    p.func = func;
    p.list = recursive_list();
    p.obj = obj;
    p.pairid = pairid;
    p.arg = arg;
    int outermost = outer && !recursive_check(p.list, outer_key, Qundef);
    if (recursive_check(p.list, obj, pairid)) {
        if (outer && !outermost)
            rb_throw_obj(p.list, p.list);
        return func(obj, arg, 1);
    }
    recursive_push(p.list, obj, pairid);
    if (!outermost)
        return rb_ensure(exec_recursive_body, (VALUE)&p, exec_recursive_pop, (VALUE)&p);
    recursive_push(p.list, outer_key, Qundef);
    int state;
    VALUE result = rb_protect(exec_recursive_catch, (VALUE)&p, &state);
    recursive_pop(p.list, outer_key, Qundef);
    if (state)
        rb_jump_tag(state);
    if (result == p.list)
        result = func(obj, arg, 1);
    return result;
}

VALUE
rb_exec_recursive(VALUE (*func)(VALUE, VALUE, int), VALUE obj, VALUE arg)
{
    return exec_recursive(func, obj, Qundef, arg, 0);
}

VALUE
rb_exec_recursive_paired(VALUE (*func)(VALUE, VALUE, int), VALUE obj, VALUE paired_obj, VALUE arg)
{
    return exec_recursive(func, obj, paired_obj, arg, 0);
}

VALUE
rb_exec_recursive_outer(VALUE (*func)(VALUE, VALUE, int), VALUE obj, VALUE arg)
{
    return exec_recursive(func, obj, Qundef, arg, 1);
}

VALUE
rb_exec_recursive_paired_outer(VALUE (*func)(VALUE, VALUE, int), VALUE obj, VALUE paired_obj,
                               VALUE arg)
{
    return exec_recursive(func, obj, paired_obj, arg, 1);
}

/* ---------------------------------------------------------------------
 * Warnings, backtraces and end procs
 * --------------------------------------------------------------------- */

static VALUE
warning_category_sym(rb_warning_category_t category)
{
    switch (category) {
    case RB_WARN_CATEGORY_DEPRECATED:
        return ID2SYM(rb_intern("deprecated"));
    case RB_WARN_CATEGORY_EXPERIMENTAL:
        return ID2SYM(rb_intern("experimental"));
    case RB_WARN_CATEGORY_PERFORMANCE:
        return ID2SYM(rb_intern("performance"));
    case RB_WARN_CATEGORY_STRICT_UNUSED_BLOCK:
        return ID2SYM(rb_intern("strict_unused_block"));
    default:
        return Qnil;
    }
}

/* CRuby's error.c: nothing when `$VERBOSE` is nil (or not true, for the
 * `warning` form) or the category is disabled (`Warning[cat]`); the
 * NONE category always is. */
static int
category_enabled(rb_warning_category_t category)
{
    VALUE sym = warning_category_sym(category);
    if (NIL_P(sym))
        return 0;
    VALUE warning = rb_const_get(rb_cObject, rb_intern("Warning"));
    return RTEST(BCALLS("[]", warning, 1, sym));
}

/* `Warning.warn(message, category: cat)`, as CRuby's rb_warn_category. */
static void
vcategory_warn(rb_warning_category_t category, const char *fmt, va_list ap)
{
    VALUE args[2];
    args[0] = warning_string(NULL, fmt, ap);
    args[1] = rb_hash_new();
    rb_hash_aset(args[1], ID2SYM(rb_intern("category")), warning_category_sym(category));
    VALUE warning = rb_const_get(rb_cObject, rb_intern("Warning"));
    rb_funcallv_kw(warning, rb_intern("warn"), 2, args, RB_PASS_KEYWORDS);
}

void
rb_category_warn(rb_warning_category_t category, const char *fmt, ...)
{
    if (NIL_P(rb_gv_get("$VERBOSE")) || !category_enabled(category))
        return;
    va_list ap;
    va_start(ap, fmt);
    vcategory_warn(category, fmt, ap);
    va_end(ap);
}

void
rb_category_warning(rb_warning_category_t category, const char *fmt, ...)
{
    if (!RTEST(rb_gv_get("$VERBOSE")) || !category_enabled(category))
        return;
    va_list ap;
    va_start(ap, fmt);
    vcategory_warn(category, fmt, ap);
    va_end(ap);
}

/* `file:line: warning: ...`, at the location the caller names. */
static void
vcompile_warn(const char *file, int line, const char *fmt, va_list ap)
{
    VALUE f = file ? rb_str_new_cstr(file) : Qnil;
    write_warning_str(warn_vsprintf(NULL, f, line, fmt, ap));
}

void
rb_compile_warn(const char *file, int line, const char *fmt, ...)
{
    if (NIL_P(rb_gv_get("$VERBOSE")))
        return;
    va_list ap;
    va_start(ap, fmt);
    vcompile_warn(file, line, fmt, ap);
    va_end(ap);
}

void
rb_compile_warning(const char *file, int line, const char *fmt, ...)
{
    if (!RTEST(rb_gv_get("$VERBOSE")))
        return;
    va_list ap;
    va_start(ap, fmt);
    vcompile_warn(file, line, fmt, ap);
    va_end(ap);
}

/* `file:line: warning: <message>: <strerror(errno)>`, verbose mode
 * only; errno survives it (error.c's syserr_warning). */
void
rb_sys_warning(const char *fmt, ...)
{
    int err = errno;
    if (!RTEST(rb_gv_get("$VERBOSE")))
        return;
    va_list ap;
    va_start(ap, fmt);
    VALUE s = warning_string(NULL, fmt, ap);
    va_end(ap);
    rb_str_set_len(s, RSTRING_LEN(s) - 1);
    rb_str_catf(s, ": %s\n", strerror(err));
    write_warning_str(s);
    errno = err;
}

/* The Ruby-level backtrace of the running C method's caller, as
 * `caller(0)` sees it. */
VALUE
rb_make_backtrace(void)
{
    return BCALLS("caller", rb_mKernel, 1, INT2FIX(0));
}

void
rb_backtrace(void)
{
    VALUE bt = rb_make_backtrace();
    VALUE err = rb_gv_get("$stderr");
    long n = RARRAY_LEN(bt);
    for (long i = 0; i < n; i++)
        rb_io_write(err, rb_sprintf("\tfrom %" PRIsVALUE "\n", rb_ary_entry(bt, i)));
}

/* `at_exit` with a Proc that calls `func(arg)`; the function pointer
 * rides along as an Integer, `arg` as a marked VALUE. */
static VALUE
end_proc_call(VALUE yielded, VALUE data, int argc, const VALUE *argv, VALUE blockarg)
{
    (void)yielded;
    (void)argc;
    (void)argv;
    (void)blockarg;
    void (*func)(VALUE) = (void (*)(VALUE))(intptr_t)NUM2LONG(rb_ary_entry(data, 0));
    func(rb_ary_entry(data, 1));
    return Qnil;
}

void
rb_set_end_proc(void (*func)(VALUE arg), VALUE arg)
{
    VALUE data = rb_ary_new_from_args(2, LONG2NUM((long)(intptr_t)func), arg);
    VALUE proc = rb_proc_new(end_proc_call, data);
    BCALLK(rb_mKernel, "at_exit", rb_mKernel, 0, NULL, M(proc), 0);
}

/* ---------------------------------------------------------------------
 * Arithmetic sequences (CRuby's enumerator.c)
 * --------------------------------------------------------------------- */

int
rb_arithmetic_sequence_extract(VALUE obj, rb_arithmetic_sequence_components_t *component)
{
    static VALUE arith_seq;
    if (!arith_seq) {
        arith_seq = lookup_path("Enumerator::ArithmeticSequence");
        if (!RB_SPECIAL_CONST_P(arith_seq))
            api->gc_pin(ctx(), M(arith_seq));
    }
    if (!NIL_P(arith_seq) && RTEST(rb_obj_is_kind_of(obj, arith_seq))) {
        component->begin = BCALLC("begin", obj, 0);
        component->end = BCALLC("end", obj, 0);
        component->step = BCALLC("step", obj, 0);
        component->exclude_end = RTEST(BCALLC("exclude_end?", obj, 0));
        return 1;
    }
    if (rb_range_values(obj, &component->begin, &component->end, &component->exclude_end)) {
        component->step = INT2FIX(1);
        return 1;
    }
    return 0;
}

VALUE
rb_arithmetic_sequence_beg_len_step(VALUE obj, long *begp, long *lenp, long *stepp, long len,
                                    int err)
{
    rb_arithmetic_sequence_components_t aseq;
    if (!rb_arithmetic_sequence_extract(obj, &aseq))
        return Qfalse;
    long step = NIL_P(aseq.step) ? 1 : NUM2LONG(aseq.step);
    *stepp = step;
    if (step < 0) {
        if (aseq.exclude_end && !NIL_P(aseq.end)) {
            /* The exclusion applies before the range is reversed, and
               the previous beginning is not excluded. */
            aseq.end = LONG2NUM(NUM2LONG(aseq.end) + 1);
            aseq.exclude_end = 0;
        }
        VALUE tmp = aseq.begin;
        aseq.begin = aseq.end;
        aseq.end = tmp;
    }
    if (err == 0 && (step < -1 || step > 1)) {
        if (range_component_beg_len(aseq.begin, aseq.end, aseq.exclude_end, begp, lenp, len, 1) ==
            Qtrue) {
            if (*begp > len || *lenp > len)
                rb_raise(rb_eRangeError, "%+" PRIsVALUE " out of range", obj);
            return Qtrue;
        }
        return Qnil;
    }
    return range_component_beg_len(aseq.begin, aseq.end, aseq.exclude_end, begp, lenp, len, err);
}

/* ---------------------------------------------------------------------
 * Data types: the functions doc/c_api.md §3.27 adds (String, Array,
 * Hash, Set, Struct / Data, numbers, Symbols and IDs), each over the
 * Ruby method CRuby's own implementation amounts to.
 * --------------------------------------------------------------------- */

/* String */

static long
str_char_len(VALUE str)
{
    return NUM2LONG(rb_str_length(str));
}

static long
str_char_bytes(VALUE str, long beg, long len)
{
    VALUE sub = rb_str_substr(str, beg, len);
    return NIL_P(sub) ? 0 : RSTRING_LEN(sub);
}

char *
rb_str_subpos(VALUE str, long beg, long *lenp)
{
    long len = *lenp;
    if (len < 0 || beg == LONG_MIN)
        return NULL;
    long slen = str_char_len(str);
    if (beg < 0) {
        beg += slen;
        if (beg < 0)
            return NULL;
    }
    if (beg > slen)
        return NULL;
    if (len > slen - beg)
        len = slen - beg;
    long off = str_char_bytes(str, 0, beg);
    *lenp = str_char_bytes(str, beg, len);
    return RSTRING_PTR(str) + off;
}

long
rb_str_sublen(VALUE str, long pos)
{
    if (pos <= 0)
        return pos;
    if (pos > RSTRING_LEN(str))
        pos = RSTRING_LEN(str);
    VALUE head = rb_str_subseq(str, 0, pos);
    return str_char_len(head);
}

long
rb_str_offset(VALUE str, long pos)
{
    long slen = str_char_len(str);
    if (pos >= slen)
        return RSTRING_LEN(str);
    return pos <= 0 ? 0 : str_char_bytes(str, 0, pos);
}

void
rb_str_update(VALUE str, long beg, long len, VALUE val)
{
    if (len < 0)
        rb_raise(rb_eIndexError, "negative length %ld", len);
    StringValue(val);
    rb_enc_check(str, val);
    long slen = str_char_len(str);
    if (slen < beg || (beg < 0 && beg + slen < 0))
        rb_raise(rb_eIndexError, "index %ld out of string", beg);
    BCALL(rb_cString, "[]=", str, 3, LONG2NUM(beg), LONG2NUM(len), val);
}

VALUE
rb_str_export(VALUE str)
{
    return rb_str_export_to_enc(str, rb_default_external_encoding());
}

VALUE
rb_str_export_locale(VALUE str)
{
    return rb_str_export_to_enc(str, rb_locale_encoding());
}

VALUE
rb_str_encode_ospath(VALUE path)
{
    /* Only Windows converts (file.c). */
    return path;
}

void
rb_str_free(VALUE str)
{
    /* The collector owns a String's buffer. */
    (void)str;
}

int
rb_str_comparable(VALUE str1, VALUE str2)
{
    if (RSTRING_LEN(str1) == 0 || RSTRING_LEN(str2) == 0)
        return 1;
    rb_encoding *e1 = rb_enc_get(str1), *e2 = rb_enc_get(str2);
    if (e1 == e2)
        return 1;
    int a1 = rb_enc_str_coderange(str1) == ENC_CODERANGE_7BIT;
    int a2 = rb_enc_str_coderange(str2) == ENC_CODERANGE_7BIT;
    if (a1 && (a2 || rb_enc_asciicompat(e2)))
        return 1;
    if (a2 && rb_enc_asciicompat(e1))
        return 1;
    return 0;
}

int
rb_str_hash_cmp(VALUE str1, VALUE str2)
{
    return RSTRING_LEN(str1) != RSTRING_LEN(str2) || !rb_str_comparable(str1, str2) ||
           memcmp(RSTRING_PTR(str1), RSTRING_PTR(str2), (size_t)RSTRING_LEN(str1)) != 0;
}

VALUE
rb_str_ellipsize(VALUE str, long len)
{
    if (len < 0)
        rb_raise(rb_eIndexError, "negative length %ld", len);
    if (str_char_len(str) <= len)
        return str;
    VALUE dots = rb_str_new_cstr("...");
    rb_encoding *enc = rb_enc_get(str);
    if (len <= 3) {
        VALUE r = rb_str_new("...", len);
        if (rb_enc_asciicompat(enc))
            return rb_enc_associate(r, enc);
        return rb_str_encode(rb_enc_associate(r, rb_usascii_encoding()), rb_enc_from_encoding(enc), 0, Qnil);
    }
    VALUE r = rb_str_substr(str, 0, len - 3);
    if (!rb_enc_asciicompat(enc))
        dots = rb_str_encode(rb_enc_associate(dots, rb_usascii_encoding()), rb_enc_from_encoding(enc), 0, Qnil);
    return rb_str_plus(r, dots);
}

/* Qnil when there is nothing to replace (string.c's enc_str_scrub). */
VALUE
rb_str_scrub(VALUE str, VALUE repl)
{
    if (RTEST(BCALL(rb_cString, "valid_encoding?", str, 0)))
        return Qnil;
    if (NIL_P(repl))
        return BCALL(rb_cString, "scrub", str, 0);
    return BCALL(rb_cString, "scrub", str, 1, repl);
}

VALUE
rb_str_succ(VALUE orig)
{
    return BCALL(rb_cString, "succ", orig, 0);
}

VALUE
rb_usascii_str_new_static(const char *ptr, long len)
{
    return rb_usascii_str_new(ptr, len);
}

/* A frozen, deduplicated String: US-ASCII, or BINARY when the bytes
 * are not ASCII. */
VALUE
rb_interned_str(const char *ptr, long len)
{
    VALUE s = has_nonascii(ptr, len) ? rb_str_new(ptr, len) : rb_usascii_str_new(ptr, len);
    return BCALL(rb_cString, "-@", s, 0);
}

VALUE
rb_interned_str_cstr(const char *ptr)
{
    return rb_interned_str(ptr, (long)strlen(ptr));
}

void
rb_invalid_str(const char *str, const char *type)
{
    rb_raise(rb_eArgError, "invalid value for %s: %+" PRIsVALUE, type, rb_str_new_cstr(str));
}

/* pack.c's: up to six bytes, as Array#pack("U") writes. */
int
rb_uv_to_utf8(char buf[6], unsigned long uv)
{
    if (uv <= 0x7f) {
        buf[0] = (char)uv;
        return 1;
    }
    if (uv <= 0x7ff) {
        buf[0] = (char)(((uv >> 6) & 0xff) | 0xc0);
        buf[1] = (char)((uv & 0x3f) | 0x80);
        return 2;
    }
    if (uv <= 0xffff) {
        buf[0] = (char)(((uv >> 12) & 0xff) | 0xe0);
        buf[1] = (char)(((uv >> 6) & 0x3f) | 0x80);
        buf[2] = (char)((uv & 0x3f) | 0x80);
        return 3;
    }
    if (uv <= 0x1fffff) {
        buf[0] = (char)(((uv >> 18) & 0xff) | 0xf0);
        buf[1] = (char)(((uv >> 12) & 0x3f) | 0x80);
        buf[2] = (char)(((uv >> 6) & 0x3f) | 0x80);
        buf[3] = (char)((uv & 0x3f) | 0x80);
        return 4;
    }
    if (uv <= 0x3ffffff) {
        buf[0] = (char)(((uv >> 24) & 0xff) | 0xf8);
        buf[1] = (char)(((uv >> 18) & 0x3f) | 0x80);
        buf[2] = (char)(((uv >> 12) & 0x3f) | 0x80);
        buf[3] = (char)(((uv >> 6) & 0x3f) | 0x80);
        buf[4] = (char)((uv & 0x3f) | 0x80);
        return 5;
    }
    if (uv <= 0x7fffffff) {
        buf[0] = (char)(((uv >> 30) & 0xff) | 0xfc);
        buf[1] = (char)(((uv >> 24) & 0x3f) | 0x80);
        buf[2] = (char)(((uv >> 18) & 0x3f) | 0x80);
        buf[3] = (char)(((uv >> 12) & 0x3f) | 0x80);
        buf[4] = (char)(((uv >> 6) & 0x3f) | 0x80);
        buf[5] = (char)((uv & 0x3f) | 0x80);
        return 6;
    }
    rb_raise(rb_eRangeError, "pack(U): value out of range");
    UNREACHABLE_RETURN(0);
}

int
rb_memcicmp(const void *x, const void *y, long len)
{
    const unsigned char *p1 = x, *p2 = y;
    while (len-- > 0) {
        int c1 = *p1++, c2 = *p2++;
        if (c1 >= 'A' && c1 <= 'Z')
            c1 += 'a' - 'A';
        if (c2 >= 'A' && c2 <= 'Z')
            c2 += 'a' - 'A';
        if (c1 != c2)
            return c1 - c2;
    }
    return 0;
}

/* Array */

void
rb_mem_clear(VALUE *mem, long size)
{
    while (size-- > 0)
        *mem++ = Qnil;
}

void
rb_ary_modify(VALUE ary)
{
    rb_check_frozen(ary);
}

void
rb_ary_free(VALUE ary)
{
    (void)ary;
}

VALUE
rb_ary_resurrect(VALUE ary)
{
    return rb_ary_dup(ary);
}

/* The Array rotated in place, or nil when nothing moved. */
VALUE
rb_ary_rotate(VALUE ary, long cnt)
{
    rb_ary_modify(ary);
    long len = RARRAY_LEN(ary);
    if (cnt == 0 || len <= 1 || cnt % len == 0)
        return Qnil;
    BCALL(rb_cArray, "rotate!", ary, 1, LONG2NUM(cnt));
    return ary;
}

VALUE
rb_ary_cmp(VALUE ary1, VALUE ary2)
{
    if (NIL_P(rb_check_array_type(ary2)))
        return Qnil;
    return BCALL(rb_cArray, "<=>", ary1, 1, ary2);
}

VALUE
rb_ary_replace(VALUE copy, VALUE orig)
{
    return BCALL(rb_cArray, "replace", copy, 1, orig);
}

VALUE
rb_ary_rassoc(VALUE ary, VALUE value)
{
    return BCALL(rb_cArray, "rassoc", ary, 1, value);
}

/* Array#each itself: yields to the calling method's block, or answers
 * an Enumerator without one. */
VALUE
rb_ary_each(VALUE ary)
{
    return BCALLK(rb_cArray, "each", ary, 0, NULL, frame()->block, 0);
}

/* Hash */

void
rb_hash_bulk_insert(long argc, const VALUE *argv, VALUE hash)
{
    for (long i = 0; i + 1 < argc; i += 2)
        rb_hash_aset(hash, argv[i], argv[i + 1]);
}

VALUE
rb_hash_delete_if(VALUE hash)
{
    return BCALLK(rb_cHash, "delete_if", hash, 0, NULL, frame()->block, 0);
}

struct hash_update_by_arg {
    VALUE hash;
    rb_hash_update_func *func;
};

static int
hash_update_by_i(VALUE key, VALUE value, VALUE data)
{
    struct hash_update_by_arg *a = (struct hash_update_by_arg *)data;
    if (a->func && RTEST(BCALL(rb_cHash, "key?", a->hash, 1, key)))
        value = (*a->func)(key, rb_hash_aref(a->hash, key), value);
    rb_hash_aset(a->hash, key, value);
    return ST_CONTINUE;
}

VALUE
rb_hash_update_by(VALUE hash1, VALUE hash2, rb_hash_update_func *func)
{
    rb_check_frozen(hash1);
    hash2 = rb_convert_type(hash2, T_HASH, "Hash", "to_hash");
    struct hash_update_by_arg a = {hash1, func};
    rb_hash_foreach(hash2, hash_update_by_i, (VALUE)&a);
    return hash1;
}

/* Set (set.c's C API, new in Ruby 4.0) */

VALUE
rb_set_new(void)
{
    return rb_class_new_instance(0, NULL, rb_cSet);
}

VALUE
rb_set_new_capa(size_t capa)
{
    (void)capa;
    return rb_set_new();
}

bool
rb_set_lookup(VALUE set, VALUE element)
{
    return RTEST(BCALL(rb_cSet, "include?", set, 1, element));
}

bool
rb_set_add(VALUE set, VALUE element)
{
    return !NIL_P(BCALL(rb_cSet, "add?", set, 1, element));
}

VALUE
rb_set_clear(VALUE set)
{
    return BCALL(rb_cSet, "clear", set, 0);
}

bool
rb_set_delete(VALUE set, VALUE element)
{
    return !NIL_P(BCALL(rb_cSet, "delete?", set, 1, element));
}

size_t
rb_set_size(VALUE set)
{
    return NUM2SIZET(BCALL(rb_cSet, "size", set, 0));
}

/* Each element of a snapshot, until `func` answers ST_STOP; ST_DELETE
 * removes the element. */
void
rb_set_foreach(VALUE set, int (*func)(VALUE element, VALUE arg), VALUE arg)
{
    VALUE elems = BCALL(rb_cSet, "to_a", set, 0);
    for (long i = 0; i < RARRAY_LEN(elems); i++) {
        VALUE e = RARRAY_AREF(elems, i);
        int st = (*func)(e, arg);
        if (st == ST_STOP)
            break;
        if (st == ST_DELETE)
            BCALL(rb_cSet, "delete", set, 1, e);
    }
}

/* Struct / Data */

VALUE
rb_struct_alloc_noinit(VALUE klass)
{
    return rb_obj_alloc(klass);
}

/* struct.c's struct_make_members_list. */
static VALUE
struct_members_list(va_list ap)
{
    VALUE list = rb_ary_new();
    for (const char *m; (m = va_arg(ap, const char *)) != NULL;) {
        VALUE sym = ID2SYM(rb_intern(m));
        if (RTEST(rb_ary_includes(list, sym)))
            rb_raise(rb_eArgError, "duplicate member: %s", m);
        rb_ary_push(list, sym);
    }
    return list;
}

/* A Struct class with the members but without their accessors. Only
 * Struct itself can be the superclass, and the allocator stays the
 * Struct one. */
static VALUE
struct_define_without_accessor(VALUE outer, const char *name, VALUE super, VALUE members)
{
    if (super && super != rb_cStruct)
        rb_raise(rb_eNotImpError, "rb_struct_define_without_accessor: a superclass other than Struct");
    VALUE klass = rb_apply(rb_cStruct, rb_intern("new"), members);
    for (long i = 0; i < RARRAY_LEN(members); i++) {
        ID id = SYM2ID(RARRAY_AREF(members, i));
        rb_undef_method(klass, rb_id2name(id));
        rb_undef_method(klass, rb_id2name(rb_id_attrset(id)));
    }
    if (name)
        rb_const_set(outer ? outer : rb_cObject, rb_intern(name), klass);
    return klass;
}

VALUE
rb_struct_define_without_accessor(const char *name, VALUE super, rb_alloc_func_t alloc, ...)
{
    (void)alloc;
    va_list ap;
    va_start(ap, alloc);
    VALUE members = struct_members_list(ap);
    va_end(ap);
    return struct_define_without_accessor(0, name, super, members);
}

VALUE
rb_struct_define_without_accessor_under(VALUE outer, const char *name, VALUE super,
                                        rb_alloc_func_t alloc, ...)
{
    (void)alloc;
    va_list ap;
    va_start(ap, alloc);
    VALUE members = struct_members_list(ap);
    va_end(ap);
    return struct_define_without_accessor(outer, name, super, members);
}

VALUE
rb_data_define(VALUE super, ...)
{
    va_list ap;
    va_start(ap, super);
    VALUE members = struct_members_list(ap);
    va_end(ap);
    if (!super)
        super = rb_const_get(rb_cObject, rb_intern("Data"));
    Check_Type(super, T_CLASS);
    VALUE klass = rb_apply(super, rb_intern("define"), members);
    rb_gc_register_mark_object(klass);
    return klass;
}

/* Numbers */

void
rb_num_zerodiv(void)
{
    rb_raise(rb_eZeroDivError, "divided by 0");
}

void
rb_out_of_int(SIGNED_VALUE num)
{
    rb_raise(rb_eRangeError, "integer %" PRIdVALUE " too %s to convert to 'int'", num,
             num < 0 ? "small" : "big");
}

void
rb_cmperr(VALUE x, VALUE y)
{
    rb_raise(rb_eArgError, "comparison of %" PRIsVALUE " with %" PRIsVALUE " failed",
             rb_obj_class(x), coerce_desc(y));
}

VALUE
rb_num_coerce_bit(VALUE x, VALUE y, ID func)
{
    num_coerce(&x, &y, 1);
    return rb_funcall(x, func, 1, y);
}

VALUE
rb_num2fix(VALUE val)
{
    if (FIXNUM_P(val))
        return val;
    long v = rb_num2long(val);
    if (!FIXABLE(v))
        rb_raise(rb_eRangeError, "integer %ld out of range of fixnum", v);
    return LONG2FIX(v);
}

short
rb_fix2short(VALUE num)
{
    return rb_num2short(num);
}

unsigned short
rb_fix2ushort(VALUE num)
{
    return rb_num2ushort(num);
}

VALUE
rb_fix2str(VALUE val, int base)
{
    return BCALL(rb_cInteger, "to_s", val, 1, INT2FIX(base));
}

VALUE
rb_dbl_cmp(double a, double b)
{
    if (isnan(a) || isnan(b))
        return Qnil;
    if (a == b)
        return INT2FIX(0);
    return INT2FIX(a > b ? 1 : -1);
}

VALUE
rb_check_to_int(VALUE val)
{
    if (RB_INTEGER_TYPE_P(val))
        return val;
    val = rb_check_funcall(val, rb_intern("to_int"), 0, NULL);
    return RB_INTEGER_TYPE_P(val) ? val : Qnil;
}

VALUE
rb_check_to_float(VALUE val)
{
    if (RB_FLOAT_TYPE_P(val))
        return val;
    if (!rb_obj_is_kind_of(val, rb_cNumeric))
        return Qnil;
    return rb_check_convert_type(val, T_FLOAT, "Float", "to_f");
}

int
rb_big_sign(VALUE num)
{
    return !RTEST(BCALL(rb_cInteger, "negative?", num, 0));
}

int
rb_bigzero_p(VALUE x)
{
    return RTEST(BCALL(rb_cInteger, "zero?", x, 0));
}

VALUE
rb_big_clone(VALUE num)
{
    /* An Integer is immutable here: the value itself stands in. */
    return num;
}

VALUE
rb_big_eql(VALUE x, VALUE y)
{
    return RTEST(BCALL(rb_cInteger, "eql?", x, 1, y)) ? Qtrue : Qfalse;
}

VALUE
rb_big_idiv(VALUE x, VALUE y)
{
    return BCALL(rb_cInteger, "div", x, 1, y);
}

VALUE
rb_big_divmod(VALUE x, VALUE y)
{
    return BCALL(rb_cInteger, "divmod", x, 1, y);
}

/* bignum.c's absint_numwords_generic: words of `word_numbits` bits the
 * absolute value needs, and the unused leading bits of the last one. */
size_t
rb_absint_numwords(VALUE val, size_t word_numbits, size_t *nlz_bits_ret)
{
    VALUE abs = BCALL(rb_cInteger, "abs", rb_to_int(val), 0);
    size_t bits = NUM2SIZET(BCALL(rb_cInteger, "bit_length", abs, 0));
    size_t words = (bits + word_numbits - 1) / word_numbits;
    if (nlz_bits_ret)
        *nlz_bits_ret = words * word_numbits - bits;
    return words;
}

/* The bytes of `words` as an Integer, MS byte first. */
VALUE
rb_integer_unpack(const void *words, size_t numwords, size_t wordsize, size_t nails, int flags)
{
    if (nails != 0)
        rb_raise(rb_eNotImpError, "rb_integer_unpack: nails are not supported");
    size_t n = numwords * wordsize;
    const unsigned char *in = (const unsigned char *)words;
    int msword = flags & INTEGER_PACK_MSWORD_FIRST;
    int msbyte = (flags & INTEGER_PACK_MSBYTE_FIRST) ||
                 ((flags & INTEGER_PACK_NATIVE_BYTE_ORDER) && __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__);
    if (HAVE_API(int_unpack_le)) {
        unsigned char small[64];
        const unsigned char *le = in;
        if (msword || msbyte) {
            unsigned char *buf = n <= sizeof(small) ? small : (unsigned char *)frame_buf(n);
            for (size_t i = 0; i < n; i++) {
                size_t w = i / wordsize, b = i % wordsize;
                size_t wi = msword ? numwords - 1 - w : w;
                size_t bi = msbyte ? wordsize - 1 - b : b;
                buf[i] = in[wi * wordsize + bi];
            }
            le = buf;
        }
        return check(api->int_unpack_le(ctx(), le, n, (flags & INTEGER_PACK_2COMP) != 0,
                                        (flags & INTEGER_PACK_NEGATIVE) != 0));
    }
    char *hex = ALLOCA_N(char, n * 2 + 2);
    static const char digits[] = "0123456789abcdef";
    for (size_t i = 0; i < n; i++) {
        /* i counts from the most significant byte. */
        size_t k = n - 1 - i, w = k / wordsize, b = k % wordsize;
        size_t wi = msword ? numwords - 1 - w : w;
        size_t bi = msbyte ? wordsize - 1 - b : b;
        unsigned char c = in[wi * wordsize + bi];
        hex[i * 2] = digits[c >> 4];
        hex[i * 2 + 1] = digits[c & 15];
    }
    if (n == 0)
        hex[n++ * 2] = '0', hex[1] = '0';
    hex[n * 2] = 0;
    VALUE v = rb_cstr_to_inum(hex, 16, 0);
    if (flags & INTEGER_PACK_2COMP) {
        int top = n > 0 && (hex[0] >= '8');
        if ((flags & INTEGER_PACK_NEGATIVE) || top) {
            VALUE limit = BCALL(rb_cInteger, "<<", INT2FIX(1), 1, SIZET2NUM(numwords * wordsize * 8));
            if ((flags & INTEGER_PACK_NEGATIVE) && RTEST(BCALL(rb_cInteger, "zero?", v, 0)))
                v = BCALL(rb_cInteger, "-@", limit, 0);
            else if (top)
                v = BCALL(rb_cInteger, "-", v, 1, limit);
        }
    }
    else if (flags & INTEGER_PACK_NEGATIVE)
        v = BCALL(rb_cInteger, "-@", v, 0);
    return v;
}

void
rb_big_pack(VALUE val, unsigned long *buf, long num_longs)
{
    rb_integer_pack(val, buf, (size_t)num_longs, sizeof(long), 0,
                    INTEGER_PACK_LSWORD_FIRST | INTEGER_PACK_NATIVE_BYTE_ORDER | INTEGER_PACK_2COMP);
}

VALUE
rb_big_unpack(unsigned long *buf, long num_longs)
{
    return rb_integer_unpack(buf, (size_t)num_longs, sizeof(long), 0,
                             INTEGER_PACK_LSWORD_FIRST | INTEGER_PACK_NATIVE_BYTE_ORDER | INTEGER_PACK_2COMP);
}

VALUE
rb_flt_rationalize(VALUE flt)
{
    return BCALL(rb_cFloat, "rationalize", flt, 0);
}

VALUE
rb_flt_rationalize_with_prec(VALUE flt, VALUE prec)
{
    return BCALL(rb_cFloat, "rationalize", flt, 1, prec);
}

/* Complex */

VALUE
rb_complex_raw(VALUE real, VALUE imag)
{
    return BCALLS("rect", rb_cComplex, 2, real, imag);
}

VALUE
rb_dbl_complex_new(double real, double imag)
{
    return rb_complex_raw(DBL2NUM(real), DBL2NUM(imag));
}

VALUE
rb_complex_new_polar(VALUE abs, VALUE arg)
{
    return BCALLS("polar", rb_cComplex, 2, abs, arg);
}

VALUE
rb_complex_polar(VALUE abs, VALUE arg)
{
    return rb_complex_new_polar(abs, arg);
}

#define COMPLEX_UNARY(name, meth)                       \
    VALUE name(VALUE z) { return BCALL(rb_cComplex, meth, z, 0); }
#define COMPLEX_BINARY(name, meth)                      \
    VALUE name(VALUE x, VALUE y) { return BCALL(rb_cComplex, meth, x, 1, y); }
COMPLEX_UNARY(rb_complex_real, "real")
COMPLEX_UNARY(rb_complex_imag, "imaginary")
COMPLEX_UNARY(rb_complex_abs, "abs")
COMPLEX_UNARY(rb_complex_arg, "arg")
COMPLEX_UNARY(rb_complex_conjugate, "conjugate")
COMPLEX_UNARY(rb_complex_uminus, "-@")
COMPLEX_BINARY(rb_complex_plus, "+")
COMPLEX_BINARY(rb_complex_minus, "-")
COMPLEX_BINARY(rb_complex_mul, "*")
COMPLEX_BINARY(rb_complex_div, "/")
COMPLEX_BINARY(rb_complex_pow, "**")
#undef COMPLEX_UNARY
#undef COMPLEX_BINARY

/* Symbols and IDs: symbol.c's ID scopes, read off the name as
 * rb_enc_symname_type parses it. */

enum id_scope { IDS_LOCAL, IDS_INSTANCE, IDS_GLOBAL, IDS_ATTRSET, IDS_CONST, IDS_CLASS, IDS_JUNK, IDS_OP };

static int
ident_char(unsigned char c)
{
    return c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') ||
           c >= 0x80;
}

/* The operator IDs (symbol.c's op_tbl, and every one-character name
 * that is not an identifier). */
static int
op_name(const char *s, long n)
{
    static const char *const ops[] = {"..", "...", "+@", "-@", "**", "<=>", "==", "===", "!=", ">=", "<=",
                                      "&&", "||", "=~", "!~", "[]", "<<",  ">>", "::", "->", NULL};
    if (n == 1)
        return !ident_char((unsigned char)s[0]);
    for (int i = 0; ops[i]; i++)
        if ((long)strlen(ops[i]) == n && memcmp(ops[i], s, (size_t)n) == 0)
            return 1;
    return 0;
}

/* The operator names a Symbol may spell without quotes. */
static int
op_symname(const char *s, long n)
{
    static const char *const ops[] = {"<",  "<<", "<=", "<=>", ">",  ">>", ">=", "==", "===", "=~",
                                      "*",  "**", "+",  "-",   "+@", "-@", "|",  "^",  "&",   "/",
                                      "%",  "~",  "`",  "[]",  "!",  "!=", "!~", NULL};
    for (int i = 0; ops[i]; i++)
        if ((long)strlen(ops[i]) == n && memcmp(ops[i], s, (size_t)n) == 0)
            return 1;
    return 0;
}

static int
special_global(const char *s, long n)
{
    if (n == 1 && strchr("~*$?!@/\\;,.=:<>\"&`'+0", s[0]))
        return 1;
    if (s[0] == '-')
        return n == 2 && ident_char((unsigned char)s[1]);
    for (long i = 0; i < n; i++)
        if (s[i] < '0' || s[i] > '9')
            return 0;
    return 1;
}

/* symbol.c's rb_enc_symname_type: the scope of a name, or -1 when it
 * is not one a Symbol can spell without quotes. */
static int
symname_type(VALUE str)
{
    const char *s = RSTRING_PTR(str);
    long n = RSTRING_LEN(str), m = 0;
    int type;
    if (n == 0)
        return -1;
    if (n == 3 && memcmp(s, "[]=", 3) == 0)
        return IDS_ATTRSET;
    if (op_symname(s, n))
        return IDS_OP;
    switch (s[0]) {
    case '$':
        if (n > 1 && special_global(s + 1, n - 1))
            return IDS_GLOBAL;
        type = IDS_GLOBAL;
        m = 1;
        break;
    case '@':
        type = IDS_INSTANCE;
        m = 1;
        if (n > 1 && s[1] == '@') {
            type = IDS_CLASS;
            m = 2;
        }
        break;
    default: {
        unsigned char c = (unsigned char)s[0];
        if (c >= 'A' && c <= 'Z')
            type = IDS_CONST;
        else if (c >= 0x80 &&
                 RTEST(BCALL(rb_cString, "match?", str, 1, rb_reg_new("\\A[[:upper:]]", 13, 0))))
            type = IDS_CONST;
        else if (ident_char(c))
            type = IDS_LOCAL;
        else
            return -1;
    }
    }
    if (m >= n || !ident_char((unsigned char)s[m]) || (s[m] >= '0' && s[m] <= '9'))
        return -1;
    while (m < n && ident_char((unsigned char)s[m]))
        m++;
    if (m < n && (s[m] == '!' || s[m] == '?')) {
        if (type == IDS_GLOBAL || type == IDS_CLASS || type == IDS_INSTANCE)
            return -1;
        type = IDS_JUNK;
        m++;
    }
    else if (m < n && s[m] == '=') {
        type = IDS_ATTRSET;
        m++;
    }
    return m == n ? type : -1;
}

static enum id_scope
id_scope_of(ID id)
{
    VALUE str = rb_id2str(id);
    if (!RTEST(str))
        return IDS_JUNK;
    if (RSTRING_LEN(str) == 3 && memcmp(RSTRING_PTR(str), "[]=", 3) == 0)
        return IDS_ATTRSET;
    if (op_name(RSTRING_PTR(str), RSTRING_LEN(str)))
        return IDS_OP;
    int t = symname_type(str);
    return t < 0 || t == IDS_OP ? IDS_JUNK : (enum id_scope)t;
}

int rb_is_const_id(ID id) { return id_scope_of(id) == IDS_CONST; }
int rb_is_class_id(ID id) { return id_scope_of(id) == IDS_CLASS; }
int rb_is_global_id(ID id) { return id_scope_of(id) == IDS_GLOBAL; }
int rb_is_instance_id(ID id) { return id_scope_of(id) == IDS_INSTANCE; }
int rb_is_attrset_id(ID id) { return id_scope_of(id) == IDS_ATTRSET; }
int rb_is_local_id(ID id) { return id_scope_of(id) == IDS_LOCAL; }
int rb_is_junk_id(ID id) { return id_scope_of(id) == IDS_JUNK; }

ID
rb_id_attrset(ID id)
{
    enum id_scope scope = id_scope_of(id);
    VALUE name = rb_id2str(id);
    if (scope == IDS_OP) {
        if (strcmp(RSTRING_PTR(name), "[]") == 0 || strcmp(RSTRING_PTR(name), "[]=") == 0)
            return rb_intern("[]=");
        rb_name_error(id, "cannot make operator ID :%" PRIsVALUE " attrset", name);
    }
    /* ID_JUNK is ID_INTERNAL, which takes an `=` too. */
    if (scope == IDS_ATTRSET)
        return id;
    VALUE s = rb_str_dup(name);
    rb_str_cat(s, "=", 1);
    return rb_intern_str(s);
}

void
rb_name_error(ID id, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    VALUE msg = rb_vsprintf(fmt, ap);
    va_end(ap);
    rb_exc_raise(BCALLS("new", rb_eNameError, 2, msg, ID2SYM(id)));
}

void
rb_name_error_str(VALUE str, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    VALUE msg = rb_vsprintf(fmt, ap);
    va_end(ap);
    rb_exc_raise(BCALLS("new", rb_eNameError, 2, msg, str));
}

/* Whether a Symbol can spell the name without quotes. */
int
rb_enc_symname2_p(const char *name, long len, rb_encoding *enc)
{
    if (len <= 0)
        return 0;
    return symname_type(rb_enc_str_new(name, len, enc)) >= 0;
}

int
rb_enc_symname_p(const char *name, rb_encoding *enc)
{
    return rb_enc_symname2_p(name, (long)strlen(name), enc);
}

int
rb_symname_p(const char *name)
{
    return rb_enc_symname_p(name, rb_ascii8bit_encoding());
}

VALUE
rb_sym_all_symbols(void)
{
    return BCALLS("all_symbols", rb_cSymbol, 0);
}

/* ---------------------------------------------------------------------
 * Procs, fibers, threads, exceptions, IO, GC and processes: the
 * functions doc/c_api.md §3.28 adds. Each is the Ruby method CRuby's
 * C function implements, or a port of the C.
 * --------------------------------------------------------------------- */

/* argv as an Array with `head` (when not Qundef) in front. */
static VALUE
args_with_head(VALUE head, int argc, const VALUE *argv)
{
    VALUE a = rb_ary_new_capa(argc + 1);
    if (head != Qundef)
        rb_ary_push(a, head);
    for (int i = 0; i < argc; i++)
        rb_ary_push(a, argv[i]);
    return a;
}

/* --- Proc / Method ---------------------------------------------------- */

VALUE
rb_proc_call_kw(VALUE proc, VALUE args, int kw_splat)
{
    return BCALLK(rb_cProc, "call", proc, (int)RARRAY_LEN(args), RARRAY_CONST_PTR(args), MR_UNDEF, kw_splat);
}

VALUE
rb_proc_call_with_block_kw(VALUE proc, int argc, const VALUE *argv, VALUE passed_proc, int kw_splat)
{
    return BCALLK(rb_cProc, "call", proc, argc, argv, PROC_BLOCK(passed_proc), kw_splat);
}

VALUE
rb_method_call_with_block_kw(int argc, const VALUE *argv, VALUE method, VALUE passed_proc, int kw_splat)
{
    return BCALLK(rb_cMethod, "call", method, argc, argv, PROC_BLOCK(passed_proc), kw_splat);
}

VALUE
rb_method_call_with_block(int argc, const VALUE *argv, VALUE method, VALUE passed_proc)
{
    return rb_method_call_with_block_kw(argc, argv, method, passed_proc, RB_NO_KEYWORDS);
}

VALUE
rb_method_call_kw(int argc, const VALUE *argv, VALUE method, int kw_splat)
{
    return rb_method_call_with_block_kw(argc, argv, method, Qnil, kw_splat);
}

VALUE
rb_method_call(int argc, const VALUE *argv, VALUE method)
{
    return rb_method_call_with_block_kw(argc, argv, method, Qnil, RB_NO_KEYWORDS);
}

/* The yields with keywords go through the block as a Proc (the ABI's
 * yield passes positional arguments only). */
VALUE
rb_yield_values_kw(int argc, const VALUE *argv, int kw_splat)
{
    if (kw_splat == RB_NO_KEYWORDS)
        return rb_yield_values2(argc, argv);
    return BCALLK(rb_cProc, "call", rb_block_proc(), argc, argv, MR_UNDEF, kw_splat);
}

VALUE
rb_yield_splat_kw(VALUE args, int kw_splat)
{
    VALUE ary = rb_check_array_type(args);
    if (NIL_P(ary))
        rb_raise(rb_eArgError, "not an array");
    return rb_yield_values_kw((int)RARRAY_LEN(ary), RARRAY_CONST_PTR(ary), kw_splat);
}

/* A block function that passes everything, its block included, on to
 * the current block. */
VALUE
rb_yield_block(RB_BLOCK_CALL_FUNC_ARGLIST(yielded_arg, callback_arg))
{
    (void)yielded_arg;
    (void)callback_arg;
    return BCALLK(rb_cProc, "call", rb_block_proc(), argc, argv, PROC_BLOCK(blockarg), 0);
}

VALUE
rb_funcallv_public_kw(VALUE recv, ID mid, int argc, const VALUE *argv, int kw_splat)
{
    VALUE a = args_with_head(ID2SYM(mid), argc, argv);
    return rb_funcallv_kw(recv, rb_intern("public_send"), (int)RARRAY_LEN(a), RARRAY_CONST_PTR(a), kw_splat);
}

/* vm_eval.c's: a String is evaluated, anything else is `call`ed with
 * the arguments. */
VALUE
rb_eval_cmd_kw(VALUE cmd, VALUE arg, int kw_splat)
{
    if (!RB_TYPE_P(cmd, T_STRING))
        return rb_funcallv_kw(cmd, rb_intern("call"), (int)RARRAY_LEN(arg), RARRAY_CONST_PTR(arg), kw_splat);
    return BCALLS("eval", rb_mKernel, 1, cmd);
}

/* Whether `klass#mid` is still the interpreter's own definition. The
 * layer cannot see CRuby's "basic" flag; a method without a source
 * location (a builtin, or another extension's C function) counts as
 * basic, one written in Ruby does not, and so does a missing one. */
int
rb_method_basic_definition_p(VALUE klass, ID mid)
{
    if (!RTEST(BCALL(rb_cModule, "method_defined?", klass, 1, ID2SYM(mid))) &&
        !RTEST(BCALL(rb_cModule, "private_method_defined?", klass, 1, ID2SYM(mid))))
        return 0;
    VALUE m = BCALL(rb_cModule, "instance_method", klass, 1, ID2SYM(mid));
    return NIL_P(BCALL(rb_cUnboundMethod, "source_location", m, 0));
}

/* --- Fiber ------------------------------------------------------------ */

static VALUE
fiber_class(void)
{
    return rb_const_get(rb_cObject, rb_intern("Fiber"));
}

static VALUE
fiber_new(rb_block_call_func_t func, VALUE obj, VALUE storage)
{
    VALUE blk = block_proc_new(func, obj, Qnil, 0);
    if (storage == Qundef || storage == Qtrue)
        return BCALLK(fiber_class(), "new", fiber_class(), 0, NULL, M(blk), 0);
    VALUE kw = rb_hash_new();
    rb_hash_aset(kw, ID2SYM(rb_intern("storage")), storage);
    return BCALLK(fiber_class(), "new", fiber_class(), 1, &kw, M(blk), RB_PASS_KEYWORDS);
}

VALUE
rb_fiber_new(rb_block_call_func_t func, VALUE obj)
{
    return fiber_new(func, obj, Qundef);
}

VALUE
rb_fiber_new_storage(rb_block_call_func_t func, VALUE obj, VALUE storage)
{
    return fiber_new(func, obj, storage);
}

VALUE
rb_fiber_current(void)
{
    return BCALLS("current", fiber_class(), 0);
}

VALUE
rb_fiber_alive_p(VALUE fiber)
{
    return BCALL(fiber_class(), "alive?", fiber, 0);
}

VALUE
rb_fiber_resume_kw(VALUE fiber, int argc, const VALUE *argv, int kw_splat)
{
    return BCALLK(fiber_class(), "resume", fiber, argc, argv, MR_UNDEF, kw_splat);
}

VALUE
rb_fiber_resume(VALUE fiber, int argc, const VALUE *argv)
{
    return rb_fiber_resume_kw(fiber, argc, argv, RB_NO_KEYWORDS);
}

VALUE
rb_fiber_yield_kw(int argc, const VALUE *argv, int kw_splat)
{
    return BCALLK(fiber_class(), "yield", fiber_class(), argc, argv, MR_UNDEF, kw_splat);
}

VALUE
rb_fiber_yield(int argc, const VALUE *argv)
{
    return rb_fiber_yield_kw(argc, argv, RB_NO_KEYWORDS);
}

VALUE
rb_fiber_transfer_kw(VALUE fiber, int argc, const VALUE *argv, int kw_splat)
{
    return BCALLK(fiber_class(), "transfer", fiber, argc, argv, MR_UNDEF, kw_splat);
}

VALUE
rb_fiber_transfer(VALUE fiber, int argc, const VALUE *argv)
{
    return rb_fiber_transfer_kw(fiber, argc, argv, RB_NO_KEYWORDS);
}

VALUE
rb_fiber_raise(VALUE fiber, int argc, const VALUE *argv)
{
    return BCALLV(fiber_class(), "raise", fiber, argc, argv);
}

/* --- Thread ----------------------------------------------------------- */

static VALUE
thread_start(RB_BLOCK_CALL_FUNC_ARGLIST(yielded_arg, data))
{
    (void)yielded_arg;
    (void)argc;
    (void)argv;
    (void)blockarg;
    VALUE (*fn)(void *) = (VALUE (*)(void *))num2ptr(RARRAY_AREF(data, 0));
    return fn(num2ptr(RARRAY_AREF(data, 1)));
}

VALUE
rb_thread_create(VALUE (*fn)(void *), void *arg)
{
    VALUE data = rb_ary_new_from_args(2, ptr2num((const void *)(uintptr_t)fn), ptr2num(arg));
    VALUE blk = block_proc_new(thread_start, data, Qnil, 0);
    return BCALLK(rb_cThread, "new", rb_cThread, 0, NULL, M(blk), 0);
}

VALUE
rb_thread_main(void)
{
    return BCALLS("main", rb_cThread, 0);
}

int
rb_thread_alone(void)
{
    return RARRAY_LEN(BCALLS("list", rb_cThread, 0)) == 1;
}

VALUE
rb_thread_wakeup(VALUE thread)
{
    return BCALL(rb_cThread, "wakeup", thread, 0);
}

/* As rb_thread_wakeup, but nil for a dead thread instead of ThreadError. */
VALUE
rb_thread_wakeup_alive(VALUE thread)
{
    if (!RTEST(BCALL(rb_cThread, "alive?", thread, 0)))
        return Qnil;
    return rb_thread_wakeup(thread);
}

VALUE
rb_thread_run(VALUE thread)
{
    return BCALL(rb_cThread, "run", thread, 0);
}

VALUE
rb_thread_kill(VALUE thread)
{
    return BCALL(rb_cThread, "kill", thread, 0);
}

VALUE
rb_thread_stop(void)
{
    return BCALLS("stop", rb_cThread, 0);
}

void
rb_thread_sleep(int sec)
{
    BCALLS("sleep", rb_mKernel, 1, INT2FIX(sec));
}

void
rb_thread_sleep_forever(void)
{
    BCALLS("sleep", rb_mKernel, 0);
}

void
rb_thread_sleep_deadly(void)
{
    rb_thread_sleep_forever();
}

void
rb_thread_wait_for(struct timeval time)
{
    double sec = (double)time.tv_sec + (double)time.tv_usec / 1e6;
    BCALLS("sleep", rb_mKernel, 1, DBL2NUM(sec));
}

int
rb_thread_interrupted(VALUE thread)
{
    return RTEST(BCALL(rb_cThread, "pending_interrupt?", thread, 0));
}

/* No thread of monoruby's blocks inside the layer on a descriptor it
 * could be told about. */
void
rb_thread_fd_close(int fd)
{
    (void)fd;
}

int
rb_thread_check_trap_pending(void)
{
    return 0;
}

/* A Ruby thread holds the GVL except in a blocking region. */
int
ruby_thread_has_gvl_p(void)
{
    if (HAVE_API(call_with_gvl) && api->call_with_gvl(NULL, NULL, NULL, NULL))
        return 0;
    return ruby_native_thread_p();
}

/* --- Exceptions ------------------------------------------------------- */

/* eval.c's make_exception: what `raise` makes of its arguments. */
VALUE
rb_make_exception(int argc, const VALUE *argv)
{
    VALUE mesg = Qnil;
    switch (argc) {
    case 0:
        return Qnil;
    case 1:
        if (!NIL_P(argv[0])) {
            mesg = rb_check_string_type(argv[0]);
            if (!NIL_P(mesg))
                return rb_exc_new_str(rb_eRuntimeError, mesg);
        }
        break;
    case 2:
    case 3:
        break;
    default:
        rb_error_arity(argc, 0, 3);
    }
    mesg = rb_check_funcall(argv[0], rb_intern("exception"), argc != 1, &argv[1]);
    if (mesg == Qundef)
        rb_raise(rb_eTypeError, "exception class/object expected");
    if (!RTEST(rb_obj_is_kind_of(mesg, rb_eException)))
        rb_raise(rb_eTypeError, "exception object expected");
    if (argc == 3)
        rb_funcall(mesg, rb_intern("set_backtrace"), 1, argv[2]);
    return mesg;
}

VALUE
rb_syserr_new_str(int n, VALUE arg)
{
    return BCALLS("new", rb_eSystemCallError, 2, arg, INT2FIX(n));
}

VALUE
rb_syserr_new_path_in(const char *func_name, int n, VALUE path)
{
    if (!path)
        path = Qnil;
    if (n == 0)
        rb_bug("rb_sys_fail_path_in(%s, %s) - errno == 0", func_name ? func_name : "(null)",
               NIL_P(path) ? "" : RSTRING_PTR(path));
    return BCALLS("new", rb_eSystemCallError, 3, path, INT2FIX(n),
                      rb_str_new_cstr(func_name ? func_name : "(null)"));
}

void
rb_syserr_fail_path_in(const char *func_name, int n, VALUE path)
{
    rb_exc_raise(rb_syserr_new_path_in(func_name, n, path));
}

void
rb_sys_fail_path_in(const char *func_name, VALUE path)
{
    int n = errno;
    errno = 0;
    rb_syserr_fail_path_in(func_name, n, path);
}

static VALUE
frozen_error_new(VALUE mesg, VALUE recv)
{
    VALUE kw = rb_hash_new();
    rb_hash_aset(kw, ID2SYM(rb_intern("receiver")), recv);
    VALUE args[2] = {mesg, kw};
    return BCALLK(rb_eFrozenError, "new", rb_eFrozenError, 2, args, MR_UNDEF, RB_PASS_KEYWORDS);
}

void
rb_error_frozen(const char *what)
{
    rb_raise(rb_eFrozenError, "can't modify frozen %s", what);
}

void
rb_frozen_error_raise(VALUE frozen_obj, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    VALUE mesg = rb_vsprintf(fmt, ap);
    va_end(ap);
    rb_exc_raise(frozen_error_new(mesg, frozen_obj));
}

static VALUE
inspect_frozen_obj(VALUE obj, VALUE mesg, int recur)
{
    if (recur)
        rb_str_cat_cstr(mesg, " ...");
    else
        rb_str_append(mesg, rb_inspect(obj));
    return mesg;
}

/* error.c's: the message is built after the exception holds it, an
 * inspect that comes back here ends in " ...". */
void
rb_error_frozen_object(VALUE frozen_obj)
{
    VALUE mesg = rb_sprintf("can't modify frozen %" PRIsVALUE ": ", rb_obj_class(frozen_obj));
    VALUE exc = frozen_error_new(mesg, frozen_obj);
    rb_exec_recursive(inspect_frozen_obj, frozen_obj, mesg);
    rb_exc_raise(exc);
}

/* There is no `fatal` class to raise; an Exception carries the message
 * (doc/c_api.md §6). */
void
rb_exc_fatal(VALUE mesg)
{
    rb_exc_raise(mesg);
}

int
rb_errno(void)
{
    return errno;
}

int *
rb_errno_ptr(void)
{
    return &errno;
}

void
rb_errno_set(int e)
{
    errno = e;
}

void
rb_bug_errno(const char *mesg, int errno_arg)
{
    rb_bug("%s: %s (%d)", mesg, strerror(errno_arg), errno_arg);
}

void
rb_interrupt(void)
{
    rb_exc_raise(rb_exc_new_str(rb_eInterrupt, rb_str_new_cstr("")));
}

void
rb_exit(int status)
{
    BCALLS("exit", rb_mKernel, 1, INT2FIX(status));
    UNREACHABLE;
}

VALUE
rb_f_exit(int argc, const VALUE *argv)
{
    return BCALLVS("exit", rb_mKernel, argc, argv);
}

VALUE
rb_f_abort(int argc, const VALUE *argv)
{
    return BCALLVS("abort", rb_mKernel, argc, argv);
}

VALUE
rb_f_exec(int argc, const VALUE *argv)
{
    return BCALLVS("exec", rb_mKernel, argc, argv);
}

VALUE
rb_f_kill(int argc, const VALUE *argv)
{
    return BCALLVS("kill", rb_mProcess, argc, argv);
}

/* --- IO --------------------------------------------------------------- */

VALUE
rb_io_closed_p(VALUE io)
{
    return BCALL(rb_cIO, "closed?", io, 0);
}

VALUE
rb_io_path(VALUE io)
{
    VALUE p = BCALL(rb_cIO, "path", io, 0);
    return NIL_P(p) ? p : rb_obj_dup(p);
}

VALUE
rb_io_timeout(VALUE io)
{
    return BCALL(rb_cIO, "timeout", io, 0);
}

VALUE
rb_io_set_timeout(VALUE io, VALUE timeout)
{
    return BCALL(rb_cIO, "timeout=", io, 1, timeout);
}

VALUE
rb_io_ungetc(VALUE io, VALUE c)
{
    return BCALL(rb_cIO, "ungetc", io, 1, c);
}

VALUE
rb_io_ungetbyte(VALUE io, VALUE b)
{
    return BCALL(rb_cIO, "ungetbyte", io, 1, b);
}

ssize_t
rb_io_bufwrite(VALUE io, const void *buf, size_t size)
{
    VALUE n = rb_io_write(io, rb_str_new((const char *)buf, (long)size));
    return NUM2SSIZET(n);
}

/* io.c's: an IO of `klass` over the descriptor, with the access, path,
 * timeout and encodings given (the FMODE bits other than read / write /
 * binmode / sync have nothing to set). */
VALUE
rb_io_open_descriptor(VALUE klass, int descriptor, int mode, VALUE path, VALUE timeout,
                      struct rb_io_encoding *encoding)
{
    const char *m;
    if ((mode & FMODE_READWRITE) == FMODE_READWRITE)
        m = (mode & FMODE_APPEND) ? "a+" : "r+";
    else if (mode & FMODE_WRITABLE)
        m = (mode & FMODE_APPEND) ? "a" : "w";
    else
        m = "r";
    VALUE mstr = rb_str_new_cstr(m);
    if (mode & FMODE_BINMODE)
        rb_str_cat_cstr(mstr, "b");
    VALUE kw = rb_hash_new();
    if (!NIL_P(path) && path != Qundef)
        rb_hash_aset(kw, ID2SYM(rb_intern("path")), path);
    VALUE args[3] = {INT2FIX(descriptor), mstr, kw};
    VALUE io = rb_obj_alloc(klass);
    BCALLK(rb_cIO, "initialize", io, 3, args, MR_UNDEF, RB_PASS_KEYWORDS);
    if (!NIL_P(timeout) && timeout != Qundef)
        rb_io_set_timeout(io, timeout);
    if (mode & FMODE_SYNC)
        BCALL(rb_cIO, "sync=", io, 1, Qtrue);
    if (encoding) {
        VALUE ext = encoding->enc ? rb_enc_from_encoding(encoding->enc) : Qnil;
        VALUE in = encoding->enc2 ? rb_enc_from_encoding(encoding->enc2) : Qnil;
        if (!NIL_P(ext) || !NIL_P(in)) {
            /* CRuby's rb_io_encoding: enc2 is the external one when both
             * are set, enc the internal one. */
            if (!NIL_P(in))
                BCALL(rb_cIO, "set_encoding", io, 2, in, ext);
            else
                BCALL(rb_cIO, "set_encoding", io, 1, ext);
        }
    }
    return io;
}

int
rb_cloexec_open(const char *pathname, int flags, mode_t mode)
{
    int fd = open(pathname, flags | O_CLOEXEC, mode);
    if (fd >= 0)
        rb_update_max_fd(fd);
    return fd;
}

int
rb_cloexec_dup(int oldfd)
{
    return rb_cloexec_fcntl_dupfd(oldfd, 3);
}

int
rb_cloexec_dup2(int oldfd, int newfd)
{
    int fd;
    if (oldfd == newfd) {
        fd = newfd;
    } else {
        /* dup3 is Linux's alone: dup2, then mark it (not the standard
         * descriptors, as CRuby's rb_maygvl_fd_fix_cloexec). */
        fd = dup2(oldfd, newfd);
        if (fd > 2)
            fcntl(fd, F_SETFD, fcntl(fd, F_GETFD) | FD_CLOEXEC);
    }
    if (fd >= 0)
        rb_update_max_fd(fd);
    return fd;
}

int
rb_cloexec_fcntl_dupfd(int fd, int minfd)
{
    int ret = fcntl(fd, F_DUPFD_CLOEXEC, minfd);
    if (ret >= 0)
        rb_update_max_fd(ret);
    return ret;
}

int
rb_cloexec_pipe(int fildes[2])
{
    int r = pipe(fildes);
    if (r == 0) {
        fcntl(fildes[0], F_SETFD, FD_CLOEXEC);
        fcntl(fildes[1], F_SETFD, FD_CLOEXEC);
        rb_update_max_fd(fildes[0]);
        rb_update_max_fd(fildes[1]);
    }
    return r;
}

int
rb_pipe(int *pipes)
{
    return rb_cloexec_pipe(pipes);
}

FILE *
rb_fdopen(int fd, const char *modestr)
{
    FILE *f = fdopen(fd, modestr);
    if (!f)
        rb_syserr_fail(errno, "fdopen");
    return f;
}

/* --- GC --------------------------------------------------------------- */

size_t
rb_gc_count(void)
{
    return NUM2SIZET(BCALLS("count", rb_mGC, 0));
}

/* gc.c's: a Symbol answers that one counter, a Hash is filled. */
size_t
rb_gc_stat(VALUE key)
{
    if (SYMBOL_P(key))
        return NUM2SIZET(BCALLS("stat", rb_mGC, 1, key));
    BCALLS("stat", rb_mGC, 1, key);
    return 0;
}

VALUE
rb_gc_latest_gc_info(VALUE key)
{
    if (!SYMBOL_P(key) && !RB_TYPE_P(key, T_HASH))
        rb_raise(rb_eTypeError, "non-hash or symbol given");
    return BCALLS("latest_gc_info", rb_mGC, 1, key);
}

/* The collector is not told about memory outside its heap. */
void
rb_gc_adjust_memory_usage(ssize_t diff)
{
    (void)diff;
}

VALUE
rb_gc_disable_no_rest(void)
{
    return rb_gc_disable();
}

void
rb_gc_mark_values(long n, const VALUE *values)
{
    for (long i = 0; i < n; i++)
        rb_gc_mark(values[i]);
}

/* Freeing an object early is never required for correctness. */
void
rb_gc_force_recycle(VALUE obj)
{
    (void)obj;
}

VALUE
rb_define_finalizer(VALUE obj, VALUE block)
{
    VALUE os = rb_const_get(rb_cObject, rb_intern("ObjectSpace"));
    return BCALLS("define_finalizer", os, 2, obj, block);
}

VALUE
rb_undefine_finalizer(VALUE obj)
{
    VALUE os = rb_const_get(rb_cObject, rb_intern("ObjectSpace"));
    return BCALLS("undefine_finalizer", os, 1, obj);
}

/* --- Processes and files ---------------------------------------------- */

static VALUE
waitpid_call(VALUE args)
{
    return BCALLVS("waitpid2", rb_mProcess, 2, RARRAY_CONST_PTR(args));
}

static VALUE
waitpid_rescue(VALUE errnop, VALUE exc)
{
    VALUE e = BCALL(rb_eSystemCallError, "errno", exc, 0);
    /* The class's Errno when the exception does not carry one. */
    if (NIL_P(e) && rb_const_defined_at(rb_obj_class(exc), rb_intern("Errno")))
        e = rb_const_get_at(rb_obj_class(exc), rb_intern("Errno"));
    *(int *)num2ptr(errnop) = NIL_P(e) ? EINVAL : NUM2INT(e);
    return Qnil;
}

/* `Process.waitpid2`, so `$?` is set as CRuby's sets it; a failure is -1
 * with errno, not an exception. */
rb_pid_t
rb_waitpid(rb_pid_t pid, int *status, int flags)
{
    int err = 0;
    VALUE args = rb_ary_new_from_args(2, PIDT2NUM(pid), INT2FIX(flags));
    VALUE r = rb_rescue2(waitpid_call, args, waitpid_rescue, ptr2num(&err),
                         rb_eSystemCallError, (VALUE)0);
    if (NIL_P(r)) {
        if (err) {
            errno = err;
            return -1;
        }
        return 0; /* WNOHANG and nothing exited */
    }
    if (status) {
        VALUE st = rb_ary_entry(r, 1);
        *status = NUM2INT(BCALLC("to_i", st, 0));
    }
    return NUM2PIDT(rb_ary_entry(r, 0));
}

void
rb_syswait(rb_pid_t pid)
{
    int status;
    rb_waitpid(pid, &status, 0);
}

VALUE
rb_detach_process(rb_pid_t pid)
{
    return BCALLS("detach", rb_mProcess, 1, PIDT2NUM(pid));
}

rb_pid_t
rb_spawn(int argc, const VALUE *argv)
{
    return NUM2PIDT(BCALLVS("spawn", rb_mProcess, argc, argv));
}

VALUE
rb_proc_times(VALUE obj)
{
    (void)obj;
    return BCALLS("times", rb_mProcess, 0);
}

VALUE
rb_last_status_get(void)
{
    return rb_gv_get("$?");
}

VALUE
rb_file_expand_path(VALUE fname, VALUE dname)
{
    return BCALLS("expand_path", rb_cFile, 2, fname, dname);
}

VALUE
rb_file_absolute_path(VALUE fname, VALUE dname)
{
    return BCALLS("absolute_path", rb_cFile, 2, fname, dname);
}

VALUE
rb_file_s_expand_path(int argc, const VALUE *argv)
{
    return BCALLVS("expand_path", rb_cFile, argc, argv);
}

VALUE
rb_file_s_absolute_path(int argc, const VALUE *argv)
{
    return BCALLVS("absolute_path", rb_cFile, argc, argv);
}

VALUE
rb_file_dirname(VALUE fname)
{
    return BCALLS("dirname", rb_cFile, 1, fname);
}

VALUE
rb_file_directory_p(VALUE obj, VALUE fname)
{
    (void)obj;
    return BCALLS("directory?", rb_cFile, 1, fname);
}

VALUE
rb_file_size(VALUE file)
{
    return BCALL(rb_cFile, "size", file, 0);
}

/* --- Odds and ends ---------------------------------------------------- */

VALUE
rb_ident_hash_new(void)
{
    return BCALL(rb_cHash, "compare_by_identity", rb_hash_new(), 0);
}

VALUE
rb_gcd(VALUE x, VALUE y)
{
    return BCALL(rb_cInteger, "gcd", x, 1, y);
}

VALUE
rb_gcd_normal(VALUE x, VALUE y)
{
    return rb_gcd(x, y);
}

void
ruby_setenv(const char *name, const char *value)
{
    VALUE env = rb_const_get(rb_cObject, rb_intern("ENV"));
    BCALLS("[]=", env, 2, rb_str_new_cstr(name),
               value ? rb_str_new_cstr(value) : Qnil);
}

void
ruby_unsetenv(const char *name)
{
    ruby_setenv(name, NULL);
}

/* The name `Signal.signame` gives, kept for the caller (as CRuby's
 * table is). */
const char *
ruby_signal_name(int no)
{
    static char *names[128];
    if (no < 0 || no >= 128)
        return NULL;
    if (!names[no]) {
        VALUE s = BCALLS("signame", rb_const_get(rb_cObject, rb_intern("Signal")), 1,
                             INT2FIX(no));
        if (NIL_P(s))
            return NULL;
        names[no] = strdup(StringValueCStr(s));
    }
    return names[no];
}

/* The Ruby code that called into the extension: its file (kept alive
 * for the caller until the next call) and line. */
static VALUE
caller_location(void)
{
    VALUE locs = BCALLS("caller_locations", rb_mKernel, 2, INT2FIX(1), INT2FIX(1));
    return RARRAY_LEN(locs) > 0 ? RARRAY_AREF(locs, 0) : Qnil;
}

/* CRuby's rb_source_location: the file and line of the Ruby code that
 * called into the extension — or, while the extension's `Init_` runs
 * (called from none of its methods), the extension's own path at line 0,
 * as CRuby's `load_ext` frame locates it. nil and 0 when there is none. */
static VALUE
source_location(int *line)
{
    *line = 0;
    if (init_frame && frame()->owner == init_frame)
        return BCALLS("__loading_extension", rb_mKernel, 0);
    VALUE loc = caller_location();
    if (NIL_P(loc))
        return Qnil;
    VALUE path = BCALLC("path", loc, 0);
    if (!NIL_P(path))
        *line = NUM2INT(BCALLC("lineno", loc, 0));
    return path;
}

const char *
rb_sourcefile(void)
{
    int line;
    VALUE path = source_location(&line);
    if (NIL_P(path))
        return NULL;
    char *s = strndup(RSTRING_PTR(path), (size_t)RSTRING_LEN(path));
    if (!s)
        rb_memerror();
    struct capi_thread *t = capi_own();
    free(t->sourcefile);
    t->sourcefile = s;
    return s;
}

int
rb_sourceline(void)
{
    int line;
    source_location(&line);
    return line;
}

/* The running C method's name and the class it was called on. */
int
rb_frame_method_id_and_class(ID *idp, VALUE *klassp)
{
    /* (Not in a C block, which does not know its method's receiver.) */
    const struct capi_method *m = frame()->owner->method;
    if (!m)
        return 0;
    ID id = m->mid;
    if (idp)
        *idp = id;
    if (klassp) {
        VALUE self = frame()->owner->self_val;
        *klassp = Qnil;
        if (self != Qundef) {
            VALUE m = BCALL(rb_cObject, "method", self, 1, ID2SYM(id));
            *klassp = BCALL(rb_cMethod, "owner", m, 0);
        }
    }
    return 1;
}

/* ---------------------------------------------------------------------
 * ruby/debug.h: TracePoint and the debug inspector
 * --------------------------------------------------------------------- */

#include "ruby/debug.h"

/* A TracePoint's hook as a block: the C function and its data ride along
 * as Integers, the TracePoint is what the block is called with. */
static VALUE
tracepoint_call(VALUE tpval, VALUE data, int argc, const VALUE *argv, VALUE blockarg)
{
    (void)argc;
    (void)argv;
    (void)blockarg;
    void (*func)(VALUE, void *) =
        (void (*)(VALUE, void *))(intptr_t)NUM2LONG(rb_ary_entry(data, 0));
    func(tpval, (void *)(intptr_t)NUM2LONG(rb_ary_entry(data, 1)));
    return Qnil;
}

static VALUE
tracepoint_class(void)
{
    return rb_const_get(rb_cObject, rb_intern("TracePoint"));
}

VALUE
rb_tracepoint_new(VALUE target_thread, rb_event_flag_t events, void (*func)(VALUE, void *),
                  void *data)
{
    if (RTEST(target_thread))
        rb_raise(rb_eNotImpError, "rb_tracepoint_new() with a target thread is not supported");
    VALUE arg = rb_ary_new_from_args(2, LONG2NUM((long)(intptr_t)func),
                                     LONG2NUM((long)(intptr_t)data));
    VALUE hook = block_proc_new(tracepoint_call, arg, Qnil, 0);
    /* `TracePoint.__new(flags, proc)`: `TracePoint.new` past the event
     * names (builtins/tracepoint.rb). */
    return BCALLS("__new", tracepoint_class(), 2, UINT2NUM(events), hook);
}

/* CRuby answers Qundef from these two. */
VALUE
rb_tracepoint_enable(VALUE tpval)
{
    BCALL(tracepoint_class(), "enable", tpval, 0);
    return Qundef;
}

VALUE
rb_tracepoint_disable(VALUE tpval)
{
    BCALL(tracepoint_class(), "disable", tpval, 0);
    return Qundef;
}

VALUE
rb_tracepoint_enabled_p(VALUE tpval)
{
    return BCALL(tracepoint_class(), "enabled?", tpval, 0);
}

/*
 * The event of a running hook belongs to the thread, not to one
 * TracePoint (any TracePoint answers for it), so the handle carries
 * nothing: it is the TracePoint it was asked from, and every accessor
 * goes to `Kernel.__tp_attr`, which raises outside a hook as the Ruby
 * accessors do.
 */
static VALUE
tracearg_attr(const char *name)
{
    return BCALLS("__tp_attr", rb_mKernel, 1, ID2SYM(rb_intern(name)));
}

rb_trace_arg_t *
rb_tracearg_from_tracepoint(VALUE tpval)
{
    tracearg_attr("event");
    return (rb_trace_arg_t *)tpval;
}

VALUE
rb_tracearg_event(rb_trace_arg_t *trace_arg)
{
    (void)trace_arg;
    return tracearg_attr("event");
}

rb_event_flag_t
rb_tracearg_event_flag(rb_trace_arg_t *trace_arg)
{
    VALUE flag = BCALLS("__tp_event_flag", rb_mKernel, 1,
                            rb_tracearg_event(trace_arg));
    return NIL_P(flag) ? 0 : NUM2UINT(flag);
}

#define TRACEARG_ATTR(name)                      \
    VALUE rb_tracearg_##name(rb_trace_arg_t *trace_arg) \
    {                                            \
        (void)trace_arg;                         \
        return tracearg_attr(#name);             \
    }
TRACEARG_ATTR(lineno)
TRACEARG_ATTR(path)
TRACEARG_ATTR(parameters)
TRACEARG_ATTR(method_id)
TRACEARG_ATTR(callee_id)
TRACEARG_ATTR(defined_class)
TRACEARG_ATTR(binding)
TRACEARG_ATTR(self)
TRACEARG_ATTR(return_value)
TRACEARG_ATTR(raised_exception)
TRACEARG_ATTR(eval_script)
TRACEARG_ATTR(instruction_sequence)
/* Of the object allocation events, which are not raised. */
TRACEARG_ATTR(object)
#undef TRACEARG_ATTR

/*
 * The frames of the current thread, innermost first: `locations` is
 * `caller_locations(0)`, but with every frame where it is itself (one of
 * an `<internal:...>` source is not moved to its caller's line), and
 * `frames` one `[self, class, binding, iseq]` per entry of it
 * (`Kernel.__debug_frames`). Both are taken when the
 * inspector is opened, as CRuby collects its bindings then.
 */
struct rb_debug_inspector_struct {
    VALUE locations;
    VALUE frames;
};

VALUE
rb_debug_inspector_open(rb_debug_inspector_func_t func, void *data)
{
    rb_debug_inspector_t dc;
    dc.frames = BCALLS("__debug_frames", rb_mKernel, 0);
    dc.locations = BCALLS("__inspector_locations", rb_mKernel, 0);
    return func(&dc, data);
}

VALUE
rb_debug_inspector_backtrace_locations(const rb_debug_inspector_t *dc)
{
    return dc->locations;
}

static VALUE
inspector_frame(const rb_debug_inspector_t *dc, long index, long field)
{
    if (index < 0 || index >= RARRAY_LEN(dc->locations))
        rb_raise(rb_eArgError, "no such frame");
    VALUE frame = rb_ary_entry(dc->frames, index);
    return NIL_P(frame) ? Qnil : rb_ary_entry(frame, field);
}

VALUE
rb_debug_inspector_frame_self_get(const rb_debug_inspector_t *dc, long index)
{
    return inspector_frame(dc, index, 0);
}

VALUE
rb_debug_inspector_frame_class_get(const rb_debug_inspector_t *dc, long index)
{
    return inspector_frame(dc, index, 1);
}

VALUE
rb_debug_inspector_frame_binding_get(const rb_debug_inspector_t *dc, long index)
{
    return inspector_frame(dc, index, 2);
}

/* The frame's body as a `TracePoint::InstructionSequence` (monoruby has
 * no RubyVM::InstructionSequence); nil for a C frame. */
VALUE
rb_debug_inspector_frame_iseq_get(const rb_debug_inspector_t *dc, long index)
{
    VALUE id = inspector_frame(dc, index, 3);
    if (NIL_P(id)) return Qnil;
    VALUE klass = rb_path2class("TracePoint::InstructionSequence");
    return BCALLS("__of_id", klass, 1, id);
}

/* debug.gem's non-MRI build turns a frame's iseq into its realpath
 * through these two. An "rb_iseq_t *" here is the handle object itself
 * (a TracePoint::InstructionSequence, cached per iseq, so it stays the
 * same object while the frame lives). */
typedef struct rb_iseq_struct rb_iseq_t;

const rb_iseq_t *
rb_iseqw_to_iseq(VALUE iseqw)
{
    return (const rb_iseq_t *)iseqw;
}

VALUE
rb_iseq_realpath(const rb_iseq_t *iseq)
{
    if (iseq == NULL) return Qnil;
    return BCALLC("absolute_path", (VALUE)iseq, 0);
}

VALUE
rb_iseq_path(const rb_iseq_t *iseq)
{
    if (iseq == NULL) return Qnil;
    return BCALLC("path", (VALUE)iseq, 0);
}

/* How deep the frame is, counted from the outermost one: only what two
 * depths are relative to each other means anything. */
VALUE
rb_debug_inspector_frame_depth(const rb_debug_inspector_t *dc, long index)
{
    inspector_frame(dc, index, 0);
    return LONG2NUM(RARRAY_LEN(dc->locations) - index);
}

VALUE
rb_debug_inspector_current_depth(void)
{
    VALUE locs = BCALLS("__inspector_locations", rb_mKernel, 0);
    return LONG2NUM(RARRAY_LEN(locs));
}
