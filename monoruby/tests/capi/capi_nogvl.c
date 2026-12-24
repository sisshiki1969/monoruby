/*
 * rb_thread_call_without_gvl's unblock function: Thread#wakeup and a
 * trapped signal run it (a pipe write here), and RUBY_UBF_IO lets the
 * interrupt cut a blocking read short with EINTR. And Ruby run from
 * inside such a call: a Fiddle::Closure it calls, and
 * rb_thread_call_with_gvl. Built against CRuby and against monoruby's
 * layer; tests/capi.rs compares what capi_nogvl.rb prints.
 */
#include <ruby.h>
#include <ruby/thread.h>
#include <errno.h>
#include <stdint.h>
#include <unistd.h>

/* Blocks until the unblock function writes 'A' (EINTR is retried, so a
   signal alone never ends it). */
static void *
blocking_read(void *data)
{
    int rfd = *(int *)data;
    char c = ' ';
    ssize_t r;
    do {
        r = read(rfd, &c, 1);
    } while (r == -1 && errno == EINTR);
    close(rfd);
    return (void *)((r == 1 && c == 'A') ? Qtrue : Qfalse);
}

static void
unblock_write(void *data)
{
    int wfd = *(int *)data;
    char c = 'A';
    ssize_t r;
    do {
        r = write(wfd, &c, 1);
    } while (r == -1 && errno == EINTR);
    close(wfd);
}

/* N.with_ubf: true when the unblock function ended the wait */
static VALUE
n_with_ubf(VALUE self)
{
    int fds[2];
    (void)self;
    if (pipe(fds) == -1)
        rb_sys_fail("pipe");
    return (VALUE)rb_thread_call_without_gvl(blocking_read, &fds[0], unblock_write, &fds[1]);
}

/* A single read: true when it was interrupted (EINTR). */
static void *
read_once(void *data)
{
    int rfd = (int)(size_t)data;
    char c;
    return (void *)((read(rfd, &c, 1) == -1 && errno == EINTR) ? Qtrue : Qfalse);
}

/* N.with_ubf_io: true when the interrupt cut the read short */
static VALUE
n_with_ubf_io(VALUE self)
{
    int fds[2];
    VALUE ret;
    (void)self;
    if (pipe(fds) == -1)
        rb_sys_fail("pipe");
    ret = (VALUE)rb_thread_call_without_gvl(read_once, (void *)(size_t)fds[0], RUBY_UBF_IO, 0);
    close(fds[0]);
    close(fds[1]);
    return ret;
}

/* N.plain(x): no unblock function at all; runs and returns x */
static void *
identity(void *data)
{
    return data;
}

static VALUE
n_plain(VALUE self, VALUE x)
{
    (void)self;
    return (VALUE)rb_thread_call_without_gvl(identity, (void *)x, NULL, NULL);
}

/* N.closure(addr, x, n, ms): without the GVL, call the int (*)(int) at
 * addr n times and then sleep ms; the answers summed up. */
struct closure_call {
    int (*fp)(int);
    int x, n, ms, sum;
};

static void *
closure_region(void *data)
{
    struct closure_call *c = data;
    for (int i = 0; i < c->n; i++)
        c->sum += c->fp(c->x + i);
    if (c->ms)
        usleep(c->ms * 1000);
    return NULL;
}

static VALUE
n_closure(VALUE self, VALUE addr, VALUE x, VALUE n, VALUE ms)
{
    struct closure_call c = {(int (*)(int))(uintptr_t)NUM2ULL(addr), NUM2INT(x), NUM2INT(n), NUM2INT(ms), 0};
    (void)self;
    rb_thread_call_without_gvl(closure_region, &c, NULL, NULL);
    return INT2NUM(c.sum);
}

/* N.with_gvl(n) { |i| .. }: the block's answers, from inside one call
 * without the GVL. */
static int regions_left;

struct with_gvl {
    int i, n;
    VALUE ary;
};

static void *
yield_one(void *data)
{
    struct with_gvl *c = data;
    rb_ary_push(c->ary, rb_yield(INT2NUM(c->i)));
    return c;
}

static void *
with_gvl_region(void *data)
{
    struct with_gvl *c = data;
    for (c->i = 0; c->i < c->n; c->i++) {
        if (rb_thread_call_with_gvl(yield_one, c) != c)
            return NULL;
    }
    regions_left++;
    return NULL;
}

static VALUE
n_with_gvl(VALUE self, VALUE n)
{
    struct with_gvl c = {0, NUM2INT(n), rb_ary_new()};
    (void)self;
    rb_thread_call_without_gvl(with_gvl_region, &c, NULL, NULL);
    RB_GC_GUARD(c.ary);
    return c.ary;
}

/* N.regions_left: how many of those got to their end */
static VALUE
n_regions_left(VALUE self)
{
    (void)self;
    return INT2NUM(regions_left);
}

/* N.has_gvl: outside, without the GVL, with it again, and without */
static void *
has_gvl_inner(void *data)
{
    ((int *)data)[2] = ruby_thread_has_gvl_p();
    return NULL;
}

static void *
has_gvl_region(void *data)
{
    int *r = data;
    r[1] = ruby_thread_has_gvl_p();
    rb_thread_call_with_gvl(has_gvl_inner, r);
    r[3] = ruby_thread_has_gvl_p();
    return NULL;
}

static VALUE
n_has_gvl(VALUE self)
{
    int r[4];
    VALUE a = rb_ary_new();
    (void)self;
    r[0] = ruby_thread_has_gvl_p();
    rb_thread_call_without_gvl(has_gvl_region, r, NULL, NULL);
    for (int i = 0; i < 4; i++)
        rb_ary_push(a, r[i] ? Qtrue : Qfalse);
    return a;
}

/* N.with_gvl_ubf { .. }: the block, and then a blocking read that only the
 * unblock function ends */
static void *
yield_none(void *data)
{
    rb_yield(Qnil);
    return data;
}

static void *
with_gvl_read(void *data)
{
    rb_thread_call_with_gvl(yield_none, NULL);
    return blocking_read(data);
}

static VALUE
n_with_gvl_ubf(VALUE self)
{
    int fds[2];
    (void)self;
    if (pipe(fds) == -1)
        rb_sys_fail("pipe");
    return (VALUE)rb_thread_call_without_gvl(with_gvl_read, &fds[0], unblock_write, &fds[1]);
}

void
Init_capi_nogvl(void)
{
    VALUE m = rb_define_module("CapiNogvl");
    rb_define_module_function(m, "with_ubf", n_with_ubf, 0);
    rb_define_module_function(m, "with_ubf_io", n_with_ubf_io, 0);
    rb_define_module_function(m, "plain", n_plain, 1);
    rb_define_module_function(m, "closure", n_closure, 4);
    rb_define_module_function(m, "with_gvl", n_with_gvl, 1);
    rb_define_module_function(m, "regions_left", n_regions_left, 0);
    rb_define_module_function(m, "has_gvl", n_has_gvl, 0);
    rb_define_module_function(m, "with_gvl_ubf", n_with_gvl_ubf, 0);
}
