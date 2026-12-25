/*
 * Where an exception leaves a foreign call of Fiddle's to.
 *
 * A C function of a C-API extension that Fiddle calls through a pointer can
 * raise. The extension's copy of the C API layer has no `setjmp` frame
 * under such a function, so the call itself is the place to go on from
 * (`landing_layer` in builtins/fiddle.rs). Rust cannot call `setjmp`, hence this file.
 *
 * _setjmp / _longjmp, as in monoruby_capi/src/capi.c: the plain names save
 * the signal mask on macOS.
 */
#include <setjmp.h>

/* Run `f(arg)` with `*landing` set to what `monoruby_leap` takes. 0 when `f`
 * returned, 1 when it was left. */
int
monoruby_land(void (*f)(void *), void *arg, void **landing)
{
    jmp_buf jb;
    *landing = &jb;
    if (_setjmp(jb) != 0)
        return 1;
    f(arg);
    return 0;
}

__attribute__((__noreturn__)) void
monoruby_leap(void *landing)
{
    _longjmp(*(jmp_buf *)landing, 1);
}
