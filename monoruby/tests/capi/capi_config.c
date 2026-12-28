/*
 * ruby/config.h: the names CRuby's configure writes there, built against
 * CRuby's and monoruby's headers and compared (tests/capi.rs). Each
 * entry of MACROS is a name and its expansion, which is the name itself
 * when it is not defined; the conversions of the system types are
 * compared by value.
 */
#include "ruby.h"
#include <sys/resource.h>
#include <time.h>
#include <string.h>
#include <unistd.h>
#include <fcntl.h>
#ifdef HAVE_SYS_SYSMACROS_H
#include <sys/sysmacros.h>
#endif

/* CRuby's configure defines this only for shared builds. Compare the
 * effective value (ruby.c defaults to "lib") while still requiring
 * monoruby's header to supply its own definition. */
#if !defined(MONORUBY_CAPI_RUBY_CONFIG_H) && !defined(LIBDIR_BASENAME)
#define LIBDIR_BASENAME "lib"
#endif

#define CAPI_S1(...) #__VA_ARGS__
#define CAPI_S2(...) CAPI_S1(__VA_ARGS__)
#define E(...) { #__VA_ARGS__, CAPI_S2(__VA_ARGS__) }

static const char *const MACROS[][2] = {
    E(ALWAYS_INLINE(x)),
    E(ATAN2_INF_C99),
    E(BROKEN_BACKTRACE),
    E(BROKEN_CRYPT),
    E(CONSTFUNC(x)),
    E(DEFINE_MCONTEXT_PTR(mc, uc)),
    E(DEPRECATED(x)),
    E(DEPRECATED_BY(n,x)),
    E(DLEXT),
    E(DLEXT_MAXLEN),
    E(ENUM_OVER_INT),
    E(ERRORFUNC(mesg,x)),
    E(FUNC_CDECL(x)),
    E(FUNC_MINIMIZED(x)),
    E(FUNC_UNOPTIMIZED(x)),
    E(GETGROUPS_T),
    E(HAVE_ACOSH),
    E(HAVE_ALLOCA),
    E(HAVE_ALLOCA_H),
    E(HAVE_ARC4RANDOM_BUF),
    E(HAVE_ATAN2F),
    E(HAVE_ATAN2L),
    E(HAVE_ATTRIBUTE_FUNCTION_ALIAS),
    E(HAVE_BACKTRACE),
    E(HAVE_BSD_QSORT_R),
    E(HAVE_BUILTIN___BUILTIN_ADD_OVERFLOW),
    E(HAVE_BUILTIN___BUILTIN_ADD_OVERFLOW_P),
    E(HAVE_BUILTIN___BUILTIN_ALLOCA_WITH_ALIGN),
    E(HAVE_BUILTIN___BUILTIN_ASSUME_ALIGNED),
    E(HAVE_BUILTIN___BUILTIN_BSWAP16),
    E(HAVE_BUILTIN___BUILTIN_BSWAP32),
    E(HAVE_BUILTIN___BUILTIN_BSWAP64),
    E(HAVE_BUILTIN___BUILTIN_CHOOSE_EXPR),
    E(HAVE_BUILTIN___BUILTIN_CHOOSE_EXPR_CONSTANT_P),
    E(HAVE_BUILTIN___BUILTIN_CLZ),
    E(HAVE_BUILTIN___BUILTIN_CLZL),
    E(HAVE_BUILTIN___BUILTIN_CLZLL),
    E(HAVE_BUILTIN___BUILTIN_CONSTANT_P),
    E(HAVE_BUILTIN___BUILTIN_CTZ),
    E(HAVE_BUILTIN___BUILTIN_CTZLL),
    E(HAVE_BUILTIN___BUILTIN_EXPECT),
    E(HAVE_BUILTIN___BUILTIN_MUL_OVERFLOW),
    E(HAVE_BUILTIN___BUILTIN_MUL_OVERFLOW_P),
    E(HAVE_BUILTIN___BUILTIN_POPCOUNT),
    E(HAVE_BUILTIN___BUILTIN_POPCOUNTLL),
    E(HAVE_BUILTIN___BUILTIN_SUB_OVERFLOW),
    E(HAVE_BUILTIN___BUILTIN_SUB_OVERFLOW_P),
    E(HAVE_BUILTIN___BUILTIN_TRAP),
    E(HAVE_BUILTIN___BUILTIN_TYPES_COMPATIBLE_P),
    E(HAVE_CBRT),
    E(HAVE_CHMOD),
    E(HAVE_CHOWN),
    E(HAVE_CHROOT),
    E(HAVE_CLOCKID_T),
    E(HAVE_CLOCK_GETRES),
    E(HAVE_CLOCK_GETTIME),
    E(HAVE_CONST_PAGE_SIZE),
    E(HAVE_COPYFILE_H),
    E(HAVE_COPY_FILE_RANGE),
    E(HAVE_COSH),
    E(HAVE_CRT_EXTERNS_H),
    E(HAVE_DAYLIGHT),
    E(HAVE_DECL_ATOMIC_SIGNAL_FENCE),
    E(HAVE_DECL_GETENV),
    E(HAVE_DECL_SYS_NERR),
    E(HAVE_DEV_T),
    E(HAVE_DIRENT_H),
    E(HAVE_DIRFD),
    E(HAVE_DLADDR),
    E(HAVE_DLOPEN),
    E(HAVE_DL_ITERATE_PHDR),
    E(HAVE_DUP),
    E(HAVE_DUP2),
    E(HAVE_DUP3),
    E(HAVE_EACCESS),
    E(HAVE_ELF_H),
    E(HAVE_ENDGRENT),
    E(HAVE_ERF),
    E(HAVE_EVENTFD),
    E(HAVE_EXECINFO_H),
    E(HAVE_EXECL),
    E(HAVE_EXECLE),
    E(HAVE_EXECV),
    E(HAVE_EXECVE),
    E(HAVE_EXPLICIT_BZERO),
    E(HAVE_FCHDIR),
    E(HAVE_FCHMOD),
    E(HAVE_FCHOWN),
    E(HAVE_FCNTL),
    E(HAVE_FCNTL_H),
    E(HAVE_FCOPYFILE),
    E(HAVE_FDATASYNC),
    E(HAVE_FDOPENDIR),
    E(HAVE_FFS),
    E(HAVE_FGETATTRLIST),
    E(HAVE_FLOAT_H),
    E(HAVE_FLOCK),
    E(HAVE_FMOD),
    E(HAVE_FORK),
    E(HAVE_FSTATAT),
    E(HAVE_FSYNC),
    E(HAVE_FTRUNCATE),
    E(HAVE_FTRUNCATE64),
    E(HAVE_FUNC_WEAK),
    E(HAVE_GCC_ATOMIC_BUILTINS),
    E(HAVE_GCC_ATOMIC_BUILTINS_64),
    E(HAVE_GCC_SYNC_BUILTINS),
    E(HAVE_GETATTRLIST),
    E(HAVE_GETCONTEXT),
    E(HAVE_GETCWD),
    E(HAVE_GETEGID),
    E(HAVE_GETENTROPY),
    E(HAVE_GETEUID),
    E(HAVE_GETGID),
    E(HAVE_GETGRNAM),
    E(HAVE_GETGRNAM_R),
    E(HAVE_GETGROUPS),
    E(HAVE_GETLOGIN),
    E(HAVE_GETLOGIN_R),
    E(HAVE_GETPGID),
    E(HAVE_GETPGRP),
    E(HAVE_GETPPID),
    E(HAVE_GETPRIORITY),
    E(HAVE_GETPWNAM),
    E(HAVE_GETPWNAM_R),
    E(HAVE_GETPWUID),
    E(HAVE_GETPWUID_R),
    E(HAVE_GETRANDOM),
    E(HAVE_GETRESGID),
    E(HAVE_GETRESUID),
    E(HAVE_GETRLIMIT),
    E(HAVE_GETSID),
    E(HAVE_GETTIMEOFDAY),
    E(HAVE_GETUID),
    E(HAVE_GID_T),
    E(HAVE_GMTIME_R),
    E(HAVE_GNU_QSORT_R),
    E(HAVE_GRP_H),
    E(HAVE_HYPOT),
    E(HAVE_INITGROUPS),
    E(HAVE_INT128_T),
    E(HAVE_INT16_T),
    E(HAVE_INT32_T),
    E(HAVE_INT64_T),
    E(HAVE_INT8_T),
    E(HAVE_INTPTR_T),
    E(HAVE_INTTYPES_H),
    E(HAVE_IOCTL),
    E(HAVE_ISFINITE),
    E(HAVE_ISSETUGID),
    E(HAVE_KILL),
    E(HAVE_KILLPG),
    E(HAVE_LANGINFO_H),
    E(HAVE_LCHMOD),
    E(HAVE_LCHOWN),
    E(HAVE_LGAMMA_R),
    E(HAVE_LIMITS_H),
    E(HAVE_LINK),
    E(HAVE_LLABS),
    E(HAVE_LOCALE_H),
    E(HAVE_LOCKF),
    E(HAVE_LOG2),
    E(HAVE_LONG_LONG),
    E(HAVE_LSTAT),
    E(HAVE_LUTIMES),
    E(HAVE_MACH_MACH_INIT_H),
    E(HAVE_MACH_MACH_PORT_H),
    E(HAVE_MACH_O_LOADER_H),
    E(HAVE_MACH_TASK_EXCEPTION_PORTS),
    E(HAVE_MACH_TASK_H),
    E(HAVE_MALLOC_H),
    E(HAVE_MALLOC_MALLOC_H),
    E(HAVE_MALLOC_SIZE),
    E(HAVE_MALLOC_TRIM),
    E(HAVE_MALLOC_USABLE_SIZE),
    E(HAVE_MBLEN),
    E(HAVE_MEMALIGN),
    E(HAVE_MEMMEM),
    E(HAVE_MEMMOVE),
    E(HAVE_MEMRCHR),
    E(HAVE_MEMSET_S),
    E(HAVE_MKFIFO),
    E(HAVE_MKNOD),
    E(HAVE_MKTIME),
    E(HAVE_MMAP),
    E(HAVE_MODE_T),
    E(HAVE_MREMAP),
    E(HAVE_NAN),
    E(HAVE_NEXTAFTER),
    E(HAVE_NULLPTR),
    E(HAVE_OFF_T),
    E(HAVE_OPENAT),
    E(HAVE_PCLOSE),
    E(HAVE_PID_T),
    E(HAVE_PIPE),
    E(HAVE_PIPE2),
    E(HAVE_POLL),
    E(HAVE_POPEN),
    E(HAVE_POSIX_FADVISE),
    E(HAVE_POSIX_MADVISE),
    E(HAVE_POSIX_MEMALIGN),
    E(HAVE_PPOLL),
    E(HAVE_PREAD),
    E(HAVE_PTHREAD_ATTR_GETGUARDSIZE),
    E(HAVE_PTHREAD_ATTR_GETSTACK),
    E(HAVE_PTHREAD_ATTR_SETINHERITSCHED),
    E(HAVE_PTHREAD_CONDATTR_SETCLOCK),
    E(HAVE_PTHREAD_GETATTR_NP),
    E(HAVE_PTHREAD_GET_STACKADDR_NP),
    E(HAVE_PTHREAD_GET_STACKSIZE_NP),
    E(HAVE_PTHREAD_H),
    E(HAVE_PTHREAD_SETNAME_NP),
    E(HAVE_PTHREAD_SIGMASK),
    E(HAVE_PWD_H),
    E(HAVE_PWRITE),
    E(HAVE_QSORT_R),
    E(HAVE_RB_FD_INIT),
    E(HAVE_READLINK),
    E(HAVE_REALPATH),
    E(HAVE_RLIM_T),
    E(HAVE_ROUND),
    E(HAVE_SCHED_GETAFFINITY),
    E(HAVE_SCHED_YIELD),
    E(HAVE_SEEKDIR),
    E(HAVE_SENDFILE),
    E(HAVE_SETCONTEXT),
    E(HAVE_SETEGID),
    E(HAVE_SETENV),
    E(HAVE_SETEUID),
    E(HAVE_SETGID),
    E(HAVE_SETGROUPS),
    E(HAVE_SETPGID),
    E(HAVE_SETPGRP),
    E(HAVE_SETREGID),
    E(HAVE_SETRESGID),
    E(HAVE_SETRESUID),
    E(HAVE_SETREUID),
    E(HAVE_SETRGID),
    E(HAVE_SETRLIMIT),
    E(HAVE_SETRUID),
    E(HAVE_SETSID),
    E(HAVE_SETUID),
    E(HAVE_SHUTDOWN),
    E(HAVE_SIGACTION),
    E(HAVE_SIGALTSTACK),
    E(HAVE_SIGNBIT),
    E(HAVE_SIGPROCMASK),
    E(HAVE_SIG_T),
    E(HAVE_SINH),
    E(HAVE_SNPRINTF),
    E(HAVE_SSIZE_T),
    E(HAVE_STATX),
    E(HAVE_STDALIGN_H),
    E(HAVE_STDATOMIC_H),
    /* HAVE_STDBOOL_H is left out: whether configure writes it depends on
     * the autoconf that generated it (CRuby 4.0.9 built from the release
     * tarball has it, ruby/setup-ruby's prebuilt 4.0.9 does not). */
    E(HAVE_STDINT_H),
    E(HAVE_STDIO_H),
    E(HAVE_STDLIB_H),
    E(HAVE_STMT_AND_DECL_IN_EXPR),
    E(HAVE_STRCHR),
    E(HAVE_STRERROR),
    E(HAVE_STRINGS_H),
    E(HAVE_STRING_H),
    E(HAVE_STRLCAT),
    E(HAVE_STRLCPY),
    E(HAVE_STRSTR),
    E(HAVE_STRUCT_STATX_STX_BTIME),
    E(HAVE_STRUCT_STAT_ST_ATIM),
    E(HAVE_STRUCT_STAT_ST_ATIMESPEC),
    E(HAVE_STRUCT_STAT_ST_BIRTHTIMESPEC),
    E(HAVE_STRUCT_STAT_ST_BLKSIZE),
    E(HAVE_STRUCT_STAT_ST_BLOCKS),
    E(HAVE_STRUCT_STAT_ST_CTIM),
    E(HAVE_STRUCT_STAT_ST_CTIMESPEC),
    E(HAVE_STRUCT_STAT_ST_MTIM),
    E(HAVE_STRUCT_STAT_ST_MTIMESPEC),
    E(HAVE_STRUCT_STAT_ST_RDEV),
    E(HAVE_STRUCT_TIMESPEC),
    E(HAVE_STRUCT_TIMEVAL),
    E(HAVE_STRUCT_TIMEZONE),
    E(HAVE_STRUCT_TM_TM_GMTOFF),
    E(HAVE_STRUCT_TM_TM_ZONE),
    E(HAVE_SYMLINK),
    E(HAVE_SYSCALL),
    E(HAVE_SYSCALL_H),
    E(HAVE_SYSCONF),
    E(HAVE_SYSTEM),
    E(HAVE_SYS_ATTR_H),
    E(HAVE_SYS_EPOLL_H),
    E(HAVE_SYS_EVENTFD_H),
    E(HAVE_SYS_EVENT_H),
    E(HAVE_SYS_FCNTL_H),
    E(HAVE_SYS_FILE_H),
    E(HAVE_SYS_IOCTL_H),
    E(HAVE_SYS_PARAM_H),
    E(HAVE_SYS_PRCTL_H),
    E(HAVE_SYS_RANDOM_H),
    E(HAVE_SYS_RESOURCE_H),
    E(HAVE_SYS_SELECT_H),
    E(HAVE_SYS_SENDFILE_H),
    E(HAVE_SYS_SOCKET_H),
    E(HAVE_SYS_STAT_H),
    E(HAVE_SYS_SYSCALL_H),
    E(HAVE_SYS_SYSMACROS_H),
    E(HAVE_SYS_TIMES_H),
    E(HAVE_SYS_TIME_H),
    E(HAVE_SYS_TYPES_H),
    E(HAVE_SYS_UIO_H),
    E(HAVE_SYS_USER_H),
    E(HAVE_SYS_WAIT_H),
    E(HAVE_TANH),
    E(HAVE_TELLDIR),
    E(HAVE_TGAMMA),
    E(HAVE_TIMEGM),
    E(HAVE_TIMER_CREATE),
    E(HAVE_TIMER_SETTIME),
    E(HAVE_TIMES),
    E(HAVE_TIME_H),
    E(HAVE_TIME_T),
    E(HAVE_TM_ZONE),
    E(HAVE_TRUNCATE),
    E(HAVE_TRUNCATE64),
    E(HAVE_TYPEOF),
    E(HAVE_TZSET),
    E(HAVE_UCONTEXT_H),
    E(HAVE_UID_T),
    E(HAVE_UINT128_T),
    E(HAVE_UINT16_T),
    E(HAVE_UINT32_T),
    E(HAVE_UINT64_T),
    E(HAVE_UINT8_T),
    E(HAVE_UINTPTR_T),
    E(HAVE_UMASK),
    E(HAVE_UNISTD_H),
    E(HAVE_UNSETENV),
    E(HAVE_UTIMENSAT),
    E(HAVE_UTIMES),
    E(HAVE_UTIME_H),
    E(HAVE_VA_ARGS_MACRO),
    E(HAVE_VFORK),
    E(HAVE_WAIT4),
    E(HAVE_WAITPID),
    E(HAVE_WCHAR_H),
    E(HAVE_WORKING_FORK),
    E(HAVE_WORKING_VFORK),
    E(HAVE_WRITEV),
    E(HAVE_X86INTRIN_H),
    E(HAVE__ALIGNOF),
    E(HAVE__BOOL),
    E(HAVE__LONGJMP),
    E(HAVE__SC_CLK_TCK),
    E(HAVE__SETJMP),
    E(HAVE___BUILTIN_UNREACHABLE),
    E(HAVE___COSPI),
    E(HAVE___SINPI),
    E(INCLUDE_RUBY_CONFIG_H),
    E(IOCTL_REQ_TYPE),
    E(LIBDIR_BASENAME),
    E(MAYBE_UNUSED(x)),
    E(NEGATIVE_TIME_T),
    E(NOINLINE(x)),
    E(NORETURN(x)),
    E(NO_ADDRESS_SAFETY_ANALYSIS(x)),
    E(NO_SANITIZE(san, x)),
    E(NO_SANITIZE_ADDRESS(x)),
    E(POSIX_SIGNAL),
    E(PRI_64_PREFIX),
    E(PRI_CLOCKID_PREFIX),
    E(PRI_DEVT_PREFIX),
    E(PRI_GIDT_PREFIX),
    E(PRI_LL_PREFIX),
    E(PRI_MODET_PREFIX),
    E(PRI_OFFT_PREFIX),
    E(PRI_PIDT_PREFIX),
    E(PRI_PTRDIFF_PREFIX),
    E(PRI_PTR_PREFIX),
    E(PRI_RLIM_PREFIX),
    E(PRI_SIZE_PREFIX),
    E(PRI_TIMET_PREFIX),
    E(PRI_UIDT_PREFIX),
    E(PUREFUNC(x)),
    E(RBIMPL_ATTR_PACKED_STRUCT_BEGIN()),
    E(RBIMPL_ATTR_PACKED_STRUCT_END()),
    E(RB_THREAD_LOCAL_SPECIFIER),
    E(RSHIFT(x,y)),
    E(RUBY_ALIAS_FUNCTION(prot, name, args)),
    E(RUBY_ALIAS_FUNCTION_TYPE(type, prot, name, args)),
    E(RUBY_ALIAS_FUNCTION_VOID(prot, name, args)),
    E(RUBY_FUNCTION_NAME_STRING),
    E(RUBY_FUNC_EXPORTED),
    E(RUBY_FUNC_NONNULL(n,x)),
    E(RUBY_JMP_BUF),
    E(RUBY_LONGJMP(env,val)),
    E(RUBY_SETJMP(env)),
    E(SET_ANOTHER_THREAD_NAME(thid,name)),
    E(SET_CURRENT_THREAD_NAME(name)),
    E(SIGNEDNESS_OF_CLOCKID_T),
    E(SIGNEDNESS_OF_DEV_T),
    E(SIGNEDNESS_OF_GID_T),
    E(SIGNEDNESS_OF_MODE_T),
    E(SIGNEDNESS_OF_OFF_T),
    E(SIGNEDNESS_OF_PID_T),
    E(SIGNEDNESS_OF_RLIM_T),
    E(SIGNEDNESS_OF_TIME_T),
    E(SIGNEDNESS_OF_UID_T),
    E(SIZEOF_CLOCK_T),
    E(SIZEOF_DEV_T),
    E(SIZEOF_DOUBLE),
    E(SIZEOF_FLOAT),
    E(SIZEOF_INT),
    E(SIZEOF_INT128_T),
    E(SIZEOF_INT16_T),
    E(SIZEOF_INT32_T),
    E(SIZEOF_INT64_T),
    E(SIZEOF_INT8_T),
    E(SIZEOF_INTPTR_T),
    E(SIZEOF_LONG),
    E(SIZEOF_LONG_LONG),
    E(SIZEOF_OFF_T),
    E(SIZEOF_PTRDIFF_T),
    E(SIZEOF_SHORT),
    E(SIZEOF_SIZE_T),
    E(SIZEOF_SSIZE_T),
    E(SIZEOF_STRUCT_STAT_ST_BLOCKS),
    E(SIZEOF_STRUCT_STAT_ST_DEV),
    E(SIZEOF_STRUCT_STAT_ST_INO),
    E(SIZEOF_STRUCT_STAT_ST_RDEV),
    E(SIZEOF_STRUCT_STAT_ST_SIZE),
    E(SIZEOF_STRUCT_TIMEVAL_TV_SEC),
    E(SIZEOF_TIME_T),
    E(SIZEOF_UINT128_T),
    E(SIZEOF_UINT16_T),
    E(SIZEOF_UINT32_T),
    E(SIZEOF_UINT64_T),
    E(SIZEOF_UINT8_T),
    E(SIZEOF_UINTPTR_T),
    E(SIZEOF_VOIDP),
    E(SIZEOF___INT128),
    E(SIZEOF___INT64),
    E(SOEXT),
    E(STACK_GROW_DIRECTION),
    E(STDC_HEADERS),
    E(USE_COPY_FILE_RANGE),
    E(USE_ELF),
    E(USE_UNALIGNED_MEMBER_ACCESS),
    E(USE___BUILTIN_ADD_OVERFLOW_LONG_LONG),
    E(USE___BUILTIN_MUL_OVERFLOW_LONG_LONG),
    E(USE___BUILTIN_SUB_OVERFLOW_LONG_LONG),
    E(WARNINGFUNC(mesg,x)),
    E(WARN_UNUSED_RESULT(x)),
    E(WEAK(x)),
    E(_ALL_SOURCE),
    E(_DARWIN_C_SOURCE),
    E(_GNU_SOURCE),
    E(_HPUX_ALT_XOPEN_SOCKET_API),
    E(_NETBSD_SOURCE),
    E(_OPENBSD_SOURCE),
    E(_POSIX_PTHREAD_SEMANTICS),
    E(_REENTRANT),
    E(_TANDEM_SOURCE),
    E(_THREAD_SAFE),
    E(__EXTENSIONS__),
    E(__STDC_WANT_IEC_60559_ATTRIBS_EXT__),
    E(__STDC_WANT_IEC_60559_BFP_EXT__),
    E(__STDC_WANT_IEC_60559_DFP_EXT__),
    E(__STDC_WANT_IEC_60559_EXT__),
    E(__STDC_WANT_IEC_60559_FUNCS_EXT__),
    E(__STDC_WANT_IEC_60559_TYPES_EXT__),
    E(__STDC_WANT_LIB_EXT2__),
    E(__STDC_WANT_MATH_SPEC_FUNCS__),
    E(int128_t),
    E(rb_clockid_t),
    E(rb_dev_t),
    E(rb_gid_t),
    E(rb_mode_t),
    E(rb_off_t),
    E(rb_pid_t),
    E(rb_rlim_t),
    E(rb_time_t),
    E(rb_uid_t),
    E(restrict),
    E(uint128_t),
    E(vfork),
};

static VALUE
macros(VALUE self)
{
    VALUE hash = rb_hash_new();
    for (size_t i = 0; i < sizeof(MACROS) / sizeof(MACROS[0]); i++) {
        if (strcmp(MACROS[i][0], MACROS[i][1]) != 0) {
            rb_hash_aset(hash, rb_str_new_cstr(MACROS[i][0]), rb_str_new_cstr(MACROS[i][1]));
        }
    }
    return hash;
}

static VALUE
platform(VALUE self)
{
    return rb_str_new_cstr(RUBY_PLATFORM);
}

/* The rb_*_t types: size, signedness, and their Integer conversions both
 * ways. */
static VALUE
conversions(VALUE self)
{
    VALUE a = rb_ary_new();
#define SIGNED_P(t) (((t)-1) < (t)0)
#define CAPI_TYPE(t) rb_ary_push(a, rb_ary_new_from_args(3, rb_str_new_cstr(#t), INT2FIX(sizeof(t)), SIGNED_P(t) ? Qtrue : Qfalse))
    CAPI_TYPE(rb_pid_t);
    CAPI_TYPE(rb_uid_t);
    CAPI_TYPE(rb_gid_t);
    CAPI_TYPE(rb_time_t);
    CAPI_TYPE(rb_dev_t);
    CAPI_TYPE(rb_mode_t);
    CAPI_TYPE(rb_rlim_t);
    CAPI_TYPE(rb_off_t);
    CAPI_TYPE(rb_clockid_t);
    CAPI_TYPE(GETGROUPS_T);
    CAPI_TYPE(IOCTL_REQ_TYPE);
    rb_ary_push(a, PIDT2NUM((rb_pid_t)-2));
    rb_ary_push(a, UIDT2NUM((rb_uid_t)-1));
    rb_ary_push(a, GIDT2NUM((rb_gid_t)-1));
    rb_ary_push(a, TIMET2NUM((rb_time_t)-5));
    rb_ary_push(a, DEVT2NUM((rb_dev_t)-1));
    rb_ary_push(a, MODET2NUM((rb_mode_t)0755));
    rb_ary_push(a, RLIM2NUM((rb_rlim_t)RLIM_INFINITY));
    rb_ary_push(a, OFFT2NUM((rb_off_t)-1));
    rb_ary_push(a, CLOCKID2NUM((rb_clockid_t)CLOCK_MONOTONIC));
    rb_ary_push(a, PIDT2NUM(NUM2PIDT(INT2FIX(-3))));
    rb_ary_push(a, UIDT2NUM(NUM2UIDT(INT2FIX(1000))));
    rb_ary_push(a, GIDT2NUM(NUM2GIDT(INT2FIX(1001))));
    rb_ary_push(a, TIMET2NUM(NUM2TIMET(LONG2NUM(1700000000L))));
    rb_ary_push(a, DEVT2NUM(NUM2DEVT(INT2FIX(2049))));
    rb_ary_push(a, MODET2NUM(NUM2MODET(INT2FIX(0644))));
    rb_ary_push(a, RLIM2NUM(NUM2RLIM(INT2FIX(1024))));
    rb_ary_push(a, OFFT2NUM(NUM2OFFT(LL2NUM(-(1LL << 40)))));
    rb_ary_push(a, CLOCKID2NUM(NUM2CLOCKID(INT2FIX(1))));
    rb_ary_push(a, ULONG2NUM((unsigned long)NUM2IOCTLREQ(INT2FIX(0x5401))));
    return a;
}

/* The attribute macros, used as an extension uses them. */
NOINLINE(static int capi_noinline(int x));
static int capi_noinline(int x) { return x + 1; }
ALWAYS_INLINE(static int capi_inline(int x));
static inline int capi_inline(int x) { return x * 2; }
CONSTFUNC(static int capi_const(int x));
static int capi_const(int x) { return x - 1; }
PUREFUNC(static size_t capi_pure(const char *s));
static size_t capi_pure(const char *s) { return strlen(s); }
WARN_UNUSED_RESULT(static int capi_result(void));
static int capi_result(void) { return 7; }
NORETURN(static void capi_raise(VALUE klass));
static void capi_raise(VALUE klass) { rb_raise(klass, "from a NORETURN function"); }

static VALUE
attributes(VALUE self, VALUE raise)
{
    MAYBE_UNUSED(int unused) = 0;
    if (RTEST(raise)) capi_raise(rb_eRuntimeError);
    return rb_ary_new_from_args(5, INT2FIX(capi_noinline(1)), INT2FIX(capi_inline(2)),
                                INT2FIX(capi_const(3)), SIZET2NUM(capi_pure("four")),
                                INT2FIX(capi_result()));
}

/* What a HAVE_* promises has its declaration: ruby.h comes first, so the
 * feature-test macros above are in force for the system headers. */
static VALUE
declared(VALUE self)
{
    VALUE a = rb_ary_new();
#ifdef HAVE_MEMRCHR
    const char *s = "a/b/c";
    rb_ary_push(a, LONG2NUM((const char *)memrchr(s, '/', 5) - s));
#endif
#ifdef HAVE_PIPE2
    int fds[2];
    if (pipe2(fds, O_CLOEXEC) == 0) {
        rb_ary_push(a, (fcntl(fds[0], F_GETFD) & FD_CLOEXEC) ? Qtrue : Qfalse);
        close(fds[0]);
        close(fds[1]);
    }
#endif
#ifdef HAVE_GETRESUID
    uid_t r, e, s2;
    rb_ary_push(a, getresuid(&r, &e, &s2) == 0 && e == geteuid() ? Qtrue : Qfalse);
#endif
#ifdef HAVE_SYS_SYSMACROS_H
    rb_ary_push(a, UINT2NUM(major(makedev(8, 1))));
#endif
    return a;
}

void
Init_capi_config(void)
{
    VALUE m = rb_define_module("CapiConfig");
    rb_define_module_function(m, "macros", macros, 0);
    rb_define_module_function(m, "platform", platform, 0);
    rb_define_module_function(m, "conversions", conversions, 0);
    rb_define_module_function(m, "attributes", attributes, 1);
    rb_define_module_function(m, "declared", declared, 0);
}
