//! Zero-start, seven-bit existence search for the Ruby JIT. The ordinary
//! Entry tries only ONE position. This wrapper must exhaust every legal
//! start (including end-of-string) before it can answer false.
//!
//! The wrapper is in the same code area as Entry. It embeds no pointers
//! into a Matcher, a program body, the Ruby heap or a particular VM.

use super::*;
use crate::matcher::Matcher;
use std::mem::size_of;

/// Arguments: the owner, the first byte of a live ASCII slice and its
/// length. Return 1/0 for yes/no, -1 to restart in Naraku, -2 if disabled,
/// -3 for a deliberate Naraku search (no failed speculation).
pub(super) type Predicate = unsafe extern "C" fn(&Matcher, *const u8, usize) -> i64;

// Null caps skips group stores and undo records. Only Ctx and one word
// for SysV call alignment are needed here.
const CTX_END: i32 = size_of::<Ctx>() as i32;
const FRAME: i32 = CTX_END + 8;
const _: () = assert!(FRAME % 16 == 8 && FRAME > 8192 && FRAME < 12288);

/// Includes both return addresses.
pub(crate) const STACK_BYTES: i32 = FRAME + 16;

pub(super) fn emit(
    jit: &mut JitMemory,
    entry: DestLabel,
    filter: &Filter,
    probe: Option<&RunProbe>,
) -> DestLabel {
    let predicate = jit.label();
    let short = jit.label();
    let init = jit.label();
    let disabled = jit.label();
    let done = jit.label();
    let anchored = matches!(filter, Filter::BeginString);
    let runs = Matcher::RUNS;
    let long_runs = Matcher::LONG_RUNS;
    let long_off = Matcher::LONG_OFF;
    jit.bind_label(predicate.clone());
    if let Some(probe) = probe {
        // Only the Ruby JIT calls this entry, after its seven-bit guard.
        // Route before charging the call to the JIT's bailout profile.
        let normal = jit.label();
        let table = jit.label();
        monoasm! { &mut *jit,
            cmpq rdx, (RUN_THRESHOLD);
            jb normal;
            lea r10, [rip + table];
            movzxb rax, [rsi];
            cmpb [r10 + rax], 0;
        }
        if probe.anchored {
            // Keep cheap failures inline. For the rest of the prefix,
            // use the existing class mask. Preserve all three arguments
            // and align the SysV stack before the call.
            for pos in 1..RUN_PREFIX {
                monoasm! { &mut *jit,
                    je normal;
                    movzxb rax, [rsi + (pos)];
                    cmpb [r10 + rax], 0;
                }
            }
            monoasm! { &mut *jit,
                je normal;
                subq rsp, 24;
                movq [rsp], rdi;
                movq [rsp + 8], rsi;
                movq [rsp + 16], rdx;
                movq rax, (Matcher::predicate_run_prefix);
                call rax;
                movq rdi, [rsp];
                movq rsi, [rsp + 8];
                movq rdx, [rsp + 16];
                addq rsp, 24;
                testq rax, rax;
                je normal;
            }
        } else {
            monoasm! { &mut *jit, jne normal; }
        }
        monoasm! { &mut *jit,
            movq rax, (-3);
            ret;
        }
        jit.bind_label(table);
        jit.emit(&probe.table.map(u8::from)[..128]);
        jit.bind_label(normal);
    }
    monoasm! { &mut *jit,
        cmpq rdx, (TINY_SEARCH);
        jbe  short;
        cmpb [rdi + (long_off)], 0;
        jne  disabled;
        lea  rcx, [rdi + (long_runs)];
        jmp  init;
    short:
        lea  rcx, [rdi + (runs)];
    init:
        // Same relaxed load/store as Matcher::jit_ran. An aligned word,
        // shared across interpreters, is only an approximate profile.
        movl rax, [rcx];
        addl rax, 1;
        movl [rcx], rax;
    }
    if !anchored {
        // Reuse the lock, bounded prefix probe, budget and current-body
        // prefilter of search_hybrid, including its candidate cap.
        let tiny = jit.label();
        monoasm! { &mut *jit,
            cmpq rdx, (TINY_SEARCH);
            jbe  tiny;
            movq rax, (Matcher::predicate_long);
            jmp  rax;
        tiny:
        }
    }

    // See Code::new_ctx. Probe each page before crossing it. No C call,
    // GC or Ruby transition while the scratch area is live.
    monoasm! { &mut *jit,
        subq rsp, 4096;
        movq [rsp], rax;
        subq rsp, 4096;
        movq [rsp], rax;
        subq rsp, (FRAME - 8192);
        movq rdi, rsp;
        movq rax, (8192);
        cmpq rdx, rax;
        cmovbq rax, rdx;
        salq rax, 4;
        addq rax, 256;
        movq rcx, (1 << 17);
        cmpq rax, rcx;
        cmovaq rax, rcx;
        movq [rdi + (BUDGET)], rax;
        movq [rdi + (GSTART)], 0;
        lea  rax, [rdi + (CTX_END)];
        movq [rdi + (LIMIT)], rax;
        xorq rcx, rcx;
    }
    if anchored {
        monoasm! { &mut *jit,
            xorq r8, r8;
            call entry;
        }
    } else {
        let scan = jit.label();
        let advance = jit.label();
        let miss = jit.label();
        let table = jit.label();
        jit.bind_label(scan.clone());
        if let Filter::Table(t) = filter {
            let try_at = jit.label();
            monoasm! { &mut *jit,
                cmpq rcx, rdx;
            }
            if t[256] {
                monoasm! { &mut *jit, je try_at; }
            } else {
                monoasm! { &mut *jit, je miss; }
            }
            monoasm! { &mut *jit,
                movzxb rax, [rsi + rcx];
                lea  r10, [rip + table];
                cmpb [r10 + rax], 0;
                je   advance;
            try_at:
            }
        }
        // Entry leaves the subject and length in r8/r9, the context in
        // rdi and the attempted position in ctx.start. All bytes here
        // are ASCII, so every byte is a character boundary.
        monoasm! { &mut *jit,
            xorq r8, r8;
            call entry;
            testq rax, rax;
            jne  done;
            movq rcx, [rdi + (START)];
            movq rsi, r8;
            movq rdx, r9;
        advance:
            addq rcx, 1;
            cmpq rcx, rdx;
            jbe  scan;
        miss:
            xorq rax, rax;
            jmp  done;
        }
        if let Filter::Table(t) = filter {
            jit.bind_label(table);
            jit.emit(&t[..128].iter().map(|&b| b as u8).collect::<Vec<_>>());
        }
    }
    monoasm! { &mut *jit,
    done:
        addq rsp, (FRAME);
        ret;
    disabled:
        movq rax, (-2);
        ret;
    }
    predicate
}
