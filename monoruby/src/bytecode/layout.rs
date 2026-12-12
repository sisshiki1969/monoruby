//! Where the interpreter and the JIT keep their caches and profiles inside
//! the bytecode, as byte offsets from the start of an instruction.
//!
//! An instruction is two little-endian `u64` words ([`super::Bytecode`]:
//! `op1`, then `op2`). Machine code reads and writes these fields
//! directly, so the offsets are needed in four places: the x86-64 and
//! aarch64 interpreters, the JIT, and the Rust accessors. They are all
//! defined here.
//!
//! The aarch64 interpreter addresses an instruction from its start (`PC`).
//! The x86-64 interpreter's `r13` already points one instruction further
//! on, so it reads a field at `[r13 - (BC_SIZE - OFFSET)]`, or
//! `[r13 + (OFFSET - BC_SIZE)]` for a field of the following
//! [`Opcode::InlineCache`](super::Opcode::InlineCache).
//!
//! The conditional-branch counters ([`super::BRANCH_TAKEN_COUNT`],
//! [`super::BRANCH_NOT_TAKEN_COUNT`]) live in the second word too and are
//! defined next to the branch profile.

/// The size of one instruction in bytes.
pub const BC_SIZE: i32 = 16;

// ---- every instruction -------------------------------------------------

/// The opcode byte (`op1` bits 55:48, [`super::Bytecode::op`]).
pub const OPCODE_BYTE: i32 = 6;
/// The profile byte (`op1` bits 63:56, [`super::Bytecode::opcode_sub`]),
/// where the `OPCODE_SUB_*` bits are `or`ed in.
pub const OPCODE_SUB_BYTE: i32 = 7;
/// The second word (`op2`): the instruction's own cache, for those that
/// keep one there. Instance-, global- and class-variable sites keep their
/// site cache here ([`super::BytecodePtr::cache_word_addr`]).
pub const CACHE_WORD: i32 = 8;

// ---- operand-class profile (binary / unary operators, `[]`, `[]=`) ----

/// The class (`u32` `ClassId`, 0 while empty) of the receiver / left
/// operand last seen ([`super::Bytecode::classid1`]).
pub const CACHED_CLASS1: i32 = 8;
/// The class of the right operand last seen ([`super::Bytecode::classid2`]).
pub const CACHED_CLASS2: i32 = 12;

// ---- `LoopStart` -------------------------------------------------------

/// The `u32` iteration counter toward the loop JIT threshold.
pub const LOOP_COUNTER: i32 = 0;
/// The compiled loop's entry: 0 = not compiled yet, 1 = the compile bailed,
/// otherwise the code address (written by `jit_compile_loop`).
pub const LOOP_JIT_ENTRY: i32 = 8;

// ---- the send family (`SendSimple` .. `Yield`) and its inline cache ----

/// `u32` `CallSiteId`.
pub const SEND_CALLSITE_ID: i32 = 0;
/// `u16` slot that takes the result (0: none).
pub const SEND_RET: i32 = 4;
/// `u16` number of positional arguments.
pub const SEND_POS_NUM: i32 = 8;
/// `u16` slot of the first argument.
pub const SEND_ARG: i32 = 10;
/// `u16` slot of the receiver.
pub const SEND_RECV: i32 = 12;
/// The method inline cache, in the `InlineCache` instruction that follows
/// every send-family instruction: the cached `u32` `FuncId` (0 = the site
/// resolved to `method_missing`), in that instruction's `op1` low half.
pub const IC_FUNCID: i32 = BC_SIZE;
/// The cached receiver `u32` `ClassId` (0: nothing cached).
pub const IC_CLASS: i32 = BC_SIZE + 8;
/// The class version the cache entry was filled under.
pub const IC_VERSION: i32 = BC_SIZE + 12;
/// A send-family instruction and its `InlineCache` together.
pub const SEND_LEN: i32 = 2 * BC_SIZE;

#[cfg(test)]
mod tests {
    use super::super::*;
    use super::*;

    fn field<const N: usize>(bc: &[Bytecode], offset: i32) -> [u8; N] {
        // SAFETY: `bc` is a slice of `#[repr(C)]` two-`u64` instructions;
        // the read stays inside it.
        let p = unsafe { (bc.as_ptr() as *const u8).add(offset as usize) };
        unsafe { std::ptr::read_unaligned(p as *const [u8; N]) }
    }

    #[test]
    fn offsets_match_the_rust_accessors() {
        assert_eq!(std::mem::size_of::<Bytecode>(), BC_SIZE as usize);
        let class = |n: u32| ClassId::from(n).unwrap();
        // A send followed by its inline cache, filled as the interpreter
        // fills it.
        let op1 =
            (Opcode::Send.u16() as u64) << 48 | 0x5a_u64 << 56 | 0x0007_u64 << 32 | 0x1234_5678;
        let send = Bytecode::from_u64(op1, 3 << 32 | 2 << 16 | 1);
        let ic = Bytecode::from_with_class_and_version(
            (Opcode::InlineCache.u16() as u64) << 48 | 0x99,
            Some(class(0x42)),
            0xdead_beef,
        );
        let bc = [send, ic];
        let pc = BytecodePtr::from_bc(&bc[0]);
        assert_eq!(field::<1>(&bc, OPCODE_BYTE)[0], Opcode::Send.u8());
        assert_eq!(field::<1>(&bc, OPCODE_SUB_BYTE)[0], pc.opcode_sub());
        assert_eq!(pc.opcode_sub(), 0x5a);
        assert_eq!(
            u32::from_le_bytes(field(&bc, SEND_CALLSITE_ID)),
            0x1234_5678
        );
        assert_eq!(u16::from_le_bytes(field(&bc, SEND_RET)), 7);
        assert_eq!(u16::from_le_bytes(field(&bc, SEND_POS_NUM)), 1);
        assert_eq!(u16::from_le_bytes(field(&bc, SEND_ARG)), 2);
        assert_eq!(u16::from_le_bytes(field(&bc, SEND_RECV)), 3);
        assert_eq!(
            u32::from_le_bytes(field(&bc, IC_FUNCID)),
            pc.cached_fid().unwrap().get()
        );
        assert_eq!(
            u32::from_le_bytes(field(&bc, IC_CLASS)),
            pc.cached_class1().unwrap().u32()
        );
        assert_eq!(
            u32::from_le_bytes(field(&bc, IC_VERSION)),
            (pc + 1).cached_version()
        );
        assert_eq!(
            pc.next().as_ptr() as usize - pc.as_ptr() as usize,
            SEND_LEN as usize
        );
        assert_eq!(pc.cache_word_addr() - pc.as_ptr() as u64, CACHE_WORD as u64);

        // An operator site's two-class profile.
        let binop = Bytecode::from_with_class2(0);
        let mut bc = [binop];
        // SAFETY: writes the second word of the one instruction in `bc`.
        unsafe { *((bc.as_mut_ptr() as *mut u64).add(1)) = 0x43_u64 << 32 | 0x41 };
        assert_eq!(
            u32::from_le_bytes(field(&bc, CACHED_CLASS1)),
            bc[0].classid1().unwrap().u32()
        );
        assert_eq!(
            u32::from_le_bytes(field(&bc, CACHED_CLASS2)),
            bc[0].classid2().unwrap().u32()
        );

        // A loop's counter and JIT entry.
        let bc = [Bytecode::from_u64(0x0000_0000_0000_0123, 0xfeed)];
        assert_eq!(u32::from_le_bytes(field(&bc, LOOP_COUNTER)), 0x123);
        assert_eq!(u64::from_le_bytes(field(&bc, LOOP_JIT_ENTRY)), bc[0].op2());
    }
}
