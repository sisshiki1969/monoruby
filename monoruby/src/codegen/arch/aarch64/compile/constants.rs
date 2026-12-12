use super::*;
use monoasm_macro::monoasm_arm64;

impl Codegen {

    /// Store the accumulator to a constant via set_constant(vm, globals, id,
    /// val), which invalidates by the constant's name
    /// (`ClassInfoTable::const_name_changed`). Mirrors x86 `store_constant` + error
    /// check.
    pub(in crate::codegen::jitgen) fn emit_store_constant(
        &mut self,
        id: ConstSiteId,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) {
        let error = error.clone();
        let f = runtime::set_constant as *const () as u64;
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x3, x0;                 // val (was in rax)
            mov x0, x19;                // vm
            mov x1, x20;                // globals
            mov x2, (id.0 as u64);      // ConstSiteId
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        // Restore the FP pool *before* the error branch: the cold error handler
        // writes the live floats back from the pool, so they must be valid.
        self.emit_fpr_restore(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            cbz x0, error;              // None -> error
        );
    }
}
