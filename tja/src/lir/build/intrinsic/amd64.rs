use crate::{hir::InstructionId, lir::build::FunctionCtx, target::amd64::Intrinsic};

pub(crate) fn lower_intrinsic(ctx: &mut FunctionCtx, intrinsic: &Intrinsic, instr: InstructionId) {
    match intrinsic {
        Intrinsic::Rdtsc => {
            let value = ctx.hir_func.instr_results(instr)[0];
            let results = ctx.lir_func_cursor.block_builder().amd64().rdtsc();

            ctx.lower_value(value, vec![results])
        }
    }
}
