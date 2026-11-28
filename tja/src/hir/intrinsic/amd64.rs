use crate::{
    hir::{InstructionId, TyIdx, TyStorage, instruction::DisplayInstr},
    lir::build,
    target::amd64::Intrinsic,
};

impl super::IntrinsicExt for Intrinsic {
    fn fmt(&self, _ctx: &DisplayInstr, _f: &mut std::fmt::Formatter<'_>) {
        match self {
            Self::Rdtsc => (),
        }
    }

    fn result_tys(&self, ty_storage: &mut TyStorage, _ty: Option<TyIdx>) -> Vec<TyIdx> {
        match self {
            Self::Rdtsc => vec![ty_storage.i64_ty],
        }
    }

    fn lower(&self, ctx: &mut build::FunctionCtx<'_>, instr: InstructionId) {
        match self {
            Self::Rdtsc => {
                let value = ctx.hir_func.instr_results(instr)[0];
                let results = ctx.lir_func_cursor.block_builder().amd64().rdtsc();

                ctx.lower_value(value, vec![results])
            }
        }
    }
}
