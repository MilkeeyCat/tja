mod amd64;

use crate::{
    generic_ir::intrinsic::{AnyIntrinsic, Intrinsic},
    hir::{FuncLoweringCtx, InstructionId, TyIdx, TyStorage, instruction::DisplayInstr},
};

pub(super) trait IntrinsicExt: Intrinsic {
    fn fmt(&self, ctx: &DisplayInstr, f: &mut std::fmt::Formatter<'_>);
    fn result_tys(&self, ty_storage: &mut TyStorage, ty: Option<TyIdx>) -> Vec<TyIdx>;
    fn lower(&self, ctx: &mut FuncLoweringCtx<'_>, instr: InstructionId);
}

impl IntrinsicExt for AnyIntrinsic {
    fn fmt(&self, ctx: &DisplayInstr, f: &mut std::fmt::Formatter<'_>) {
        match self {
            Self::Amd64(intrinsic) => intrinsic.fmt(ctx, f),
        }
    }

    fn result_tys(&self, ty_storage: &mut TyStorage, ty: Option<TyIdx>) -> Vec<TyIdx> {
        match self {
            Self::Amd64(intrinsic) => intrinsic.result_tys(ty_storage, ty),
        }
    }

    fn lower(&self, ctx: &mut FuncLoweringCtx<'_>, instr: InstructionId) {
        match self {
            Self::Amd64(intrinsic) => intrinsic.lower(ctx, instr),
        }
    }
}
