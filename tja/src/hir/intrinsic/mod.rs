mod amd64;

use crate::{
    hir::{TyIdx, TyStorage, instruction::DisplayInstruction},
    target::intrinsic::{AnyIntrinsic, Intrinsic},
};

pub(super) trait IntrinsicExt: Intrinsic {
    fn fmt(&self, ctx: &DisplayInstruction, f: &mut std::fmt::Formatter<'_>);
    fn result_tys(&self, ty_storage: &mut TyStorage, ty: Option<TyIdx>) -> Vec<TyIdx>;
}

impl IntrinsicExt for AnyIntrinsic {
    fn fmt(&self, ctx: &DisplayInstruction, f: &mut std::fmt::Formatter<'_>) {
        match self {
            Self::Amd64(intrinsic) => intrinsic.fmt(ctx, f),
        }
    }

    fn result_tys(&self, ty_storage: &mut TyStorage, ty: Option<TyIdx>) -> Vec<TyIdx> {
        match self {
            Self::Amd64(intrinsic) => intrinsic.result_tys(ty_storage, ty),
        }
    }
}
