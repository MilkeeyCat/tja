use crate::{
    hir::{TyIdx, TyStorage, instruction::DisplayInstruction},
    target::amd64::Intrinsic,
};

impl super::IntrinsicExt for Intrinsic {
    fn fmt(&self, _ctx: &DisplayInstruction, _f: &mut std::fmt::Formatter<'_>) {
        match self {
            Self::Rdtsc => (),
        }
    }

    fn result_tys(&self, ty_storage: &mut TyStorage, _ty: Option<TyIdx>) -> Vec<TyIdx> {
        match self {
            Self::Rdtsc => vec![ty_storage.i64_ty],
        }
    }
}
