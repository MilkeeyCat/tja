mod amd64;

use crate::{
    generic_ir::intrinsic::{AnyIntrinsic, Intrinsic},
    lir::{Ty, instruction::DisplayInstr},
};

pub(super) trait IntrinsicExt: Intrinsic {
    fn fmt(&self, ctx: &DisplayInstr, f: &mut std::fmt::Formatter<'_>);
    fn result_tys(&self, ty: Option<Ty>) -> Vec<Ty>;
}

impl IntrinsicExt for AnyIntrinsic {
    fn fmt(&self, ctx: &DisplayInstr, f: &mut std::fmt::Formatter<'_>) {
        match self {
            Self::Amd64(intrinsic) => intrinsic.fmt(ctx, f),
        }
    }

    fn result_tys(&self, ty: Option<Ty>) -> Vec<Ty> {
        match self {
            Self::Amd64(intrinsic) => intrinsic.result_tys(ty),
        }
    }
}
