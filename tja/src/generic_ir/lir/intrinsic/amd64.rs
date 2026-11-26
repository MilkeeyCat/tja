use crate::{
    generic_ir::intrinsic::amd64::Intrinsic,
    lir::{Ty, instruction::DisplayInstr, intrinsic::IntrinsicExt},
};

impl IntrinsicExt for Intrinsic {
    fn fmt(&self, _ctx: &DisplayInstr, _f: &mut std::fmt::Formatter<'_>) {
        match self {
            Self::Rdtsc => (),
        }
    }

    fn result_tys(&self, _ty: Option<Ty>) -> Vec<Ty> {
        match self {
            Self::Rdtsc => {
                vec![Ty::I64]
            }
        }
    }
}
