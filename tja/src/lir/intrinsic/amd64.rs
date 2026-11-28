use crate::{
    lir::{Ty, instruction::DisplayInstruction, intrinsic::IntrinsicExt},
    target::amd64::Intrinsic,
};

impl IntrinsicExt for Intrinsic {
    fn fmt(&self, _ctx: &DisplayInstruction, _f: &mut std::fmt::Formatter<'_>) {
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
