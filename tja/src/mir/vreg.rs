use crate::{
    lir::Ty,
    mir::{Isa, RegisterClass},
};
use index_vec::IndexVec;
use smallvec::SmallVec;
use std::fmt;
use tja_macros::define_index_type;

define_index_type! {
    pub(crate) struct VregIdx = usize;
}

impl fmt::Display for VregIdx {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "v{}", self.index())
    }
}

pub(super) struct Vreg<C: RegisterClass> {
    pub(super) reg_class: C,
}

pub(crate) struct Vregs<I: Isa>(IndexVec<VregIdx, Vreg<I::RegisterClass>>);

impl<I: Isa> Vregs<I> {
    pub(super) fn new() -> Self {
        Self(IndexVec::new())
    }

    pub(crate) fn alloc(&mut self, ty: Ty) -> SmallVec<[VregIdx; 1]> {
        I::reg_classes_for_ty(ty)
            .iter()
            .map(|&class| self.0.push(Vreg { reg_class: class }))
            .collect()
    }

    pub(super) fn get(&self, vreg: VregIdx) -> &Vreg<I::RegisterClass> {
        &self.0[vreg]
    }
}
