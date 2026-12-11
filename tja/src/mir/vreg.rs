use crate::{
    lir::Ty,
    mir::{Isa, RegisterClass},
};
use index_vec::IndexVec;
use smallvec::SmallVec;
use tja_macros::define_index_type;

define_index_type! {
    pub(crate) struct VregIdx = usize;
}

struct Vreg<C: RegisterClass> {
    reg_class: C,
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
}
