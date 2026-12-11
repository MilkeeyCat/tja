pub mod amd64;
pub(crate) mod intrinsic;

use crate::{
    Architecture,
    hir::{self, TyStorage},
    lir::{self, Module, ParamRanges},
};

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct Register(u8);

pub(crate) trait InternalTarget {
    fn abi(&self) -> &dyn Abi;

    fn compile(&self, module: Module);
}

#[allow(private_bounds)]
pub trait Target: InternalTarget {
    fn arch(&self) -> Architecture;
}

pub(crate) trait Abi {
    fn field_offset(&self, ty_storage: &TyStorage, fields: &[hir::TyIdx], idx: usize) -> usize;

    fn hir_ty_size(&self, ty_storage: &TyStorage, ty: hir::TyIdx) -> usize;

    fn lir_ty_size(&self, ty: lir::Ty) -> usize;

    fn alignment(&self, ty_storage: &TyStorage, ty: hir::TyIdx) -> usize;

    fn calling_conv(&self) -> &dyn CallingConvention;
}

pub(crate) trait CallingConvention {
    fn lower_signature(
        &self,
        abi: &dyn Abi,
        ty_storage: &TyStorage,
        sig: &hir::Signature,
    ) -> (lir::Signature, ParamRanges);
}
