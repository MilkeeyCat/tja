pub mod amd64;
mod basic_block;
mod function;
mod instruction;
mod module;
mod register;

use basic_block::{Block, BlockId};
use function::Function;
use instruction::{Instruction, InstructionId};
use register::{PhysicalRegister, Register, VregIdx};

use crate::{
    Architecture,
    hir::{self, FuncLoweringCtx, TyStorage},
    lir::{self, ParamRanges},
};

pub(crate) trait InternalTarget {
    fn abi(&self) -> &dyn Abi;
}

#[allow(private_bounds)]
pub trait Target: InternalTarget {
    fn arch(&self) -> Architecture;
}

pub(crate) trait Isa {
    type Instr: Instruction;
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
    fn lower_entry_block_params(
        &self,
        ctx: &mut FuncLoweringCtx<'_>,
        hir_params: &[hir::Value],
        lir_params: &[(lir::signature::Value, lir::Value)],
        param_ranges: &ParamRanges,
    );
    fn lower_ret(
        &self,
        ctx: &mut FuncLoweringCtx<'_>,
        value: Option<(hir::Value, &[lir::signature::Value])>,
    );
}
