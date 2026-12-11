mod basic_block;
pub(crate) mod build;
mod compile;
mod function;
mod instruction;
mod module;
mod register;
mod vreg;

use basic_block::Block;
pub(crate) use basic_block::BlockId;
use build::module as build;
pub(crate) use compile::compile;
use function::{Function, FunctionCursor};
pub(crate) use instruction::Instruction;
use instruction::InstructionId;
use module::Module;
pub(crate) use register::{PhysicalRegister, Register};
use vreg::{VregIdx, Vregs};

use crate::lir::{self, Ty};
use smallvec::SmallVec;

pub(crate) trait RegisterClass: Copy {}

pub(crate) trait InstructionSelector<I: Isa>: Default {
    fn select_instr(&mut self, ctx: &mut build::FunctionCtx<'_, I>, instr: lir::InstructionId);

    fn select_terminator(&mut self, ctx: &mut build::FunctionCtx<'_, I>, block: lir::BlockId);
}

pub(crate) trait Isa: Sized {
    type Instruction: Instruction;
    type InstructionSelector: InstructionSelector<Self>;
    type RegisterClass: RegisterClass + 'static;

    fn reg_classes_for_ty(ty: Ty) -> SmallVec<[Self::RegisterClass; 1]>;
}
