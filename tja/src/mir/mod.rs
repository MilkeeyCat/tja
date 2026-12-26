mod basic_block;
pub(crate) mod build;
mod compile;
mod function;
pub(super) mod instruction;
mod module;
pub(crate) mod regalloc;
mod register;
mod vreg;

use basic_block::Block;
pub(crate) use basic_block::BlockId;
use build::module as build;
pub(crate) use compile::compile;
pub(crate) use function::{Function, FunctionCursor};
pub(crate) use instruction::Instruction;
use instruction::InstructionId;
pub(crate) use module::Module;
pub(crate) use register::{PhysicalRegister, Register, RegisterAtom};
pub(crate) use vreg::{VregIdx, Vregs};

use crate::{
    asm,
    lir::{self, Ty},
};
use smallvec::SmallVec;

pub(crate) trait RegisterClass: Copy + std::fmt::Display {
    type Register: PhysicalRegister;

    fn allocatable_regs(&self) -> &'static [Self::Register];
}

pub(crate) trait InstructionSelector<I: Isa>: Default {
    fn select_instr(&mut self, ctx: &mut build::FunctionCtx<'_, I>, instr: lir::InstructionId);

    fn select_terminator(&mut self, ctx: &mut build::FunctionCtx<'_, I>, block: lir::BlockId);
}

pub(crate) trait Isa: Sized {
    type Instruction: Instruction<Register = Self::Register>;
    type InstructionSelector: InstructionSelector<Self>;
    type Register: PhysicalRegister<Class = Self::RegisterClass>;
    type RegisterClass: RegisterClass<Register = Self::Register>;
    type AsmEmitter<'a>: asm::Emitter<'a, Self>;

    fn reg_classes_for_ty(ty: Ty) -> SmallVec<[Self::RegisterClass; 1]>;

    fn gen_params(cursor: &mut FunctionCursor<'_, Self>, params: Vec<(VregIdx, Self::Register)>);

    fn gen_load_stack_addr(cursor: &mut FunctionCursor<'_, Self>, dest: VregIdx, offset: usize);
}
