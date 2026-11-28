mod basic_block;
mod function;
mod instruction;
mod module;
mod register;

use basic_block::Block;
pub(crate) use basic_block::BlockId;
use function::Function;
pub(crate) use instruction::Instruction;
use instruction::InstructionId;
use register::VregIdx;
pub(crate) use register::{PhysicalRegister, Register};

pub(crate) trait Isa {
    type Instruction: Instruction;
}
