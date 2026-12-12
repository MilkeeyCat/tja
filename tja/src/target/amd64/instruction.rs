use crate::{
    mir::{self, BlockId, Isa, instruction::OperandFormatter},
    target::amd64::{self, EffectiveAddress, Immediate, Memory},
};
use std::fmt;

type Register = mir::Register<amd64::Register>;

include!(concat!(env!("OUT_DIR"), "/amd64/instruction.rs"));

pub(crate) enum Instruction {
    Target(TargetInstruction),
}

impl mir::Instruction for Instruction {
    type Register = amd64::Register;

    fn name(&self) -> &'static str {
        match self {
            Self::Target(instr) => instr.name(),
        }
    }

    fn fmt_operands<I: Isa<Register = Self::Register>>(
        &self,
        f: &mut OperandFormatter<'_, I>,
    ) -> fmt::Result {
        match self {
            Self::Target(instr) => instr.fmt_operands(f),
        }
    }
}
