use crate::{
    mir::{self, BlockId, Isa, VregIdx, instruction::OperandFormatter},
    target::amd64::{
        self, EffectiveAddress, Immediate, Memory, OperandSize,
        operands::{DisplayEffectiveAddress, DisplayMemory},
    },
};
use std::fmt;

type Register = mir::Register<amd64::Register>;

include!(concat!(env!("OUT_DIR"), "/amd64/instruction.rs"));

pub(crate) enum Instruction {
    Params(Box<[(VregIdx, amd64::Register)]>),
    Return(Box<[(VregIdx, amd64::Register)]>),
    ResizeRegister {
        dest: Register,
        reg: Register,
        size: OperandSize,
    },
    Target(TargetInstruction),
}

impl mir::Instruction for Instruction {
    type Register = amd64::Register;

    fn name(&self) -> &'static str {
        match self {
            Self::Params(_) => "params",
            Self::Return(_) => "ret",
            Self::ResizeRegister { .. } => "resize_reg",
            Self::Target(instr) => instr.name(),
        }
    }

    fn fmt_operands<I: Isa<Register = Self::Register>>(
        &self,
        f: &mut OperandFormatter<'_, I>,
    ) -> fmt::Result {
        match self {
            Self::Params(params) => {
                for &(vreg, _) in params {
                    f.def(vreg.into())?;
                }

                Ok(())
            }
            Self::Return(values) => {
                for &(vreg, _) in values {
                    f.operand(mir::Register::<I::Register>::from(vreg))?;
                }

                Ok(())
            }
            &Self::ResizeRegister { dest, reg, size } => {
                f.def(dest)?;
                f.operand(reg)?;
                f.operand(size)
            }
            Self::Target(instr) => instr.fmt_operands(f),
        }
    }
}
