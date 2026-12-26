use crate::{
    ir::OperandKind,
    mir::{
        self, BlockId, Isa, VregIdx,
        instruction::{BlockCall, OperandFormatter},
        regalloc::Operand,
    },
    target::amd64::{
        self, EffectiveAddress, Immediate, Memory, OperandSize,
        operands::{DisplayEffectiveAddress, DisplayMemory},
    },
};
use derive_more::From;
use std::fmt;

type Register = mir::Register<amd64::Register>;

include!(concat!(env!("OUT_DIR"), "/amd64/instruction.rs"));

pub(crate) enum Instruction {
    Params(Box<[(Register, amd64::Register)]>),
    Return(Box<[(Register, amd64::Register)]>),
    ResizeRegister {
        dest: Register,
        reg: Register,
        size: OperandSize,
    },
    Target(TargetInstruction),
}

impl Instruction {
    pub(super) fn params(params: Vec<(VregIdx, amd64::Register)>) -> Self {
        Self::Params(
            params
                .into_iter()
                .map(|(vreg, preg)| (vreg.into(), preg))
                .collect(),
        )
    }

    pub(super) fn ret(rets: Vec<(VregIdx, amd64::Register)>) -> Self {
        Self::Return(
            rets.into_iter()
                .map(|(vreg, preg)| (vreg.into(), preg))
                .collect(),
        )
    }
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
                for &(reg, _) in params {
                    f.def(reg)?;
                }

                Ok(())
            }
            Self::Return(rets) => {
                for &(reg, _) in rets {
                    f.operand(reg)?;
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

    fn branch_block_calls(&self) -> Vec<BlockCall<Self::Register>> {
        Vec::new()
    }

    fn operands(&self) -> Vec<Operand<Self::Register>> {
        match self {
            Self::Params(params) => params
                .iter()
                .map(|&(reg, _)| Operand {
                    reg,
                    kind: OperandKind::Def,
                })
                .collect(),
            Self::Return(rets) => rets
                .iter()
                .map(|&(reg, _)| Operand {
                    reg,
                    kind: OperandKind::Use,
                })
                .collect(),
            &Self::ResizeRegister { dest, reg, .. } => {
                vec![
                    Operand {
                        reg: dest,
                        kind: OperandKind::Def,
                    },
                    Operand {
                        reg,
                        kind: OperandKind::Use,
                    },
                ]
            }
            Self::Target(instr) => instr.operands(),
        }
    }

    fn rewrite_vregs(&mut self, f: impl Fn(VregIdx, OperandKind) -> Self::Register) {
        match self {
            Self::Params(params) => {
                for (reg, _) in params {
                    reg.rewrite_vreg(&f, OperandKind::Def);
                }
            }
            Self::Return(rets) => {
                for (reg, _) in rets {
                    reg.rewrite_vreg(&f, OperandKind::Use);
                }
            }
            Self::ResizeRegister { dest, reg, .. } => {
                dest.rewrite_vreg(&f, OperandKind::Def);
                reg.rewrite_vreg(&f, OperandKind::Use);
            }
            Self::Target(instr) => instr.rewrite_vregs(f),
        }
    }
}
