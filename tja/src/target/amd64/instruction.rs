use crate::{
    ir::OperandKind,
    mir::{
        self, BlockId, Isa, VregIdx,
        instruction::{BlockCall, OperandFormatter},
        regalloc::{Operand, OperandConstraint, OperandIdx, VregRewriter},
    },
    target::amd64::{
        self, EffectiveAddress, Immediate, Memory, OperandSize,
        operands::{DisplayEffectiveAddress, DisplayMemory},
    },
};
use derive_more::From;
use index_vec::{IndexVec, index_vec};
use std::fmt;

type Register = mir::Register<amd64::Register>;

include!(concat!(env!("OUT_DIR"), "/amd64/instruction.rs"));

pub(crate) enum Instruction {
    Params(Box<[(Register, amd64::Register)]>),
    Return(Box<[(Register, amd64::Register)]>),
    ResizeRegister { dest: Register, src: Register },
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
            &Self::ResizeRegister { dest, src } => {
                f.def(dest)?;
                f.operand(src)
            }
            Self::Target(instr) => instr.fmt_operands(f),
        }
    }

    fn branch_block_calls(&self) -> Vec<BlockCall<Self::Register>> {
        Vec::new()
    }

    fn clobbers(&self) -> Vec<Self::Register> {
        Vec::new()
    }

    fn regalloc_operands(&self) -> IndexVec<OperandIdx, Operand<Self::Register>> {
        match self {
            Self::Params(params) => params
                .iter()
                .map(|&(reg, preg)| Operand {
                    vreg: reg.as_virtual().unwrap(),
                    kind: OperandKind::Def,
                    constraint: Some(OperandConstraint::Fixed(preg)),
                })
                .collect(),
            Self::Return(rets) => rets
                .iter()
                .map(|&(reg, preg)| Operand {
                    vreg: reg.as_virtual().unwrap(),
                    kind: OperandKind::Use,
                    constraint: Some(OperandConstraint::Fixed(preg)),
                })
                .collect(),
            &Self::ResizeRegister { dest, src } => {
                index_vec![
                    Operand {
                        vreg: dest.as_virtual().unwrap(),
                        kind: OperandKind::Def,
                        constraint: None
                    },
                    Operand {
                        vreg: src.as_virtual().unwrap(),
                        kind: OperandKind::Use,
                        constraint: None
                    }
                ]
            }
            Self::Target(instr) => instr.regalloc_operands(),
        }
    }

    fn rewrite_vregs(&mut self, rewriter: &mut VregRewriter<Self::Register>) {
        match self {
            Self::Params(params) => {
                for (reg, _) in params {
                    rewriter.rewrite(reg, OperandKind::Def);
                }
            }
            Self::Return(rets) => {
                for (reg, _) in rets {
                    rewriter.rewrite(reg, OperandKind::Use);
                }
            }
            Self::ResizeRegister { dest, src } => {
                rewriter.rewrite(dest, OperandKind::Def);
                rewriter.rewrite(src, OperandKind::Use);
            }
            Self::Target(instr) => instr.rewrite_vregs(rewriter),
        }
    }
}
