pub(crate) mod basic_block;
pub(crate) mod build;
mod function;
pub(crate) mod instruction;
pub(crate) mod intrinsic;
pub(crate) mod module;
pub(crate) mod signature;
mod ty;

pub(crate) use basic_block::BlockBuilder;
use basic_block::{Block, BlockId};
pub(crate) use build::module as build;
use function::Function;
pub(crate) use function::FunctionCursor;
pub(crate) use instruction::{Instruction, InstructionId, Terminator};
pub(crate) use module::{FunctionDeclaration, GlobalVariableDeclaration, Module, ModuleBuilder};
pub(crate) use signature::{ParamRanges, Signature};
pub(crate) use ty::Ty;

use crate::{FunctionIdx, GlobalVariableIdx, Immediate};
use derive_more::From;
use std::{collections::BTreeMap, fmt::Display};

#[derive(Debug, Clone, Copy)]
pub(crate) enum Value {
    Param {
        ty: Ty,
        block: BlockId,
        idx: usize,
    },
    Instruction {
        ty: Ty,
        instr: InstructionId,
        result_idx: usize,
    },
}

impl Value {
    pub(crate) fn ty(&self) -> Ty {
        match self {
            Self::Param { ty, .. } => *ty,
            Self::Instruction { ty, .. } => *ty,
        }
    }

    fn display<'a>(&'a self, instr_to_idx: &'a BTreeMap<InstructionId, usize>) -> DisplayValue<'a> {
        DisplayValue {
            instr_to_idx,
            value: self,
        }
    }
}

pub(crate) struct DisplayValue<'a> {
    instr_to_idx: &'a BTreeMap<InstructionId, usize>,
    value: &'a Value,
}

impl Display for DisplayValue<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.value {
            Value::Param { idx, .. } => write!(f, "p{}", idx),
            Value::Instruction {
                instr, result_idx, ..
            } => write!(f, "v{}_{}", self.instr_to_idx[instr], result_idx),
        }
    }
}

pub(crate) enum GlobalVariableValue {
    GlobalVariable(GlobalVariableIdx),
    Function(FunctionIdx),
    Imm(Ty, Immediate),
}

pub(crate) enum GlobalVariable {
    Zero(usize),
    Value(Vec<(usize, GlobalVariableValue)>),
}

pub(crate) struct DisplayGlobalVariable<'a> {
    module: &'a Module,
    var: GlobalVariableIdx,
}

impl Display for DisplayGlobalVariable<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let decl = &self.module.decls.global_vars[self.var];
        let global = self.module.global_vars.get(&self.var);

        write!(f, "{} = ", decl.name)?;

        if global.is_none() {
            write!(f, "external ")?;
        }

        write!(f, "global")?;

        if let Some(var) = global {
            match var {
                GlobalVariable::Zero(size) => write!(f, " zero({})", size)?,
                GlobalVariable::Value(values) => {
                    writeln!(f, " {{")?;

                    for (offset, value) in values {
                        write!(f, "\t{}: ", *offset)?;

                        match value {
                            GlobalVariableValue::GlobalVariable(var) => {
                                write!(f, "{}", self.module.decls.global_vars[*var].name)?;
                            }
                            GlobalVariableValue::Function(func) => {
                                write!(f, "{}", self.module.decls.funcs[*func].name)?;
                            }
                            GlobalVariableValue::Imm(ty, imm) => {
                                write!(f, "{} {}", ty, imm)?;
                            }
                        };

                        writeln!(f, ",")?;
                    }

                    writeln!(f, "}}")?;
                }
            };
        }

        Ok(())
    }
}

#[derive(Clone, Copy, From)]
pub(crate) enum GlobalValueIdx {
    GlobalValue(GlobalVariableIdx),
    Function(FunctionIdx),
}
