use crate::{
    hir::{
        BlockId, Constant, Function, TyStorage, Value, intrinsic::IntrinsicExt,
        module::Declarations,
    },
    target::intrinsic::{AnyIntrinsic, Intrinsic},
};
use slotmap::new_key_type;
use std::{collections::BTreeMap, fmt::Display};

new_key_type! {
    pub(crate) struct InstructionId;
}

pub(crate) enum Instruction {
    Const { const_: Constant },
    Intrinsic(AnyIntrinsic),
}

impl Instruction {
    fn name(&self) -> &'static str {
        match self {
            Self::Const { .. } => "const",
            Self::Intrinsic(intrinsic) => intrinsic.name(),
        }
    }
}

pub(crate) enum Terminator {
    Return(Option<Value>),
}

impl Terminator {
    fn name(&self) -> &'static str {
        match self {
            Self::Return { .. } => "ret",
        }
    }
}

pub(crate) struct InstructionsIter<'a> {
    func: &'a Function,
    next: Option<InstructionId>,
}

impl<'a> InstructionsIter<'a> {
    pub(super) fn new(func: &'a Function, start: Option<InstructionId>) -> Self {
        Self { func, next: start }
    }
}

impl Iterator for InstructionsIter<'_> {
    type Item = InstructionId;

    fn next(&mut self) -> Option<Self::Item> {
        let instr = self.next?;

        self.next = self.func.next_instr(instr);

        Some(instr)
    }
}

pub(crate) struct DisplayInstruction<'a> {
    decls: &'a Declarations,
    func: &'a Function,
    ty_storage: &'a TyStorage,
    instr_to_idx: &'a BTreeMap<InstructionId, usize>,
    instr: InstructionId,
}

impl<'a> DisplayInstruction<'a> {
    pub(super) fn new(
        decls: &'a Declarations,
        func: &'a Function,
        ty_storage: &'a TyStorage,
        instr_to_idx: &'a BTreeMap<InstructionId, usize>,
        instr: InstructionId,
    ) -> Self {
        Self {
            decls,
            func,
            ty_storage,
            instr,
            instr_to_idx,
        }
    }
}

impl Display for DisplayInstruction<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut iter = self.func.instr_results(self.instr).iter().peekable();

        while let Some(value) = iter.next() {
            write!(f, "{}", value.display(self.instr_to_idx))?;

            if iter.peek().is_some() {
                write!(f, ", ")?;
            }
        }

        let instr = self.func.instr(self.instr);

        write!(f, " = {}", instr.name())?;

        match instr {
            Instruction::Const { const_ } => {
                let ty = self.func.instr_results(self.instr)[0].ty();

                write!(
                    f,
                    " {}, {}",
                    const_.display(self.decls),
                    ty.display(self.ty_storage)
                )?;
            }
            Instruction::Intrinsic(intrinsic) => intrinsic.fmt(self, f),
        };

        Ok(())
    }
}

pub(super) struct DisplayTerminator<'a> {
    func: &'a Function,
    instr_to_idx: &'a BTreeMap<InstructionId, usize>,
    block: BlockId,
}

impl<'a> DisplayTerminator<'a> {
    pub(super) fn new(
        func: &'a Function,
        instr_to_idx: &'a BTreeMap<InstructionId, usize>,
        block: BlockId,
    ) -> Self {
        Self {
            func,
            instr_to_idx,
            block,
        }
    }
}

impl Display for DisplayTerminator<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let terminator = self.func.block(self.block).terminator();

        write!(f, "{}", terminator.name())?;

        match terminator {
            Terminator::Return(value) => {
                if let Some(value) = value {
                    write!(f, " {}", value.display(self.instr_to_idx))?;
                }
            }
        };

        Ok(())
    }
}
