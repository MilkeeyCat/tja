use crate::{
    lir::module::Declarations,
    mir::{
        BlockId, Function, Isa, PhysicalRegister, Register,
        regalloc::{Operand, OperandIdx, VregRewriter},
    },
};
use index_vec::IndexVec;
use slotmap::new_key_type;
use std::fmt::{self, Write};

pub(crate) struct BlockCall<PR: PhysicalRegister> {
    pub(crate) block: BlockId,
    pub(crate) args: Vec<Register<PR>>,
}

new_key_type! {
    pub(crate) struct InstructionId;
}

pub(crate) trait Instruction {
    type Register: PhysicalRegister;

    fn name(&self) -> &'static str;

    fn fmt_operands<I: Isa<Register = Self::Register>>(
        &self,
        f: &mut OperandFormatter<'_, I>,
    ) -> fmt::Result;

    fn branch_block_calls(&self) -> Vec<BlockCall<Self::Register>>;

    fn branch_succs(&self) -> Vec<BlockId> {
        self.branch_block_calls()
            .into_iter()
            .map(|call| call.block)
            .collect()
    }

    fn clobbers(&self) -> Vec<Self::Register>;

    fn regalloc_operands(&self) -> IndexVec<OperandIdx, Operand<Self::Register>>;

    fn rewrite_vregs(&mut self, rewriter: &mut VregRewriter<Self::Register>);
}

pub(crate) struct InstructionsIter<'a, I: Isa> {
    pub(super) func: &'a Function<I>,
    pub(super) next: Option<InstructionId>,
}

impl<I: Isa> Iterator for InstructionsIter<'_, I> {
    type Item = InstructionId;

    fn next(&mut self) -> Option<Self::Item> {
        let instr = self.next?;

        self.next = self.func.next_instr(instr);

        Some(instr)
    }
}

pub(crate) struct OperandFormatter<'a, I: Isa> {
    func: &'a Function<I>,
    pub(crate) decls: &'a Declarations,
    defs: String,
    operands: String,
}

impl<I: Isa> OperandFormatter<'_, I> {
    pub(crate) fn def(&mut self, reg: Register<I::Register>) -> fmt::Result {
        if !self.defs.is_empty() {
            write!(&mut self.defs, ", ")?;
        }

        write!(&mut self.defs, "{}: {}", reg, reg.class(&self.func.vregs))
    }

    pub(crate) fn operand(&mut self, op: impl fmt::Display) -> fmt::Result {
        if !self.operands.is_empty() {
            write!(&mut self.operands, ", ")?;
        }

        write!(&mut self.operands, "{}", op)
    }
}

pub(super) struct DisplayInstruction<'a, I: Isa> {
    pub(super) func: &'a Function<I>,
    pub(super) decls: &'a Declarations,
    pub(super) instr: InstructionId,
}

impl<I: Isa> fmt::Display for DisplayInstruction<'_, I> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut fmt = OperandFormatter {
            func: self.func,
            decls: self.decls,
            defs: String::new(),
            operands: String::new(),
        };
        let instr = self.func.instr(self.instr);

        instr.fmt_operands(&mut fmt)?;

        if !fmt.defs.is_empty() {
            write!(f, "{} = ", fmt.defs)?;
        }

        write!(f, "{} {}", instr.name(), fmt.operands)
    }
}
