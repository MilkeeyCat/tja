use crate::{
    hir::{BlockBuilder, Instruction, InstructionInserter, Value},
    target::amd64::Intrinsic,
};

pub struct Builder<'b, 'a, I: InstructionInserter>(pub(super) &'b mut BlockBuilder<'a, I>);

impl<I: InstructionInserter> Builder<'_, '_, I> {
    pub fn rdtsc(&mut self) -> Value {
        let builder = &mut self.0;
        let instr = builder.insert_instr(Instruction::Intrinsic(Intrinsic::Rdtsc.into()), None);

        builder.func.instr_results(instr)[0]
    }
}
