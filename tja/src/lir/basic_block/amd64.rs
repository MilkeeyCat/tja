use crate::{
    lir::{BlockBuilder, Instruction, Value, basic_block::InstructionInserter},
    target::amd64::Intrinsic,
};

pub(crate) struct Builder<'b, 'a, I: InstructionInserter>(pub(super) &'b mut BlockBuilder<'a, I>);

impl<I: InstructionInserter> Builder<'_, '_, I> {
    pub fn rdtsc(&mut self) -> Value {
        let builder = &mut self.0;
        let instr = builder.inserter.insert_instr(
            builder.func,
            Instruction::Intrinsic(Intrinsic::Rdtsc.into()),
            None,
        );

        builder.func.instr_results(instr)[0]
    }
}
