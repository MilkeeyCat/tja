use crate::{
    generic_ir::intrinsic::amd64::Intrinsic,
    lir::{BlockBuilder, Instruction, Value, basic_block::InstructionInserter},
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
