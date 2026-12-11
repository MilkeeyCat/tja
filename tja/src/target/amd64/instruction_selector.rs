use crate::{
    lir,
    mir::{self, build},
    target::amd64::Backend,
};

#[derive(Default)]
pub(crate) struct InstructionSelector;

impl mir::InstructionSelector<Backend> for InstructionSelector {
    fn select_instr(
        &mut self,
        ctx: &mut build::FunctionCtx<'_, Backend>,
        instr: lir::InstructionId,
    ) {
        // TODO: instruction selection
        let _ = ctx;
        let _ = instr;
    }

    fn select_terminator(
        &mut self,
        ctx: &mut build::FunctionCtx<'_, Backend>,
        block: lir::BlockId,
    ) {
        // TODO: terminator selection
        let _ = ctx;
        let _ = block;
    }
}
