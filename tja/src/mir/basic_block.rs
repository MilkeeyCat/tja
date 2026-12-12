use crate::mir::{Function, InstructionId, Isa, VregIdx};
use slotmap::new_key_type;

new_key_type! {
    pub(crate) struct BlockId;
}

pub(super) struct Block {
    pub(super) params: Vec<VregIdx>,
    pub(super) first_instr: Option<InstructionId>,
    pub(super) last_instr: Option<InstructionId>,
}

impl Block {
    pub(super) fn new(params: Vec<VregIdx>) -> Self {
        Self {
            params,
            first_instr: None,
            last_instr: None,
        }
    }
}

pub(crate) struct BlocksIter<'a, I: Isa> {
    pub(super) func: &'a Function<I>,
    pub(super) next: Option<BlockId>,
}

impl<I: Isa> Iterator for BlocksIter<'_, I> {
    type Item = BlockId;

    fn next(&mut self) -> Option<Self::Item> {
        let block = self.next?;

        self.next = self.func.next_block(block);

        Some(block)
    }
}
