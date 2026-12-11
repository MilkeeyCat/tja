use crate::mir::{InstructionId, VregIdx};
use slotmap::new_key_type;

new_key_type! {
    pub(crate) struct BlockId;
}

pub(super) struct Block {
    params: Vec<VregIdx>,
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
