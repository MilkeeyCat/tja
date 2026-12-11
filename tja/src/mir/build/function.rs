use crate::{
    lir::{self, Value},
    mir::{self, FunctionCursor, InstructionSelector, Isa, VregIdx},
};
use smallvec::SmallVec;
use std::collections::HashMap;

pub(crate) struct FunctionCtx<'a, I: Isa> {
    pub(crate) mir_func_cursor: FunctionCursor<'a, I>,
    pub(crate) lir_func: &'a lir::Function,

    vregs: HashMap<Value, SmallVec<[VregIdx; 1]>>,
}

impl<I: Isa> FunctionCtx<'_, I> {
    fn value_vregs(&mut self, value: Value) -> &[VregIdx] {
        self.vregs
            .entry(value)
            .or_insert_with_key(|&value| self.mir_func_cursor.func.vregs.alloc(value.ty()))
    }

    fn lower_block(&mut self, block: lir::BlockId) {
        if self.lir_func.entry_block().unwrap() == block {
            // TODO: actual entry block params lowering
            let block = self.mir_func_cursor.func.create_block(Vec::new());

            self.mir_func_cursor.insert_block(block);
            self.mir_func_cursor.next_block();

            return;
        }

        let params = self
            .lir_func
            .block_params(block)
            .iter()
            .flat_map(|&value| self.value_vregs(value).to_vec())
            .collect();
        let block = self.mir_func_cursor.func.create_block(params);

        self.mir_func_cursor.insert_block(block);
        self.mir_func_cursor.next_block();
    }
}

pub(super) fn build<I: Isa>(func: lir::Function) -> mir::Function<I> {
    let mut mir_func = mir::Function::new();
    let mut instr_selector = I::InstructionSelector::default();
    let mut ctx = FunctionCtx {
        mir_func_cursor: FunctionCursor::new(&mut mir_func),
        lir_func: &func,
        vregs: HashMap::new(),
    };

    for block in func.blocks_iter() {
        ctx.lower_block(block);

        for instr in func.instrs_iter(block) {
            instr_selector.select_instr(&mut ctx, instr);
        }

        instr_selector.select_terminator(&mut ctx, block);
    }

    mir_func
}
