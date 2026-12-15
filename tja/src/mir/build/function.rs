use crate::{
    lir::{self, Value, module::Declarations, signature},
    mir::{self, FunctionCursor, InstructionSelector, Isa, VregIdx},
};
use smallvec::SmallVec;
use std::collections::HashMap;

pub(crate) struct FunctionCtx<'a, I: Isa> {
    pub(crate) mir_func_cursor: FunctionCursor<'a, I>,
    pub(crate) lir_func: &'a lir::Function,
    pub(crate) decls: &'a Declarations,

    vregs: HashMap<Value, SmallVec<[VregIdx; 1]>>,
}

impl<I: Isa> FunctionCtx<'_, I> {
    pub(crate) fn value_vregs(&mut self, value: Value) -> &[VregIdx] {
        self.vregs
            .entry(value)
            .or_insert_with_key(|&value| self.mir_func_cursor.func.vregs.alloc(value.ty()))
    }

    fn lower_block(&mut self, block: lir::BlockId) {
        let params: Vec<_> = self
            .lir_func
            .block_params(block)
            .iter()
            .flat_map(|&value| self.value_vregs(value).to_vec())
            .collect();

        if self.lir_func.entry_block().unwrap() == block {
            let sig_params = &self.decls.funcs[self.lir_func.idx].sig.params;

            assert_eq!(params.len(), sig_params.len());

            let block = self.mir_func_cursor.func.create_block(Vec::new());

            self.mir_func_cursor.insert_block(block);
            self.mir_func_cursor.next_block();

            let mut reg_params = Vec::new();

            for (param, vreg) in sig_params.iter().zip(params) {
                match param.kind {
                    signature::ValueKind::IndirectReturn(reg)
                    | signature::ValueKind::Register { reg, .. } => {
                        reg_params.push((vreg, I::Register::from(reg)));
                    }
                    signature::ValueKind::Stack { offset, .. } => {
                        I::gen_load_stack_addr(&mut self.mir_func_cursor, vreg, offset);
                    }
                }
            }

            if !reg_params.is_empty() {
                I::gen_params(&mut self.mir_func_cursor, reg_params);
            }

            return;
        }

        let block = self.mir_func_cursor.func.create_block(params);

        self.mir_func_cursor.insert_block(block);
        self.mir_func_cursor.next_block();
    }
}

pub(super) fn build<I: Isa>(func: lir::Function, decls: &Declarations) -> mir::Function<I> {
    let mut mir_func = mir::Function::new();
    let mut instr_selector = I::InstructionSelector::default();
    let mut ctx = FunctionCtx {
        mir_func_cursor: FunctionCursor::new(&mut mir_func),
        lir_func: &func,
        decls,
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
