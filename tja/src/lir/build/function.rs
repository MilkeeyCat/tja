use crate::{
    FunctionIdx,
    hir::{self, Function, InstructionId, TyStorage, constant::ScalarConst},
    lir::{self, FunctionCursor, ParamRanges, build::intrinsic},
    target::{Abi, intrinsic::AnyIntrinsic},
};
use smallvec::SmallVec;
use std::collections::HashMap;

pub(crate) struct FunctionCtx<'a> {
    pub(crate) lir_func_cursor: FunctionCursor<'a>,
    pub(crate) ty_storage: &'a TyStorage,
    pub(crate) abi: &'a dyn Abi,
    pub(crate) hir_func: &'a Function,

    param_ranges: &'a HashMap<FunctionIdx, ParamRanges>,
    values: HashMap<hir::Value, SmallVec<[lir::Value; 1]>>,
}

impl FunctionCtx<'_> {
    pub(crate) fn lower_value<V: Into<SmallVec<[lir::Value; 1]>>>(
        &mut self,
        value: hir::Value,
        values: V,
    ) {
        assert!(self.values.insert(value, values.into()).is_none());
    }

    pub(crate) fn lowered_value(&self, value: hir::Value) -> &[lir::Value] {
        &self.values[&value]
    }

    fn lower_block(&mut self, block: hir::BlockId) {
        let func_idx = self.hir_func.idx;
        let is_entry_block = self.lir_func_cursor.func.entry_block().is_none();
        let params = if is_entry_block {
            self.lir_func_cursor.decls.funcs[func_idx]
                .sig
                .params
                .iter()
                .map(|value| value.ty)
                .collect()
        } else {
            self.hir_func
                .block_params(block)
                .iter()
                .flat_map(|value| value.ty().lir_ty_iter(self.ty_storage))
                .collect()
        };
        let lir_block = self.lir_func_cursor.create_block(params);

        self.lir_func_cursor.select_block(lir_block);

        if is_entry_block {
            self.abi.calling_conv().lower_entry_block_params(
                self,
                self.hir_func.block_params(block),
                &self.lir_func_cursor.decls.funcs[func_idx]
                    .sig
                    .params
                    .clone()
                    .into_iter()
                    .zip(self.lir_func_cursor.func.block_params(lir_block).to_vec())
                    .collect::<Vec<_>>(),
                &self.param_ranges[&func_idx],
            );
        }
    }

    fn lower_instr(&mut self, instr: hir::InstructionId) {
        match self.hir_func.instr(instr) {
            hir::Instruction::Const { const_ } => {
                let value = self.hir_func.instr_results(instr)[0];
                let mut builder = self.lir_func_cursor.block_builder();
                let values: SmallVec<_> = const_
                    .scalar_iter()
                    .zip(value.ty().lir_ty_iter(self.ty_storage))
                    .map(|(scalar, ty)| match scalar {
                        ScalarConst::GlobalVariable(var) => {
                            builder.global_value_ptr(lir::GlobalValueIdx::GlobalValue(var))
                        }
                        ScalarConst::Function(func) => {
                            builder.global_value_ptr(lir::GlobalValueIdx::Function(func))
                        }
                        ScalarConst::Imm(imm) => builder.iconst(imm, ty),
                    })
                    .collect();

                self.lower_value(value, values);
            }
            hir::Instruction::Intrinsic(intrinsic) => self.lower_intrinsic(intrinsic, instr),
        }
    }

    fn lower_intrinsic(&mut self, intrinsic: &AnyIntrinsic, instr: InstructionId) {
        match intrinsic {
            AnyIntrinsic::Amd64(intrinsic) => {
                intrinsic::amd64::lower_intrinsic(self, intrinsic, instr)
            }
        }
    }

    fn lower_terminator(&mut self, block: hir::BlockId) {
        match self.hir_func.terminator(block) {
            hir::Terminator::Return(value) => {
                self.abi.calling_conv().lower_ret(
                    self,
                    value.map(|value| {
                        (
                            value,
                            self.lir_func_cursor.decls.funcs[self.hir_func.idx]
                                .sig
                                .returns
                                .as_slice(),
                        )
                    }),
                );
            }
        }
    }
}

pub(super) fn build(
    func: &Function,
    ty_storage: &TyStorage,
    param_ranges: &HashMap<FunctionIdx, ParamRanges>,
    abi: &dyn Abi,
    cursor: FunctionCursor,
) {
    let mut ctx = FunctionCtx {
        hir_func: func,
        ty_storage,
        param_ranges,
        abi,
        lir_func_cursor: cursor,
        values: HashMap::new(),
    };

    for block in func.blocks_iter() {
        ctx.lower_block(block);

        for instr in func.instrs_iter(block) {
            ctx.lower_instr(instr);
        }

        ctx.lower_terminator(block);
    }
}
