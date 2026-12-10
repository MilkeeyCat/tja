use crate::{
    FunctionIdx,
    hir::{self, Function, InstructionId, TyStorage, constant::ScalarConst},
    lir::{self, FunctionCursor, ParamRanges, build::intrinsic},
    target::{Abi, intrinsic::AnyIntrinsic},
};
use smallvec::SmallVec;
use std::collections::HashMap;

pub(super) struct FunctionCtx<'a> {
    pub(super) lir_func_cursor: FunctionCursor<'a>,
    pub(super) ty_storage: &'a TyStorage,
    pub(super) abi: &'a dyn Abi,
    pub(super) hir_func: &'a Function,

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
            self.lower_entry_block_params(block, lir_block);
        }
    }

    fn lower_entry_block_params(&mut self, hir_block: hir::BlockId, lir_block: lir::BlockId) {
        let hir_params = self.hir_func.block_params(hir_block);
        let lir_params = &self.lir_func_cursor.decls.funcs[self.hir_func.idx]
            .sig
            .params
            .clone()
            .into_iter()
            .zip(self.lir_func_cursor.func.block_params(lir_block).to_vec())
            .collect::<Vec<_>>();
        let param_ranges = &self.param_ranges[&self.hir_func.idx];

        for (&hir_param, lir_params) in self
            .hir_func
            .block_params(hir_block)
            .iter()
            .zip((0..hir_params.len()).map(|idx| &lir_params[param_ranges.get(idx)]))
        {
            let ty = hir_param.ty();
            let mut param_values = SmallVec::new();

            if let [
                (
                    lir::signature::Value {
                        kind: lir::signature::ValueKind::Stack { size, .. },
                        ..
                    },
                    value,
                ),
            ] = lir_params
            {
                assert_eq!(self.abi.hir_ty_size(self.ty_storage, ty), *size);

                let mut builder = self.lir_func_cursor.block_builder();

                for (offset, ty) in ty
                    .offset_iter(self.ty_storage, self.abi)
                    .zip(ty.lir_ty_iter(self.ty_storage))
                {
                    let offset = builder.iconst(i64::try_from(offset).unwrap(), lir::Ty::I64);
                    let ptr = builder.ptr_add(*value, offset);

                    param_values.push(builder.load(ptr, ty));
                }
            } else {
                let mut iter = ty
                    .offset_iter(self.ty_storage, self.abi)
                    .zip(ty.lir_ty_iter(self.ty_storage))
                    .peekable();

                for &(ref sig_value, value) in lir_params {
                    let &lir::signature::Value {
                        ty: sig_value_ty,
                        kind:
                            lir::signature::ValueKind::Register {
                                offset: sig_value_offset,
                                ..
                            },
                    } = sig_value
                    else {
                        unreachable!("bad signature value");
                    };
                    let end = sig_value_offset + self.abi.lir_ty_size(sig_value_ty);

                    while let Some((offset, ty)) = iter.next_if(|&(offset, _)| offset < end) {
                        let value = if ty == sig_value_ty {
                            value
                        } else {
                            let mut builder = self.lir_func_cursor.block_builder();
                            let shift_amount = builder.iconst(
                                u8::try_from((offset - sig_value_offset) * 8).unwrap(),
                                lir::Ty::I8,
                            );
                            let shifted = builder.lshr(value, shift_amount);

                            builder.trunc(shifted, ty)
                        };

                        param_values.push(value);
                    }
                }
            }

            self.lower_value(hir_param, param_values);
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
                let values = if let &Some(value) = value {
                    let ty = value.ty();
                    let values = self.lowered_value(value).to_vec();
                    let sig = &self.lir_func_cursor.decls.funcs[self.lir_func_cursor.func.idx].sig;

                    if let Some(lir::signature::Value {
                        kind: lir::signature::ValueKind::IndirectReturn(_),
                        ..
                    }) = sig.params.get(0)
                    {
                        let base = self
                            .lir_func_cursor
                            .func
                            .block_params(self.lir_func_cursor.func.entry_block().unwrap())[0];
                        let mut builder = self.lir_func_cursor.block_builder();

                        for (offset, value) in ty.offset_iter(self.ty_storage, self.abi).zip(values)
                        {
                            let offset =
                                builder.iconst(i64::try_from(offset).unwrap(), lir::Ty::I64);
                            let ptr = builder.ptr_add(base, offset);

                            builder.store(ptr, value);
                        }

                        vec![base]
                    } else {
                        let mut iter = values
                            .into_iter()
                            .zip(ty.offset_iter(self.ty_storage, self.abi))
                            .zip(ty.lir_ty_iter(self.ty_storage))
                            .peekable();
                        let mut ret_values = Vec::new();

                        for sig_value in &sig.returns {
                            let &lir::signature::Value {
                                ty: sig_value_ty,
                                kind:
                                    lir::signature::ValueKind::Register {
                                        offset: sig_value_offset,
                                        ..
                                    },
                            } = sig_value
                            else {
                                unreachable!("bad signature value");
                            };
                            let end = sig_value_offset + self.abi.lir_ty_size(sig_value_ty);
                            let mut ret_value = None;

                            while let Some(((value, offset), ty)) =
                                iter.next_if(|&((_, offset), _)| offset < end)
                            {
                                let value = if ty == sig_value_ty {
                                    value
                                } else {
                                    let mut builder = self.lir_func_cursor.block_builder();
                                    let extended = builder.zext(value, sig_value_ty);
                                    let shift_amount = builder.iconst(
                                        u8::try_from((offset - sig_value_offset) * 8).unwrap(),
                                        lir::Ty::I8,
                                    );

                                    builder.shl(extended, shift_amount)
                                };
                                ret_value = Some(ret_value.map_or(value, |ret_value| {
                                    self.lir_func_cursor.block_builder().or(ret_value, value)
                                }));
                            }

                            ret_values.push(ret_value.unwrap());
                        }

                        ret_values
                    }
                } else {
                    Vec::new()
                };

                self.lir_func_cursor.block_builder().ret(values);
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
