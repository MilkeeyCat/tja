use crate::{
    lir::{self, GlobalValueIdx},
    mir::{self, build},
    target::{
        amd64::{
            Backend, EffectiveAddress, Instruction, Intrinsic, Memory, OperandSize, Register,
            instruction as instr,
            operands::{Base, Scale},
        },
        intrinsic::AnyIntrinsic,
    },
};

#[derive(Default)]
pub(crate) struct InstructionSelector;

impl mir::InstructionSelector<Backend> for InstructionSelector {
    fn select_instr(
        &mut self,
        ctx: &mut build::FunctionCtx<'_, Backend>,
        instr: lir::InstructionId,
    ) {
        match ctx.lir_func.instr(instr) {
            &lir::Instruction::Iconst { imm } => {
                let result = ctx.lir_func.instr_results(instr)[0];
                let dest = ctx.value_vregs(result)[0];
                let instr: Instruction = match result.ty() {
                    lir::Ty::I8 => instr::mov_ri8::new(dest, imm).into(),
                    lir::Ty::I16 => instr::mov_ri16::new(dest, imm).into(),
                    lir::Ty::I32 => instr::mov_ri32::new(dest, imm).into(),
                    lir::Ty::I64 => instr::mov_ri64::new(dest, imm).into(),
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor.insert_instr(instr);
            }
            &lir::Instruction::Load { ptr } => {
                let ptr = ctx.value_vregs(ptr)[0];
                let result = ctx.lir_func.instr_results(instr)[0];
                let dest = ctx.value_vregs(result)[0];
                let mem = Memory(EffectiveAddress {
                    base: Base::Register(ptr.into()),
                    index: None,
                    scale: Scale::default(),
                    displacement: None,
                });
                let instr: Instruction = match result.ty() {
                    lir::Ty::I8 => instr::mov_rm8::new(dest, mem).into(),
                    lir::Ty::I16 => instr::mov_rm16::new(dest, mem).into(),
                    lir::Ty::I32 => instr::mov_rm32::new(dest, mem).into(),
                    lir::Ty::I64 | lir::Ty::PTR => instr::mov_rm64::new(dest, mem).into(),
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor.insert_instr(instr);
            }
            &lir::Instruction::Store { ptr, value } => {
                let ptr = ctx.value_vregs(ptr)[0];
                let ty = value.ty();
                let value = ctx.value_vregs(value)[0];
                let mem = Memory(EffectiveAddress {
                    base: Base::Register(ptr.into()),
                    index: None,
                    scale: Scale::default(),
                    displacement: None,
                });
                let instr: Instruction = match ty {
                    lir::Ty::I8 => instr::mov_mr8::new(mem, value).into(),
                    lir::Ty::I16 => instr::mov_mr16::new(mem, value).into(),
                    lir::Ty::I32 => instr::mov_mr32::new(mem, value).into(),
                    lir::Ty::I64 | lir::Ty::PTR => instr::mov_mr64::new(mem, value).into(),
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor.insert_instr(instr);
            }
            &lir::Instruction::Shl { value, bits } => {
                let ty = value.ty();
                let value = ctx.value_vregs(value)[0];
                let bits = ctx.value_vregs(bits)[0];
                let dest = ctx.value_vregs(ctx.lir_func.instr_results(instr)[0])[0];
                let instr: Instruction = match ty {
                    lir::Ty::I8 => instr::shl_r8_cl::new(dest, value, bits).into(),
                    lir::Ty::I16 => instr::shl_r16_cl::new(dest, value, bits).into(),
                    lir::Ty::I32 => instr::shl_r32_cl::new(dest, value, bits).into(),
                    lir::Ty::I64 => instr::shl_r64_cl::new(dest, value, bits).into(),
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor.insert_instr(instr);
            }
            &lir::Instruction::Lshr { value, bits } => {
                let ty = value.ty();
                let value = ctx.value_vregs(value)[0];
                let bits = ctx.value_vregs(bits)[0];
                let dest = ctx.value_vregs(ctx.lir_func.instr_results(instr)[0])[0];
                let instr: Instruction = match ty {
                    lir::Ty::I8 => instr::shr_r8_cl::new(dest, value, bits).into(),
                    lir::Ty::I16 => instr::shr_r16_cl::new(dest, value, bits).into(),
                    lir::Ty::I32 => instr::shr_r32_cl::new(dest, value, bits).into(),
                    lir::Ty::I64 => instr::shr_r64_cl::new(dest, value, bits).into(),
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor.insert_instr(instr);
            }
            &lir::Instruction::GlobalValuePtr { value } => {
                let dest = ctx.value_vregs(ctx.lir_func.instr_results(instr)[0])[0];
                let base = match value {
                    GlobalValueIdx::GlobalValue(global) => Base::Global(global),
                    GlobalValueIdx::Function(func) => Base::Function(func),
                };

                ctx.mir_func_cursor.insert_instr(instr::lea_r64::new(
                    dest,
                    EffectiveAddress {
                        base,
                        index: None,
                        scale: Scale::default(),
                        displacement: None,
                    },
                ));
            }
            &lir::Instruction::Zext { value } => {
                let from = value.ty();
                let value = ctx.value_vregs(value)[0];
                let result = ctx.lir_func.instr_results(instr)[0];
                let to = result.ty();
                let dest = ctx.value_vregs(result)[0];
                let instr: Instruction = match (from, to) {
                    (lir::Ty::I8, lir::Ty::I16) => instr::movzx_r16r8::new(dest, value).into(),
                    (lir::Ty::I8, lir::Ty::I32) => instr::movzx_r32r8::new(dest, value).into(),
                    (lir::Ty::I8, lir::Ty::I64) => instr::movzx_r64r8::new(dest, value).into(),
                    (lir::Ty::I16, lir::Ty::I32) => instr::movzx_r32r8::new(dest, value).into(),
                    (lir::Ty::I16, lir::Ty::I64) => instr::movzx_r64r8::new(dest, value).into(),
                    (lir::Ty::I32, lir::Ty::I64) => {
                        let tmp = ctx.mir_func_cursor.func.vregs.alloc(lir::Ty::I32)[0];

                        ctx.mir_func_cursor
                            .insert_instr(instr::mov_rr32::new(dest, value));

                        Instruction::ResizeRegister {
                            dest: dest.into(),
                            reg: tmp.into(),
                            size: OperandSize::Qword,
                        }
                    }
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor.insert_instr(instr);
            }
            &lir::Instruction::Trunc { value } => {
                let value = ctx.value_vregs(value)[0];
                let result = ctx.lir_func.instr_results(instr)[0];
                let dest = ctx.value_vregs(result)[0];
                let size = match result.ty() {
                    lir::Ty::I8 => OperandSize::Byte,
                    lir::Ty::I16 => OperandSize::Word,
                    lir::Ty::I32 => OperandSize::Dword,
                    lir::Ty::I64 => OperandSize::Qword,
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor
                    .insert_instr(Instruction::ResizeRegister {
                        dest: dest.into(),
                        reg: value.into(),
                        size: size,
                    });
            }
            &lir::Instruction::PtrAdd { ptr, offset } => {
                let ptr = ctx.value_vregs(ptr)[0];
                let offset = {
                    let ty = offset.ty();
                    let offset = ctx.value_vregs(offset)[0];

                    if ty != lir::Ty::I64 {
                        let dest = ctx.mir_func_cursor.func.vregs.alloc(lir::Ty::I64)[0];
                        let ext: Instruction = match ty {
                            lir::Ty::I8 => instr::movzx_r64r8::new(dest, offset).into(),
                            lir::Ty::I16 => instr::movzx_r64r16::new(dest, offset).into(),
                            lir::Ty::I32 => instr::mov_rr32::new(dest, offset).into(),
                            _ => unreachable!(),
                        };

                        ctx.mir_func_cursor.insert_instr(ext);

                        dest
                    } else {
                        offset
                    }
                };
                let dest = ctx.value_vregs(ctx.lir_func.instr_results(instr)[0])[0];

                ctx.mir_func_cursor
                    .insert_instr(instr::add_rr64::new(dest, ptr, offset));
            }
            &lir::Instruction::Or { lhs, rhs } => {
                let lhs = ctx.value_vregs(lhs)[0];
                let rhs = ctx.value_vregs(rhs)[0];
                let result = ctx.lir_func.instr_results(instr)[0];
                let dest = ctx.value_vregs(result)[0];
                let instr: Instruction = match result.ty() {
                    lir::Ty::I8 => instr::or_rr8::new(dest, lhs, rhs).into(),
                    lir::Ty::I16 => instr::or_rr16::new(dest, lhs, rhs).into(),
                    lir::Ty::I32 => instr::or_rr32::new(dest, lhs, rhs).into(),
                    lir::Ty::I64 => instr::or_rr64::new(dest, lhs, rhs).into(),
                    _ => unreachable!(),
                };

                ctx.mir_func_cursor.insert_instr(instr);
            }
            lir::Instruction::Intrinsic(AnyIntrinsic::Amd64(intrinsic)) => match intrinsic {
                Intrinsic::Rdtsc => {
                    let high = ctx.mir_func_cursor.func.vregs.alloc(lir::Ty::I32)[0];
                    let low = ctx.mir_func_cursor.func.vregs.alloc(lir::Ty::I32)[0];

                    ctx.mir_func_cursor
                        .insert_instr(instr::rdtsc::new(high, low));

                    let [high, low] = [high, low].map(|vreg| {
                        let cleared = ctx.mir_func_cursor.func.vregs.alloc(lir::Ty::I32)[0];

                        ctx.mir_func_cursor
                            .insert_instr(instr::mov_rr32::new(cleared, vreg));

                        let dest = ctx.mir_func_cursor.func.vregs.alloc(lir::Ty::I64)[0];

                        ctx.mir_func_cursor
                            .insert_instr(Instruction::ResizeRegister {
                                dest: dest.into(),
                                reg: cleared.into(),
                                size: OperandSize::Qword,
                            });

                        dest
                    });
                    let dest = ctx.value_vregs(ctx.lir_func.instr_results(instr)[0])[0];

                    ctx.mir_func_cursor
                        .insert_instr(instr::or_rr64::new(dest, high, low));
                }
            },
        }
    }

    fn select_terminator(
        &mut self,
        ctx: &mut build::FunctionCtx<'_, Backend>,
        block: lir::BlockId,
    ) {
        match ctx.lir_func.terminator(block) {
            lir::Terminator::Return(values) => {
                let vregs: Vec<_> = values
                    .iter()
                    .map(|&value| ctx.value_vregs(value)[0])
                    .collect();
                let regs: Vec<_> = ctx.decls.funcs[ctx.lir_func.idx]
                    .sig
                    .returns
                    .iter()
                    .filter_map(|value| match value.kind {
                        lir::signature::ValueKind::IndirectReturn(reg)
                        | lir::signature::ValueKind::Register { reg, .. } => Some(reg),
                        _ => None,
                    })
                    .map(Register::from)
                    .collect();

                assert_eq!(vregs.len(), regs.len());

                let values: Vec<_> = vregs.into_iter().zip(regs).collect();

                ctx.mir_func_cursor
                    .insert_instr(Instruction::Return(values.into_boxed_slice()));
            }
        }
    }
}
