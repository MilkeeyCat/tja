use crate::{
    hir::{self, TyStorage},
    lir::{self, ParamRanges},
    target::{
        Abi, CallingConvention,
        amd64::{Register, RegisterSize},
    },
};
use smallvec::SmallVec;

pub(super) struct SysvAbi {
    calling_conv: CallingConv,
}

impl SysvAbi {
    pub(super) fn new() -> Self {
        Self {
            calling_conv: CallingConv,
        }
    }
}

impl Abi for SysvAbi {
    fn field_offset(&self, ty_storage: &TyStorage, fields: &[hir::TyIdx], idx: usize) -> usize {
        fields[0..idx]
            .iter()
            .fold(0usize, |offset, ty| {
                offset.next_multiple_of(self.alignment(ty_storage, *ty))
                    + self.hir_ty_size(ty_storage, *ty)
            })
            .next_multiple_of(self.alignment(ty_storage, fields[idx]))
    }

    fn hir_ty_size(&self, ty_storage: &TyStorage, ty: hir::TyIdx) -> usize {
        match ty_storage.get(ty) {
            hir::Ty::I8 => 1,
            hir::Ty::I16 => 2,
            hir::Ty::I32 => 4,
            hir::Ty::I64 | hir::Ty::Ptr => 8,
            hir::Ty::Struct(fields) => {
                if fields.is_empty() {
                    0
                } else {
                    let last = fields.len() - 1;

                    (self.field_offset(ty_storage, fields, last)
                        + self.hir_ty_size(ty_storage, fields[last]))
                    .next_multiple_of(self.alignment(ty_storage, ty))
                }
            }
            hir::Ty::Array { ty, len } => self.hir_ty_size(ty_storage, *ty) * len,
        }
    }

    fn lir_ty_size(&self, ty: lir::Ty) -> usize {
        match ty {
            lir::Ty::I8 => 1,
            lir::Ty::I16 => 2,
            lir::Ty::I32 => 4,
            lir::Ty::I64 | lir::Ty::PTR => 8,
            _ => unreachable!(),
        }
    }

    fn alignment(&self, ty_storage: &TyStorage, ty: hir::TyIdx) -> usize {
        match ty_storage.get(ty) {
            hir::Ty::Struct(fields) => fields
                .iter()
                .map(|ty| self.alignment(ty_storage, *ty))
                .max()
                .unwrap_or(1),
            hir::Ty::Array { ty, .. } => self.alignment(ty_storage, *ty),
            _ => self.hir_ty_size(ty_storage, ty),
        }
    }

    fn calling_conv(&self) -> &dyn CallingConvention {
        &self.calling_conv
    }
}

#[derive(PartialEq, Clone, Copy, Eq, Hash)]
enum ValueClass {
    NoClass,
    Integer,
    Sse,
    SseUp,
    Memory,
}

impl ValueClass {
    fn to_reg_value(self, reg: Register, ty: lir::Ty, offset: usize) -> lir::signature::Value {
        match self {
            ValueClass::NoClass => unreachable!(),
            ValueClass::Integer => lir::signature::Value {
                ty,
                kind: lir::signature::ValueKind::Register {
                    reg: reg.into(),
                    offset,
                },
            },
            ValueClass::Sse | ValueClass::SseUp => {
                unimplemented!("SSE/SSEUP classes are unsupported yet!")
            }
            ValueClass::Memory => {
                unreachable!("`ValueClass::Memory` should've been handled separately!")
            }
        }
    }
}

pub(super) struct CallingConv;

impl CallingConv {
    fn classify(
        eightbytes: &mut [ValueClass],
        ty: hir::TyIdx,
        ty_storage: &TyStorage,
        abi: &dyn Abi,
        offset: usize,
    ) {
        match ty_storage.get(ty) {
            hir::Ty::I8 | hir::Ty::I16 | hir::Ty::I32 | hir::Ty::I64 | hir::Ty::Ptr => {
                let idx = offset / 8;

                eightbytes[idx] = Self::merge(eightbytes[idx], ValueClass::Integer);
            }
            hir::Ty::Struct(tys) => {
                for (idx, &ty) in tys.iter().enumerate() {
                    Self::classify(
                        eightbytes,
                        ty,
                        ty_storage,
                        abi,
                        offset + abi.field_offset(ty_storage, tys, idx),
                    );
                }
            }
            &hir::Ty::Array { ty, len } => {
                for idx in 0..len {
                    Self::classify(
                        eightbytes,
                        ty,
                        ty_storage,
                        abi,
                        offset + abi.hir_ty_size(ty_storage, ty) * idx,
                    );
                }
            }
        }
    }

    fn ty_class(ty: hir::TyIdx, ty_storage: &TyStorage, abi: &dyn Abi) -> Vec<ValueClass> {
        let size = abi.hir_ty_size(ty_storage, ty);

        if size > 64 {
            return vec![ValueClass::Memory];
        }

        let mut eightbytes = vec![ValueClass::NoClass; size.div_ceil(8)];

        Self::classify(&mut eightbytes, ty, ty_storage, abi, 0);

        // post merger cleanup
        {
            // 5.a
            if eightbytes.contains(&ValueClass::Memory) {
                eightbytes.clear();
                eightbytes.push(ValueClass::Memory);
            }

            // 5.c
            if size > 16
                && let Some((first, rest)) = eightbytes.split_first()
                && (first != &ValueClass::Sse
                    || !rest.iter().all(|class| class == &ValueClass::SseUp))
            {
                eightbytes.clear();
                eightbytes.push(ValueClass::Memory);
            }
        }

        eightbytes
    }

    fn merge(lhs: ValueClass, rhs: ValueClass) -> ValueClass {
        match (lhs, rhs) {
            (lhs, rhs) if lhs == rhs => lhs,
            (ValueClass::NoClass, other) | (other, ValueClass::NoClass) => other,
            (ValueClass::Memory, _) | (_, ValueClass::Memory) => ValueClass::Memory,
            (ValueClass::Integer, _) | (_, ValueClass::Integer) => ValueClass::Integer,
            _ => ValueClass::Sse,
        }
    }

    fn eightbyte_tys(ty: hir::TyIdx, ty_storage: &TyStorage, abi: &dyn Abi) -> Vec<lir::Ty> {
        #[derive(Default, Clone)]
        struct Eightbyte {
            used: u8,
            is_ptr: bool,
        }

        let mut eightbytes: Vec<Eightbyte> =
            vec![Eightbyte::default(); abi.hir_ty_size(ty_storage, ty).div_ceil(8)];

        for (offset, ty) in ty
            .offset_iter(ty_storage, abi)
            .zip(ty.lir_ty_iter(ty_storage))
        {
            let eightbyte = &mut eightbytes[offset / 8];
            let size: u8 = abi.lir_ty_size(ty).try_into().unwrap();

            if ty == lir::Ty::PTR {
                assert_eq!(eightbyte.used, 0);
                assert_eq!(eightbyte.is_ptr, false);

                eightbyte.is_ptr = true;
            }

            eightbyte.used += size;
        }

        eightbytes
            .into_iter()
            .map(|eightbyte| match eightbyte.is_ptr {
                true => lir::Ty::PTR,
                false => match eightbyte.used.next_power_of_two() {
                    1 => lir::Ty::I8,
                    2 => lir::Ty::I16,
                    4 => lir::Ty::I32,
                    8 => lir::Ty::I64,
                    _ => unreachable!(),
                },
            })
            .collect()
    }
}

impl CallingConvention for CallingConv {
    fn lower_signature(
        &self,
        abi: &dyn Abi,
        ty_storage: &TyStorage,
        sig: &hir::Signature,
    ) -> (lir::Signature, ParamRanges) {
        let mut return_regs = [Register::RAX, Register::RDX].into_iter().rev();
        let mut param_regs = ParamRegs::new();
        let mut params = vec![];
        let returns = sig
            .return_
            .map(|ty| {
                let classes = Self::ty_class(ty, ty_storage, abi);

                if classes.as_slice() == [ValueClass::Memory] {
                    let reg = param_regs.try_alloc(&[ValueClass::Integer]).unwrap()[0];

                    params.push(lir::signature::Value {
                        ty: lir::Ty::PTR,
                        kind: lir::signature::ValueKind::IndirectReturn(reg.into()),
                    });

                    return vec![lir::signature::Value {
                        ty: lir::Ty::PTR,
                        kind: lir::signature::ValueKind::IndirectReturn(Register::RAX.into()),
                    }];
                } else {
                    let tys = Self::eightbyte_tys(ty, ty_storage, abi);

                    assert_eq!(classes.len(), tys.len());

                    classes
                        .into_iter()
                        .zip(tys)
                        .enumerate()
                        .map(|(idx, (class, ty))| match class {
                            ValueClass::Integer => class.to_reg_value(
                                return_regs
                                    .next()
                                    .unwrap()
                                    .resize(RegisterSize::from_bytes(abi.lir_ty_size(ty))),
                                ty,
                                idx * 8,
                            ),
                            ValueClass::NoClass
                            | ValueClass::Sse
                            | ValueClass::SseUp
                            | ValueClass::Memory => unreachable!(),
                        })
                        .collect()
                }
            })
            .unwrap_or_default();

        let mut param_ranges = ParamRanges::new(sig.params.len());
        let mut stack_offset: usize = 16; // return address  + rbp

        for &ty in &sig.params {
            let mut classes = Self::ty_class(ty, ty_storage, abi);
            let mut regs = if !classes.contains(&ValueClass::Memory)
                && let Some(regs) = param_regs.try_alloc(&classes)
            {
                regs.into_iter()
            } else {
                classes.clear();
                classes.push(ValueClass::Memory);

                SmallVec::new().into_iter()
            };

            param_ranges.add(params.len());

            if classes.as_slice() == [ValueClass::Memory] {
                let size = abi.hir_ty_size(ty_storage, ty);

                stack_offset = stack_offset.next_multiple_of(abi.alignment(ty_storage, ty));
                params.push(lir::signature::Value {
                    ty: lir::Ty::PTR,
                    kind: lir::signature::ValueKind::Stack {
                        offset: stack_offset,
                        size,
                    },
                });
                stack_offset += size;
            } else {
                let tys = Self::eightbyte_tys(ty, ty_storage, abi);

                assert_eq!(classes.len(), tys.len());

                params.extend(classes.into_iter().zip(tys).enumerate().map(
                    |(idx, (class, ty))| {
                        match class {
                            ValueClass::Integer => class.to_reg_value(
                                regs.next()
                                    .unwrap()
                                    .resize(RegisterSize::from_bytes(abi.lir_ty_size(ty))),
                                ty,
                                idx * 8,
                            ),
                            ValueClass::NoClass
                            | ValueClass::Sse
                            | ValueClass::SseUp
                            | ValueClass::Memory => unreachable!(),
                        }
                    },
                ));
            }
        }

        param_ranges.finalize(params.len());

        (lir::Signature { params, returns }, param_ranges)
    }
}

struct ParamRegs {
    int_regs: Vec<Register>,
}

impl ParamRegs {
    fn new() -> Self {
        Self {
            int_regs: vec![
                Register::R9,
                Register::R8,
                Register::RCX,
                Register::RDX,
                Register::RSI,
                Register::RDI,
            ],
        }
    }

    fn try_alloc(&mut self, classes: &[ValueClass]) -> Option<SmallVec<[Register; 2]>> {
        let mut int_regs = self.int_regs.len();

        for class in classes {
            match class {
                ValueClass::Integer => {
                    if int_regs == 0 {
                        return None;
                    }

                    int_regs -= 1;
                }
                ValueClass::Sse | ValueClass::SseUp => {
                    unimplemented!("SSE/SSEUP classes are unsupported yet!")
                }
                ValueClass::NoClass | ValueClass::Memory => unreachable!(),
            }
        }

        Some(self.int_regs.split_off(int_regs).into())
    }
}
