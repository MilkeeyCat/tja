use crate::{
    Architecture,
    lir::{Module, Ty},
    mir::{self, Isa},
    target::{
        self, Abi, InternalTarget,
        amd64::{Instruction, InstructionSelector, Register, RegisterClass, SysvAbi},
    },
};
use smallvec::SmallVec;

pub struct Backend {
    abi: SysvAbi,
}

impl Backend {
    pub fn new() -> Self {
        Self {
            abi: SysvAbi::new(),
        }
    }
}

impl InternalTarget for Backend {
    fn abi(&self) -> &dyn Abi {
        &self.abi
    }

    fn compile(&self, module: Module) {
        mir::compile::<Self>(module)
    }
}

impl target::Target for Backend {
    fn arch(&self) -> crate::Architecture {
        Architecture::Amd64
    }
}

impl Isa for Backend {
    type Instruction = Instruction;
    type InstructionSelector = InstructionSelector;
    type Register = Register;
    type RegisterClass = RegisterClass;

    fn reg_classes_for_ty(ty: Ty) -> SmallVec<[Self::RegisterClass; 1]> {
        [match ty {
            Ty::I8 => RegisterClass::GPR8,
            Ty::I16 => RegisterClass::GPR16,
            Ty::I32 => RegisterClass::GPR32,
            Ty::I64 | Ty::PTR => RegisterClass::GPR64,
            _ => unreachable!(),
        }]
        .into()
    }
}
