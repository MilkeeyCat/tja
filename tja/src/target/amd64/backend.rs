use crate::{
    Architecture,
    lir::{Module, Ty},
    mir::{self, FunctionCursor, Isa, VregIdx},
    target::{
        self, Abi, InternalTarget,
        amd64::{
            EffectiveAddress, Instruction, InstructionSelector, Register, RegisterClass, SysvAbi,
            asm, instruction as instr,
            operands::{Base, Scale},
        },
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
    type AsmEmitter<'a> = asm::Emitter<'a>;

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

    fn gen_params(cursor: &mut FunctionCursor<'_, Self>, params: Vec<(VregIdx, Self::Register)>) {
        cursor.insert_instr(Instruction::params(params));
    }

    fn gen_load_stack_addr(cursor: &mut FunctionCursor<'_, Self>, dest: VregIdx, offset: usize) {
        cursor.insert_instr(instr::lea_r64::new(
            dest,
            EffectiveAddress {
                base: Base::Register(Register::RBP.into()),
                index: None,
                scale: Scale::default(),
                displacement: Some(offset.try_into().unwrap()),
            },
        ));
    }
}
