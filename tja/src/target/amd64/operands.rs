use crate::{
    FunctionIdx, GlobalVariableIdx, lir::module::Declarations, mir, target::amd64::Register,
};
use derive_more::{Display, From};
use std::fmt;

#[derive(Debug, Clone, Copy, Display)]
pub(crate) enum OperandSize {
    #[display("byte")]
    Byte,
    #[display("word")]
    Word,
    #[display("dword")]
    Dword,
    #[display("qword")]
    Qword,
}

impl OperandSize {
    pub(super) fn from_bytes(bytes: usize) -> Self {
        match bytes {
            1 => Self::Byte,
            2 => Self::Word,
            4 => Self::Dword,
            8 => Self::Qword,
            _ => panic!("invalid operand size: {}", bytes),
        }
    }
}

#[derive(Debug, Clone, Copy, From, Display)]
#[from(u8, i8, u16, i16, u32, i32, i64)]
pub(super) struct Immediate(i64);

impl From<crate::Immediate> for Immediate {
    fn from(imm: crate::Immediate) -> Self {
        Self(imm.0)
    }
}

#[derive(Debug)]
pub(super) struct Memory(pub(super) EffectiveAddress);

pub(super) struct DisplayMemory<'a> {
    mem: &'a Memory,
    size: OperandSize,
    decls: &'a Declarations,
}

impl<'a> DisplayMemory<'a> {
    pub(super) fn new(mem: &'a Memory, size: OperandSize, decls: &'a Declarations) -> Self {
        Self { mem, size, decls }
    }
}

impl fmt::Display for DisplayMemory<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{} {}",
            self.size,
            DisplayEffectiveAddress::new(&self.mem.0, self.decls)
        )
    }
}

#[derive(Debug)]
pub(super) enum Base {
    Register(mir::Register<Register>),
    Function(FunctionIdx),
    Global(GlobalVariableIdx),
}

#[derive(Debug, Default, Clone, Copy)]
pub(super) enum Scale {
    #[default]
    One,
    Two,
    Four,
    Eight,
}

impl From<Scale> for u8 {
    fn from(scale: Scale) -> Self {
        match scale {
            Scale::One => 1,
            Scale::Two => 2,
            Scale::Four => 4,
            Scale::Eight => 8,
        }
    }
}

#[derive(Debug)]
pub(super) struct EffectiveAddress {
    pub(super) base: Base,
    pub(super) index: Option<mir::Register<Register>>,
    pub(super) scale: Scale,
    pub(super) displacement: Option<isize>,
}

pub(super) struct DisplayEffectiveAddress<'a> {
    addr: &'a EffectiveAddress,
    decls: &'a Declarations,
}

impl<'a> DisplayEffectiveAddress<'a> {
    pub(super) fn new(addr: &'a EffectiveAddress, decls: &'a Declarations) -> Self {
        Self { addr, decls }
    }
}

impl fmt::Display for DisplayEffectiveAddress<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "[")?;

        let &EffectiveAddress {
            ref base,
            index,
            scale,
            displacement,
        } = self.addr;

        match base {
            Base::Register(reg) => write!(f, "{}", reg)?,
            &Base::Function(func) => write!(f, "{}", self.decls.funcs[func].name)?,
            &Base::Global(global) => write!(f, "{}", self.decls.global_vars[global].name)?,
        }

        if let Some(index) = index {
            write!(f, " + {} * {}", index, u8::from(scale))?;
        }

        if let Some(displacement) = displacement {
            write!(f, " + {}", displacement)?;
        }

        write!(f, "]")
    }
}
