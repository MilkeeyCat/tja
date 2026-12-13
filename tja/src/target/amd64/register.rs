use crate::{
    mir::PhysicalRegister,
    target::{self, amd64::RegisterClass},
};
use derive_more::Display;
use std::fmt;

#[derive(Debug, Clone, Copy, Display)]
pub(crate) enum RegisterSize {
    #[display("byte")]
    Byte,
    #[display("word")]
    Word,
    #[display("dword")]
    Dword,
    #[display("qword")]
    Qword,
}

impl RegisterSize {
    pub(super) fn from_bytes(bytes: usize) -> Self {
        match bytes {
            1 => Self::Byte,
            2 => Self::Word,
            4 => Self::Dword,
            8 => Self::Qword,
            _ => panic!("invalid register size: {}", bytes),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct Register(u8);

impl From<Register> for target::Register {
    fn from(reg: Register) -> Self {
        Self(reg.0)
    }
}

impl From<target::Register> for Register {
    fn from(reg: target::Register) -> Self {
        Self(reg.0)
    }
}

include!(concat!(env!("OUT_DIR"), "/amd64/register.rs"));

impl PhysicalRegister for Register {
    type Class = RegisterClass;

    fn class(&self) -> Self::Class {
        self.class()
    }
}
