use crate::{mir::PhysicalRegister, target};
use std::fmt;

#[derive(Debug, Clone, Copy)]
pub(super) enum RegisterSize {
    Byte,
    Word,
    Dword,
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
pub(super) struct Register(u8);

impl From<Register> for target::Register {
    fn from(reg: Register) -> Self {
        Self(reg.0)
    }
}

include!(concat!(env!("OUT_DIR"), "/amd64/register.rs"));

impl PhysicalRegister for Register {}
