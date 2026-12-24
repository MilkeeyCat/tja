use crate::{
    mir::{PhysicalRegister, RegisterAtom},
    target::{
        self,
        amd64::{OperandSize, RegisterClass},
    },
};
use std::fmt;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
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

    fn atoms(&self) -> &'static [RegisterAtom] {
        self.atoms()
    }
}
