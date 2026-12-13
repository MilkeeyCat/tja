use crate::{
    mir::{Isa, RegisterClass, VregIdx, Vregs},
    target,
};
use derive_more::{Display, From};

pub(crate) trait PhysicalRegister: From<target::Register> + std::fmt::Display {
    type Class: RegisterClass;

    fn class(&self) -> Self::Class;
}

#[derive(Debug, Clone, Copy, From, Display)]
pub(crate) enum Register<PR: PhysicalRegister> {
    #[display("${}", _0)]
    Physical(PR),
    Virtual(VregIdx),
}

impl<PR: PhysicalRegister> Register<PR> {
    pub(crate) fn class(
        &self,
        vregs: &Vregs<impl Isa<Register = PR, RegisterClass = PR::Class>>,
    ) -> PR::Class {
        match self {
            Register::Physical(reg) => reg.class(),
            &Register::Virtual(vreg) => vregs.get(vreg).reg_class,
        }
    }
}
