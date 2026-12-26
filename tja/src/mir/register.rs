use crate::{
    ir::OperandKind,
    mir::{Isa, RegisterClass, VregIdx, Vregs},
    target,
};
use derive_more::{Display, From};
use std::{fmt, hash::Hash};

pub(crate) trait PhysicalRegister:
    From<target::Register> + fmt::Display + fmt::Debug + Copy + PartialEq + Eq + Hash + 'static
{
    type Class: RegisterClass;

    fn class(&self) -> Self::Class;

    fn atoms(&self) -> &'static [RegisterAtom];
}

#[derive(Debug, Clone, Copy, From, PartialEq, Eq, Hash, Display)]
pub(crate) enum Register<PR: PhysicalRegister> {
    #[display("${}", _0)]
    Physical(PR),
    Virtual(VregIdx),
}

impl<PR: PhysicalRegister> Register<PR> {
    pub(crate) fn as_virtual(&self) -> Option<VregIdx> {
        match self {
            &Self::Virtual(vreg) => Some(vreg),
            _ => None,
        }
    }

    pub(crate) fn as_physical(&self) -> Option<PR> {
        match self {
            &Self::Physical(preg) => Some(preg),
            _ => None,
        }
    }

    pub(crate) fn class(
        &self,
        vregs: &Vregs<impl Isa<Register = PR, RegisterClass = PR::Class>>,
    ) -> PR::Class {
        match self {
            Register::Physical(reg) => reg.class(),
            &Register::Virtual(vreg) => vregs.get(vreg).reg_class,
        }
    }

    pub(crate) fn rewrite_vreg(
        &mut self,
        f: impl Fn(VregIdx, OperandKind) -> PR,
        kind: OperandKind,
    ) {
        if let &mut Self::Virtual(vreg) = self {
            *self = Self::Physical(f(vreg, kind));
        }
    }
}

/// Register atoms are used for modelling register aliasing.
///
/// It's needed for correct register allocation, since many targets provide
/// differently-sized views into the same hardware register. One atom represents
/// the smallest independently allocatable part of a hardware register.
///
/// # Example
///
/// x86-64 has the following set of registers: `rax`, `eax`, `ax`, `ah`, `al`.
/// All of them refer to the same hardware register. Register allocator must not
/// allocate `eax` when `rax` is live, therefore they have the following atoms:
/// - `al` = {AL}
/// - `ah` = {AH}
/// - `ax` = {AH, AL}
/// - `eax` = {AH, AL}
/// - `rax` = {AH, AL}
///
/// A register can be allocated only if all of its atoms are dead. For example,
/// when `rax` register was previously allocated and now 32-bit register is
/// needed, `eax` can't be that register because its atoms(AH & AL) are not
/// dead. On the other hand, nothing stops `ah` and `al` be allocated at the
/// same time.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct RegisterAtom(u8);

impl RegisterAtom {
    pub(crate) const fn new(atom: u8) -> Self {
        Self(atom)
    }
}
