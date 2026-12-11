use crate::mir::VregIdx;
use derive_more::From;

pub(crate) trait PhysicalRegister: std::fmt::Display {}

#[derive(Debug, Clone, Copy, From)]
pub(crate) enum Register<PR: PhysicalRegister> {
    Physical(PR),
    Virtual(VregIdx),
}
