use derive_more::From;
use tja_macros::define_index_type;

define_index_type! {
    pub(crate) struct VregIdx = usize;
}

pub(crate) trait PhysicalRegister: std::fmt::Display {}

#[derive(Debug, Clone, Copy, From)]
pub(crate) enum Register<PR: PhysicalRegister> {
    Physical(PR),
    Virtual(VregIdx),
}
