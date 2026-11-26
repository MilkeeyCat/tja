use crate::{
    Architecture,
    mir::{self, Abi, InternalTarget, amd64::SysvAbi},
};

pub struct Target {
    abi: SysvAbi,
}

impl Target {
    pub fn new() -> Self {
        Self {
            abi: SysvAbi::new(),
        }
    }
}

impl InternalTarget for Target {
    fn abi(&self) -> &dyn Abi {
        &self.abi
    }
}

impl mir::Target for Target {
    fn arch(&self) -> crate::Architecture {
        Architecture::Amd64
    }
}
