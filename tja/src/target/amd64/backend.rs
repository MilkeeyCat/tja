use crate::{
    Architecture,
    target::{self, Abi, InternalTarget, amd64::SysvAbi},
};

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
}

impl target::Target for Backend {
    fn arch(&self) -> crate::Architecture {
        Architecture::Amd64
    }
}
