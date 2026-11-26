use crate::target::amd64;
use derive_more::From;

pub(crate) trait Intrinsic {
    fn name(&self) -> &'static str;
}

#[derive(From)]
pub(crate) enum AnyIntrinsic {
    Amd64(amd64::Intrinsic),
}

impl Intrinsic for AnyIntrinsic {
    fn name(&self) -> &'static str {
        match self {
            Self::Amd64(intrinsic) => intrinsic.name(),
        }
    }
}
