use crate::target;

pub(crate) enum Intrinsic {
    Rdtsc,
}

impl target::intrinsic::Intrinsic for Intrinsic {
    fn name(&self) -> &'static str {
        match self {
            Self::Rdtsc => "rdtsc",
        }
    }
}
