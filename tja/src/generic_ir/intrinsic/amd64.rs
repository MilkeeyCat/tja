pub enum Intrinsic {
    Rdtsc,
}

impl super::Intrinsic for Intrinsic {
    fn name(&self) -> &'static str {
        match self {
            Self::Rdtsc => "rdtsc",
        }
    }
}
