use crate::{lir::Ty, target::Register};
use derive_more::Display;

#[derive(Debug, Clone, PartialEq, Display)]
pub(crate) enum ValueKind {
    #[display("reg")]
    Register { reg: Register, offset: usize },
    #[display("stack({} @ {})", size, offset)]
    Stack { offset: usize, size: usize },
    #[display("iret")]
    IndirectReturn(Register),
}

#[derive(Debug, Clone)]
pub(crate) struct Value {
    pub(crate) ty: Ty,
    pub(crate) kind: ValueKind,
}

#[derive(Debug)]
pub(crate) struct Signature {
    pub(crate) params: Vec<Value>,
    pub(crate) returns: Vec<Value>,
}

pub(crate) struct ParamRanges(Vec<usize>);

impl ParamRanges {
    pub(crate) fn new(capacity: usize) -> Self {
        Self(Vec::with_capacity(capacity + 1))
    }

    pub(crate) fn add(&mut self, idx: usize) {
        assert!(self.0.len() < self.0.capacity());

        self.0.push(idx);
    }

    pub(crate) fn finalize(&mut self, idx: usize) {
        assert_eq!(self.0.len() + 1, self.0.capacity());

        self.0.push(idx);
    }

    pub(crate) fn get(&self, idx: usize) -> std::ops::Range<usize> {
        self.0[idx]..self.0[idx + 1]
    }
}
