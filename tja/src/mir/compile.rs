use crate::{
    lir,
    mir::{self, Isa},
};

pub(crate) fn compile<I: Isa>(module: lir::Module) {
    mir::build::<I>(module);
}
