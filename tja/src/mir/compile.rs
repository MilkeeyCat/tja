use crate::{
    asm, lir,
    mir::{self, Isa, regalloc},
};

pub(crate) fn compile<I: Isa>(module: lir::Module) {
    let mut module = mir::build::<I>(module);

    for func in module.funcs.values_mut() {
        regalloc::run(func);
    }

    asm::emit(&module).unwrap();
}
