mod function;

pub(crate) use function::FunctionCtx;

use crate::{
    lir,
    mir::{self, Isa},
};

pub(super) fn module<I: Isa>(module: lir::Module) -> mir::Module<I> {
    let funcs = module
        .funcs
        .into_iter()
        .map(|(idx, func)| (idx, function::build(func, &module.decls)))
        .collect();

    mir::Module::new(module.decls, module.global_vars, funcs)
}
