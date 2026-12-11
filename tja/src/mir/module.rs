use crate::{
    FunctionIdx, GlobalVariableIdx,
    lir::{GlobalVariable, module::Declarations},
    mir::{Function, Isa},
};
use std::collections::HashMap;

pub(crate) struct Module<I: Isa> {
    decls: Declarations,
    global_vars: HashMap<GlobalVariableIdx, GlobalVariable>,
    funcs: HashMap<FunctionIdx, Function<I>>,
}

impl<I: Isa> Module<I> {
    pub(crate) fn new(
        decls: Declarations,
        global_vars: HashMap<GlobalVariableIdx, GlobalVariable>,
        funcs: HashMap<FunctionIdx, Function<I>>,
    ) -> Self {
        Self {
            decls,
            global_vars,
            funcs,
        }
    }
}
