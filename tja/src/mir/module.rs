use crate::{
    FunctionIdx, GlobalVariableIdx,
    lir::{GlobalVariable, module::Declarations},
    mir::{Function, Isa},
};
use std::collections::HashMap;

pub(super) struct Module<I: Isa> {
    decls: Declarations,
    global_vars: HashMap<GlobalVariableIdx, GlobalVariable>,
    funcs: HashMap<FunctionIdx, Function<I>>,
}
