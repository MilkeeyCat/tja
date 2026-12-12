use crate::{
    FunctionIdx, GlobalVariableIdx,
    lir::{GlobalVariable, module::Declarations},
    mir::{Function, Isa, function::DisplayFunction},
};
use std::{collections::HashMap, fmt};

pub(crate) struct Module<I: Isa> {
    pub(super) decls: Declarations,
    global_vars: HashMap<GlobalVariableIdx, GlobalVariable>,
    pub(super) funcs: HashMap<FunctionIdx, Function<I>>,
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

    #[allow(
        unused,
        reason = "not publicly exported but useful for debugging purposes"
    )]
    pub(crate) fn display(&self) -> DisplayModule<'_, I> {
        DisplayModule(self)
    }

    pub(crate) fn display_function(&self, func: FunctionIdx) -> DisplayFunction<'_, I> {
        DisplayFunction { module: self, func }
    }
}

pub(crate) struct DisplayModule<'a, I: Isa>(&'a Module<I>);

impl<I: Isa> fmt::Display for DisplayModule<'_, I> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut iter = self.0.decls.funcs.indices().peekable();

        while let Some(idx) = iter.next() {
            write!(f, "{}", self.0.display_function(idx))?;

            if iter.peek().is_some() {
                writeln!(f)?;
            }
        }

        Ok(())
    }
}
