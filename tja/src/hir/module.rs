use crate::{
    hir::{
        DisplayGlobalVariable, Function, FunctionIdx, GlobalVariable, GlobalVariableIdx, Signature,
        TyIdx, TyStorage, function::DisplayFunction,
    },
    target::Target,
};
use index_vec::IndexVec;
use std::{
    collections::{HashMap, HashSet},
    fmt,
    rc::Rc,
};

pub(crate) struct FunctionDeclaration {
    pub(crate) name: String,
    pub(crate) sig: Signature,
}

pub(crate) struct GlobalVariableDeclaration {
    pub(crate) name: String,
    pub(crate) ty: TyIdx,
}

#[derive(Default)]
pub(crate) struct Declarations {
    names: HashSet<String>,
    pub(crate) funcs: IndexVec<FunctionIdx, FunctionDeclaration>,
    pub(crate) global_vars: IndexVec<GlobalVariableIdx, GlobalVariableDeclaration>,
}

impl Declarations {
    fn declare_function(&mut self, name: String, sig: Signature) -> FunctionIdx {
        assert!(
            !self.names.contains(&name),
            "name '{}' is already declared",
            name,
        );

        let idx = self.funcs.push(FunctionDeclaration {
            name: name.clone(),
            sig,
        });

        self.names.insert(name);

        idx
    }

    fn declare_global_var(&mut self, name: String, ty: TyIdx) -> GlobalVariableIdx {
        assert!(
            !self.names.contains(&name),
            "name '{}' is already declared",
            name,
        );

        let idx = self.global_vars.push(GlobalVariableDeclaration {
            name: name.clone(),
            ty,
        });

        self.names.insert(name);

        idx
    }

    pub(super) fn function(&self, func: FunctionIdx) -> &FunctionDeclaration {
        &self.funcs[func]
    }

    pub(super) fn global_var(&self, var: GlobalVariableIdx) -> &GlobalVariableDeclaration {
        &self.global_vars[var]
    }
}

#[derive(Default)]
pub struct Module {
    pub(crate) target: Option<Rc<dyn Target>>,
    pub(crate) decls: Declarations,
    pub(crate) funcs: HashMap<FunctionIdx, Function>,
    pub(crate) global_vars: HashMap<GlobalVariableIdx, GlobalVariable>,
}

impl Module {
    pub fn new() -> Self {
        Self {
            target: None,
            decls: Declarations::default(),
            funcs: HashMap::new(),
            global_vars: HashMap::new(),
        }
    }

    pub fn with_target(target: Rc<dyn Target>) -> Self {
        Self {
            target: Some(target),
            decls: Declarations::default(),
            funcs: HashMap::new(),
            global_vars: HashMap::new(),
        }
    }

    pub fn display<'a>(&'a self, ty_storage: &'a TyStorage) -> DisplayModule<'a> {
        DisplayModule {
            module: self,
            ty_storage,
        }
    }

    pub fn display_function<'a>(
        &'a self,
        ty_storage: &'a TyStorage,
        func: FunctionIdx,
    ) -> DisplayFunction<'a> {
        DisplayFunction {
            module: self,
            ty_storage,
            func,
        }
    }

    pub fn display_global_var<'a>(
        &'a self,
        ty_storage: &'a TyStorage,
        var: GlobalVariableIdx,
    ) -> DisplayGlobalVariable<'a> {
        DisplayGlobalVariable {
            module: self,
            ty_storage,
            var,
        }
    }
}

pub struct ModuleBuilder<'a> {
    module: &'a mut Module,
    ty_storage: &'a TyStorage,
}

impl<'a> ModuleBuilder<'a> {
    pub fn new(module: &'a mut Module, ty_storage: &'a TyStorage) -> Self {
        Self { module, ty_storage }
    }

    pub fn declare_function(&mut self, name: String, sig: Signature) -> FunctionIdx {
        self.module.decls.declare_function(name, sig)
    }

    pub fn define_function(&mut self, func: FunctionIdx) {
        assert!(
            self.module
                .funcs
                .insert(func, Function::new(func))
                .is_none(),
            "function is already defined"
        );
    }

    pub fn declare_global_variable(&mut self, name: String, ty: TyIdx) -> GlobalVariableIdx {
        self.module.decls.declare_global_var(name, ty)
    }

    pub fn define_global_variable(&mut self, idx: GlobalVariableIdx, var: GlobalVariable) {
        if let GlobalVariable::Const(const_) = &var {
            if let Err(err) = const_.validate(self.module.decls.global_var(idx).ty, self.ty_storage)
            {
                panic!(
                    "{}",
                    err.display(const_, &self.module.decls, self.ty_storage)
                );
            }
        }

        assert!(
            self.module.global_vars.insert(idx, var).is_none(),
            "global variable is already defined"
        );
    }
}

pub struct DisplayModule<'a> {
    module: &'a Module,
    ty_storage: &'a TyStorage,
}

impl fmt::Display for DisplayModule<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for idx in self.module.decls.global_vars.indices() {
            writeln!(
                f,
                "{}",
                self.module.display_global_var(self.ty_storage, idx)
            )?;
        }

        if !self.module.decls.global_vars.is_empty() {
            writeln!(f)?;
        }

        let mut iter = self.module.decls.funcs.indices().peekable();

        while let Some(idx) = iter.next() {
            write!(f, "{}", self.module.display_function(self.ty_storage, idx))?;

            if iter.peek().is_some() {
                writeln!(f)?;
            }
        }

        Ok(())
    }
}
