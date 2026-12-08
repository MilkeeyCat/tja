mod function;
mod intrinsic;

pub(crate) use function::FunctionCtx;

use crate::{
    FunctionIdx, GlobalVariableIdx,
    hir::{self, TyStorage, constant::ScalarConst},
    lir::{self, FunctionCursor, ParamRanges},
    target::{Abi, Target},
};
use std::{collections::HashMap, rc::Rc};

impl lir::Module {
    fn define_global_var(&mut self, idx: GlobalVariableIdx, var: lir::GlobalVariable) {
        assert!(
            self.global_vars.insert(idx, var).is_none(),
            "global variable is already defined"
        );
    }

    fn define_function(&mut self, func: FunctionIdx) {
        assert!(
            self.funcs.insert(func, lir::Function::new(func)).is_none(),
            "function is already defined"
        );
    }
}

pub(crate) fn module(
    hir_module: hir::Module,
    ty_storage: &TyStorage,
    target: Rc<dyn Target>,
) -> lir::Module {
    let (decls, param_ranges) = lower_decls(&hir_module.decls, ty_storage, target.abi());
    let mut lir_module = lir::Module::new(decls, hir_module.target.clone());

    lower_global_vars(&hir_module, &mut lir_module, ty_storage, target.abi());

    for (&idx, func) in &hir_module.funcs {
        lir_module.define_function(idx);
        function::build(
            func,
            ty_storage,
            &param_ranges,
            target.abi(),
            FunctionCursor::new(&mut lir_module, idx),
        );
    }

    lir_module
}

fn lower_decls(
    hir_decls: &hir::module::Declarations,
    ty_storage: &TyStorage,
    abi: &dyn Abi,
) -> (lir::module::Declarations, HashMap<FunctionIdx, ParamRanges>) {
    let (funcs, param_ranges) = hir_decls
        .funcs
        .iter_enumerated()
        .map(|(idx, decl)| {
            let (sig, ranges) = abi
                .calling_conv()
                .lower_signature(abi, ty_storage, &decl.sig);

            (
                lir::FunctionDeclaration {
                    name: decl.name.clone(),
                    sig,
                },
                (idx, ranges),
            )
        })
        .unzip();
    let global_vars = hir_decls
        .global_vars
        .iter()
        .map(|decl| lir::GlobalVariableDeclaration {
            name: decl.name.clone(),
        })
        .collect();

    (
        lir::module::Declarations { funcs, global_vars },
        param_ranges,
    )
}

fn lower_global_vars(
    hir_module: &hir::Module,
    lir_module: &mut lir::Module,
    ty_storage: &TyStorage,
    abi: &dyn Abi,
) {
    for (&idx, var) in &hir_module.global_vars {
        let ty = hir_module.decls.global_vars[idx].ty;
        let var = match var {
            hir::GlobalVariable::Zero => {
                let ty_size = abi.hir_ty_size(ty_storage, ty);

                lir::GlobalVariable::Zero(ty_size)
            }
            hir::GlobalVariable::Const(const_) => {
                let values = ty
                    .offset_iter(ty_storage, abi)
                    .zip(const_.scalar_iter())
                    .zip(ty.lir_ty_iter(ty_storage))
                    .map(|((offset, const_), ty)| {
                        let value = match const_ {
                            ScalarConst::GlobalVariable(idx) => {
                                lir::GlobalVariableValue::GlobalVariable(idx)
                            }
                            ScalarConst::Function(idx) => lir::GlobalVariableValue::Function(idx),
                            ScalarConst::Imm(imm) => lir::GlobalVariableValue::Imm(ty, imm),
                        };

                        (offset, value)
                    })
                    .collect();

                lir::GlobalVariable::Value(values)
            }
        };

        lir_module.define_global_var(idx, var);
    }
}
