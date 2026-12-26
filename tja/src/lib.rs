mod asm;
pub mod hir;
mod ir;
mod lir;
mod mir;
pub mod target;

use crate::hir::{Module, TyStorage};
use derive_more::{Display, From};
use std::rc::Rc;
use target::Target;
use tja_macros::define_index_type;

define_index_type! {
    pub struct GlobalVariableIdx = usize;
}

define_index_type! {
    pub struct FunctionIdx = usize;
}

#[derive(PartialEq)]
pub enum Architecture {
    Amd64,
}

#[derive(From, Clone, Copy, Display)]
#[from(u8, i8, u16, i16, u32, i32, i64)]
pub struct Immediate(i64);

pub fn compile(module: Module, ty_storage: &TyStorage, target: Rc<dyn Target>) {
    assert!(
        module
            .target
            .as_ref()
            .is_none_or(|current| Rc::ptr_eq(current, &target)),
        "`compile` must be called with the exact same `dyn Target` `Module` has"
    );

    let module = lir::build(module, ty_storage, target.clone());

    target.compile(module);
}
