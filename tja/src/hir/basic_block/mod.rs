mod amd64;

use crate::{
    Architecture,
    hir::{
        Constant, Function, Instruction, InstructionId, Terminator, TyIdx, TyStorage, Value,
        intrinsic::IntrinsicExt, module::Declarations,
    },
    target::Target,
};
use slotmap::new_key_type;

new_key_type! {
    pub struct BlockId;
}

pub(super) struct Block {
    pub(super) params: Vec<Value>,
    pub(super) first_instr: Option<InstructionId>,
    pub(super) last_instr: Option<InstructionId>,
    terminator: Option<Terminator>,
}

impl Block {
    pub(super) fn new(block: BlockId, params: Vec<TyIdx>) -> Self {
        Self {
            params: params
                .into_iter()
                .enumerate()
                .map(|(idx, ty)| Value::Param { ty, block, idx })
                .collect(),
            first_instr: None,
            last_instr: None,
            terminator: None,
        }
    }

    pub(super) fn terminator(&self) -> &Terminator {
        self.terminator.as_ref().unwrap()
    }

    pub(super) fn set_terminator(&mut self, terminator: Terminator) {
        self.terminator = Some(terminator);
    }
}

pub(crate) trait InternalInstructionInserter {
    fn insert_instr(
        &mut self,
        func: &mut Function,
        ty_storage: &mut TyStorage,
        instr: Instruction,
        ty: Option<TyIdx>,
    ) -> InstructionId;
    fn insert_terminator(&mut self, func: &mut Function, terminator: Terminator);
}

#[allow(private_bounds)]
pub trait InstructionInserter: InternalInstructionInserter {}

impl<I: InternalInstructionInserter> InstructionInserter for I {}

pub struct BlockBuilder<'a, I: InstructionInserter> {
    pub(crate) inserter: I,
    target: Option<&'a dyn Target>,
    pub(crate) func: &'a mut Function,
    decls: &'a Declarations,
    pub(crate) ty_storage: &'a mut TyStorage,
}

impl<'a, I: InstructionInserter> BlockBuilder<'a, I> {
    pub(super) fn new(
        inserter: I,
        target: Option<&'a dyn Target>,
        func: &'a mut Function,
        decls: &'a Declarations,
        ty_storage: &'a mut TyStorage,
    ) -> Self {
        Self {
            inserter,
            target,
            func,
            decls,
            ty_storage,
        }
    }

    fn insert_instr(&mut self, instr: Instruction, ty: Option<TyIdx>) -> InstructionId {
        self.inserter
            .insert_instr(self.func, self.ty_storage, instr, ty)
    }

    pub fn const_(&mut self, const_: Constant, ty: TyIdx) -> Value {
        if let Err(err) = const_.validate(ty, self.ty_storage) {
            panic!("{}", err.display(&const_, self.decls, self.ty_storage));
        }

        let instr = self.insert_instr(Instruction::Const { const_ }, Some(ty));

        self.func.instr_results(instr)[0]
    }

    pub fn ret(mut self, value: Option<Value>) {
        let sig = &self.decls.function(self.func.idx).sig;

        assert_eq!(
            sig.return_,
            value.map(|value| value.ty()),
            "signatures are not equal"
        );

        let terminator = Terminator::Return(value);

        self.inserter.insert_terminator(self.func, terminator);
    }

    pub fn amd64(&mut self) -> amd64::Builder<'_, 'a, I> {
        assert!(
            self.target
                .is_some_and(|target| target.arch() == Architecture::Amd64),
            "to access amd64 intrinsics use amd64 target"
        );

        amd64::Builder(self)
    }
}

pub struct AppendInstructionInserter<'a> {
    decls: &'a Declarations,
    block: BlockId,
}

impl<'a> AppendInstructionInserter<'a> {
    pub(super) fn new(decls: &'a Declarations, block: BlockId) -> Self {
        Self { decls, block }
    }
}

impl InternalInstructionInserter for AppendInstructionInserter<'_> {
    fn insert_instr(
        &mut self,
        func: &mut Function,
        ty_storage: &mut TyStorage,
        instr: Instruction,
        ty: Option<TyIdx>,
    ) -> InstructionId {
        let results = match &instr {
            Instruction::Const { .. } => vec![ty.unwrap()],
            Instruction::Intrinsic(intrinsic) => intrinsic.result_tys(ty_storage, ty),
        };
        let instr = func.create_instr(instr);

        func.append_instr(instr, self.block);

        if !results.is_empty() {
            func.create_instr_results(
                instr,
                results
                    .into_iter()
                    .enumerate()
                    .map(|(idx, ty)| Value::Instruction {
                        ty,
                        instr,
                        result_idx: idx,
                    })
                    .collect(),
            );
        }

        instr
    }

    fn insert_terminator(&mut self, func: &mut Function, terminator: Terminator) {
        func.block_mut(self.block).set_terminator(terminator);
    }
}

pub(crate) struct BlocksIter<'a> {
    func: &'a Function,
    next: Option<BlockId>,
}

impl<'a> BlocksIter<'a> {
    pub(super) fn new(func: &'a Function, start: Option<BlockId>) -> Self {
        Self { func, next: start }
    }
}

impl Iterator for BlocksIter<'_> {
    type Item = BlockId;

    fn next(&mut self) -> Option<Self::Item> {
        let block = self.next?;

        self.next = self.func.next_block(block);

        Some(block)
    }
}
