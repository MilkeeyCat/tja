use crate::{
    FunctionIdx,
    mir::{BlockId, Isa, Module},
};
use std::fmt;

pub(crate) enum Assembler {
    GnuAs,
}

pub(crate) enum Section {
    Text,
}

pub(crate) trait Emitter<'a, I: Isa> {
    const ASSEMBLER: Assembler;

    fn new(module: &'a Module<I>, out: &'a mut String) -> Self;

    fn emit_function_preamble(&mut self, func: FunctionIdx) -> fmt::Result;

    fn emit_label(&mut self, func: FunctionIdx, block: BlockId) -> fmt::Result;

    fn emit_section(&mut self, section: Section) -> fmt::Result;

    fn emit_instr(&mut self, func: FunctionIdx, instr: &I::Instruction) -> fmt::Result;
}

struct ModuleEmitter<'a, I: Isa> {
    module: &'a Module<I>,
    emitter: I::AsmEmitter<'a>,
}

impl<I: Isa> ModuleEmitter<'_, I> {
    fn emit_function(&mut self, func_idx: FunctionIdx) -> fmt::Result {
        let func = &self.module.funcs[&func_idx];

        self.emitter.emit_function_preamble(func_idx)?;

        for block in func.blocks_iter() {
            self.emitter.emit_label(func_idx, block)?;

            for instr in func.instrs_iter(block) {
                self.emitter.emit_instr(func_idx, func.instr(instr))?;
            }
        }

        Ok(())
    }

    fn emit(mut self) -> fmt::Result {
        // TODO: emit globals

        self.emitter.emit_section(Section::Text)?;

        for &func in self.module.funcs.keys() {
            self.emit_function(func)?;
        }

        Ok(())
    }
}

pub(crate) struct Source {
    pub(crate) text: String,
    pub(crate) assembler: Assembler,
}

pub(crate) fn emit<I: Isa>(module: &Module<I>) -> Result<Source, fmt::Error> {
    let mut asm = String::new();
    let emitter = ModuleEmitter {
        module,
        emitter: I::AsmEmitter::new(module, &mut asm),
    };

    emitter.emit()?;

    Ok(Source {
        text: asm,
        assembler: <I::AsmEmitter<'_>>::ASSEMBLER,
    })
}
