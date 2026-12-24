use crate::{
    FunctionIdx,
    lir::module::Declarations,
    mir::{
        Block, BlockId, Instruction, InstructionId, Isa, VregIdx, Vregs,
        basic_block::BlocksIter,
        instruction::{DisplayInstruction, InstructionsIter},
        module::Module,
    },
};
use slotmap::SlotMap;
use std::fmt;

struct InstructionNode<I: Instruction> {
    instr: I,
    prev: Option<InstructionId>,
    next: Option<InstructionId>,
    block: Option<BlockId>,
}

struct BlockNode {
    block: Block,
    prev: Option<BlockId>,
    next: Option<BlockId>,
}

pub(crate) struct Function<I: Isa> {
    instrs: SlotMap<InstructionId, InstructionNode<I::Instruction>>,
    blocks: SlotMap<BlockId, BlockNode>,
    first_block: Option<BlockId>,
    last_block: Option<BlockId>,
    pub(crate) vregs: Vregs<I>,
}

impl<I: Isa> Function<I> {
    pub(super) fn new() -> Self {
        Self {
            instrs: SlotMap::with_key(),
            blocks: SlotMap::with_key(),
            first_block: None,
            last_block: None,
            vregs: Vregs::new(),
        }
    }

    pub(super) fn create_block(&mut self, params: Vec<VregIdx>) -> BlockId {
        self.blocks.insert(BlockNode {
            block: Block::new(params),
            prev: None,
            next: None,
        })
    }

    fn create_instr<Instr: Into<I::Instruction>>(&mut self, instr: Instr) -> InstructionId {
        self.instrs.insert(InstructionNode {
            instr: instr.into(),
            prev: None,
            next: None,
            block: None,
        })
    }

    fn append_block(&mut self, block: BlockId) {
        self.blocks[block].prev = self.last_block;

        if let Some(last) = self.last_block {
            self.blocks[last].next = Some(block);
        } else {
            self.first_block = Some(block);
        }

        self.last_block = Some(block);
    }

    pub(super) fn append_instr(&mut self, instr: InstructionId, block_id: BlockId) {
        let block = &mut self.blocks[block_id].block;
        let node = &mut self.instrs[instr];

        node.prev = block.last_instr;
        node.block = Some(block_id);

        if let Some(last) = block.last_instr {
            self.instrs[last].next = Some(instr);
        } else {
            block.first_instr = Some(instr);
        }

        block.last_instr = Some(instr);
    }

    fn insert_block_before(&mut self, block: BlockId, before: BlockId) {
        let after = self.blocks[before].prev;

        {
            let node = &mut self.blocks[block];

            node.prev = after;
            node.next = Some(before);
        }

        self.blocks[before].prev = Some(block);

        match after {
            Some(after) => self.blocks[after].next = Some(block),
            None => self.first_block = Some(block),
        }
    }

    fn insert_instr_before(&mut self, instr: InstructionId, before: InstructionId) {
        let block = self.instrs[before].block.unwrap();
        let after = self.instrs[before].prev;

        {
            let node = &mut self.instrs[instr];

            node.block = Some(block);
            node.prev = after;
            node.next = Some(before);
        }

        self.instrs[before].prev = Some(instr);

        match after {
            Some(after) => self.instrs[after].next = Some(instr),
            None => self.blocks[block].block.first_instr = Some(instr),
        }
    }

    fn entry_block(&self) -> Option<BlockId> {
        self.first_block
    }

    pub(super) fn block(&self, block: BlockId) -> &Block {
        &self.blocks[block].block
    }

    fn first_instr(&self, block: BlockId) -> Option<InstructionId> {
        self.blocks[block].block.first_instr
    }

    fn last_block(&self) -> Option<BlockId> {
        self.last_block
    }

    fn last_instr(&self, block: BlockId) -> Option<InstructionId> {
        self.blocks[block].block.last_instr
    }

    fn prev_block(&self, block: BlockId) -> Option<BlockId> {
        self.blocks[block].prev
    }

    fn prev_instr(&self, instr: InstructionId) -> Option<InstructionId> {
        self.instrs[instr].prev
    }

    pub(crate) fn block_params(&self, block: BlockId) -> &[VregIdx] {
        &self.block(block).params
    }

    pub(crate) fn next_block(&self, block: BlockId) -> Option<BlockId> {
        self.blocks[block].next
    }

    pub(crate) fn next_instr(&self, instr: InstructionId) -> Option<InstructionId> {
        self.instrs[instr].next
    }

    pub(super) fn blocks_iter(&self) -> BlocksIter<'_, I> {
        BlocksIter {
            func: self,
            next: self.first_block,
        }
    }

    pub(super) fn instrs_iter(&self, block: BlockId) -> InstructionsIter<'_, I> {
        InstructionsIter {
            func: self,
            next: self.first_instr(block),
        }
    }

    fn instr_block(&self, instr: InstructionId) -> Option<BlockId> {
        self.instrs[instr].block
    }

    pub(super) fn instr(&self, instr: InstructionId) -> &I::Instruction {
        &self.instrs[instr].instr
    }

    pub(super) fn instr_mut(&mut self, instr: InstructionId) -> &mut I::Instruction {
        &mut self.instrs[instr].instr
    }

    fn display_instr<'a>(
        &'a self,
        instr: InstructionId,
        decls: &'a Declarations,
    ) -> DisplayInstruction<'a, I> {
        DisplayInstruction {
            func: self,
            decls,
            instr,
        }
    }
}

enum CursorPosition {
    Nowhere,
    Block(BlockId),
    Instruction(InstructionId),
}

pub(crate) struct FunctionCursor<'a, I: Isa> {
    pub(crate) func: &'a mut Function<I>,

    pos: CursorPosition,
}

impl<'a, I: Isa> FunctionCursor<'a, I> {
    pub(super) fn new(func: &'a mut Function<I>) -> Self {
        Self {
            func,
            pos: CursorPosition::Nowhere,
        }
    }

    fn current_block(&self) -> Option<BlockId> {
        match self.pos {
            CursorPosition::Nowhere => None,
            CursorPosition::Block(block) => Some(block),
            CursorPosition::Instruction(instr) => self.func.instr_block(instr),
        }
    }

    fn current_instr(&self) -> Option<InstructionId> {
        match self.pos {
            CursorPosition::Nowhere | CursorPosition::Block(_) => None,
            CursorPosition::Instruction(instr) => Some(instr),
        }
    }

    pub(super) fn insert_block(&mut self, block: BlockId) {
        match self.current_block() {
            Some(cur) => self.func.insert_block_before(block, cur),
            None => self.func.append_block(block),
        }
    }

    pub(crate) fn insert_instr<Instr: Into<I::Instruction>>(&mut self, instr: Instr) {
        let instr = self.func.create_instr(instr);

        match self.current_instr() {
            Some(cur) => self.func.insert_instr_before(instr, cur),
            None => self.func.append_instr(instr, self.current_block().unwrap()),
        }
    }

    pub(super) fn prev_block(&mut self) -> Option<BlockId> {
        let prev = match self.current_block() {
            Some(block) => self.func.prev_block(block),
            None => self.func.last_block(),
        };

        if let Some(block) = prev {
            self.pos = CursorPosition::Block(block);
        }

        prev
    }

    fn prev_instr(&mut self) -> Option<InstructionId> {
        let prev = match self.current_instr() {
            Some(instr) => self.func.prev_instr(instr),
            None => self.func.last_instr(self.current_block().unwrap()),
        };

        if let Some(instr) = prev {
            self.pos = CursorPosition::Instruction(instr);
        }

        prev
    }

    pub(super) fn next_block(&mut self) -> Option<BlockId> {
        let next = match self.current_block() {
            Some(block) => self.func.next_block(block),
            None => self.func.entry_block(),
        };

        if let Some(block) = next {
            self.pos = CursorPosition::Block(block);
        }

        next
    }

    pub(super) fn next_instr(&mut self) -> Option<InstructionId> {
        let next = match self.current_instr() {
            Some(instr) => self.func.next_instr(instr),
            None => self.func.first_instr(self.current_block().unwrap()),
        };

        if let Some(instr) = next {
            self.pos = CursorPosition::Instruction(instr);
        }

        next
    }
}

pub(crate) struct DisplayFunction<'a, I: Isa> {
    pub(super) module: &'a Module<I>,
    pub(super) func: FunctionIdx,
}

impl<I: Isa> fmt::Display for DisplayFunction<'_, I> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let decl = &self.module.decls.funcs[self.func];
        let func = self.module.funcs.get(&self.func);

        if func.is_some() {
            write!(f, "define")?;
        } else {
            write!(f, "declare")?;
        }

        write!(f, " {}", decl.name)?;

        if let Some(func) = func {
            writeln!(f, " {{")?;

            for (idx, block) in func.blocks_iter().enumerate() {
                write!(f, "bb{}(", idx)?;

                let mut iter = func.block(block).params.iter().peekable();

                while let Some(&vreg) = iter.next() {
                    write!(f, "{}: {}", vreg, func.vregs.get(vreg).reg_class)?;

                    if iter.peek().is_some() {
                        write!(f, ", ")?;
                    }
                }

                writeln!(f, "):")?;

                for instr in func.instrs_iter(block) {
                    writeln!(f, "\t{}", func.display_instr(instr, &self.module.decls))?;
                }
            }

            writeln!(f, "}}")?;
        }

        Ok(())
    }
}
