use crate::{
    FunctionIdx,
    asm::{self, Assembler, Section},
    mir::{self, BlockId, Module, PhysicalRegister},
    target::amd64::{
        Backend, EffectiveAddress, Instruction, Memory, Register, RegisterClass,
        instruction::{self as instr, TargetInstruction},
        operands::{Base, OperandSize},
    },
};
use std::{
    collections::HashMap,
    fmt::{self, Write},
};

include!(concat!(env!("OUT_DIR"), "/amd64/asm.rs"));

pub(crate) struct Emitter<'a> {
    out: &'a mut String,
    module: &'a Module<Backend>,
    labels: Labels,
}

impl Emitter<'_> {
    fn emit_reg(&mut self, reg: mir::Register<Register>) -> fmt::Result {
        match reg {
            mir::Register::Virtual(_) => panic!("vregs must've been rewritten by regalloc"),
            mir::Register::Physical(preg) => write!(self.out, "{}", preg),
        }
    }

    fn emit_address(&mut self, addr: &EffectiveAddress) -> fmt::Result {
        write!(self.out, "[")?;

        let &EffectiveAddress {
            ref base,
            index,
            scale,
            displacement,
        } = addr;

        match *base {
            Base::Register(reg) => self.emit_reg(reg)?,
            Base::Function(func) => write!(self.out, "{}", self.module.decls.funcs[func].name)?,
            Base::Global(global) => {
                write!(self.out, "{}", self.module.decls.global_vars[global].name)?
            }
        }

        if let Some(index) = index {
            write!(self.out, " + {} * {}", index, u8::from(scale))?;
        }

        if let Some(displacement) = displacement {
            write!(self.out, " + {}", displacement)?;
        }

        write!(self.out, "]")
    }

    fn emit_memory(&mut self, mem: &Memory, size: OperandSize) -> fmt::Result {
        write!(self.out, "{} ptr ", size)?;
        self.emit_address(&mem.0)
    }
}

impl<'a> asm::Emitter<'a, Backend> for Emitter<'a> {
    const ASSEMBLER: Assembler = Assembler::GnuAs;

    fn new(module: &'a Module<Backend>, out: &'a mut String) -> Self {
        Self {
            out,
            module,
            labels: Labels::new(module),
        }
    }

    fn emit_function_preamble(&mut self, func: FunctionIdx) -> fmt::Result {
        let name = &self.module.decls.funcs[func].name;

        writeln!(self.out, ".global {}", name)?;
        writeln!(self.out, "{}:", name)
    }

    fn emit_label(&mut self, func: FunctionIdx, block: BlockId) -> fmt::Result {
        writeln!(self.out, "{}:", self.labels.get(func, block))
    }

    fn emit_section(&mut self, section: Section) -> fmt::Result {
        let section = match section {
            Section::Text => "text",
        };

        writeln!(self.out, ".section .{}", section)
    }

    fn emit_instr(&mut self, func: FunctionIdx, instr: &Instruction) -> fmt::Result {
        match instr {
            Instruction::Params(_) => Ok(()),
            Instruction::Return(_) => self.emit_target_instr(func, &instr::ret::new().into()),
            &Instruction::ResizeRegister { dest, reg, size: _ } => {
                let dest = dest.as_physical().unwrap();
                let src = reg.as_physical().unwrap().resize(dest.size());

                if dest != src {
                    let instr = match dest.class() {
                        RegisterClass::GPR8 => instr::mov_rr8::new(dest, src).into(),
                        RegisterClass::GPR16 => instr::mov_rr16::new(dest, src).into(),
                        RegisterClass::GPR32 => instr::mov_rr32::new(dest, src).into(),
                        RegisterClass::GPR64 => instr::mov_rr64::new(dest, src).into(),
                        _ => unreachable!(),
                    };

                    self.emit_target_instr(func, &instr)?;
                }

                Ok(())
            }
            Instruction::Target(instr) => self.emit_target_instr(func, instr),
        }
    }
}

struct Labels(HashMap<(FunctionIdx, BlockId), String>);

impl Labels {
    fn new(module: &Module<Backend>) -> Self {
        let mut labels = HashMap::new();

        for (&func_idx, func) in &module.funcs {
            for (block_idx, block) in func.blocks_iter().enumerate() {
                labels.insert(
                    (func_idx, block),
                    format!(".L{}_{}", func_idx.raw(), block_idx),
                );
            }
        }

        Self(labels)
    }

    fn get(&self, func: FunctionIdx, block: BlockId) -> &str {
        &self.0[&(func, block)]
    }
}
