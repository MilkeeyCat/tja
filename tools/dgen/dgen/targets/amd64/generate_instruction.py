import importlib

from io import TextIOWrapper

from dgen.writer import Writer

from .instruction import INSTRUCTIONS


def generate_instruction(buf: TextIOWrapper):
    importlib.import_module(".instructions", __package__)
    writer = Writer(buf)

    writer.writeln(
        '#[allow(non_camel_case_types, reason="easier to read, feels more asm-like")]'
    )
    writer.writeln('#[allow(dead_code, reason="generated code")]')
    writer.writeln("#[derive(Debug, From)]")
    writer.writeln("pub(crate) enum TargetInstruction {")
    writer.indent()

    for instr in INSTRUCTIONS:
        writer.writeln(f"{instr.name}({instr.name}),")

    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("impl TargetInstruction {")
    writer.indent()
    writer.writeln("fn name(&self) -> &'static str {")
    writer.indent()
    writer.writeln("match self {")
    writer.indent()

    for instr in INSTRUCTIONS:
        writer.writeln(f'Self::{instr.name}(_) => "{instr.name}",')

    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("pub(super) fn mnemonic(&self) -> &'static str {")
    writer.indent()
    writer.writeln("match self {")
    writer.indent()

    for instr in INSTRUCTIONS:
        writer.writeln(f'Self::{instr.name}(_) => "{instr.mnemonic}",')

    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln(
        "fn fmt_operands<I: Isa<Register = amd64::Register>>(&self, f: &mut OperandFormatter<'_, I>) -> fmt::Result {"
    )
    writer.indent()
    writer.writeln("match self {")
    writer.indent()

    for instr in INSTRUCTIONS:
        ops = ", ".join([f"op{idx}" for idx in range(len(instr.operands))])
        writer.writeln(f"Self::{instr.name}({instr.name}{{{ops}}}) => {{")
        writer.indent()

        for idx, op in enumerate(instr.operands):
            fmt_kind, expr = op.fmt(f"op{idx}")

            writer.writeln(f"f.{fmt_kind.value}({expr})?;")

        writer.dedent()
        writer.writeln("}")

    writer.dedent()
    writer.writeln("};")
    writer.writeln()
    writer.writeln("Ok(())")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("fn operands(&self) -> Vec<Operand<amd64::Register>> {")
    writer.indent()
    writer.writeln("let mut operands = Vec::new();")
    writer.writeln()
    writer.writeln("match self {")
    writer.indent()

    for instr in INSTRUCTIONS:
        writer.writeln(f"Self::{instr.name}(instr) => {{")
        writer.indent()

        for idx, op in enumerate(instr.operands):
            ra_op = op.regalloc_operand(f"op{idx}")

            if ra_op is not None:
                writer.writeln(f"{ra_op};")

        writer.dedent()
        writer.writeln("}")

    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("operands")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln('#[allow(unused_variables, reason = "generated code")]')
    writer.writeln(
        "fn rewrite_vregs(&mut self, f: impl Fn(VregIdx, OperandKind) -> amd64::Register) {"
    )
    writer.indent()
    writer.writeln("match self {")
    writer.indent()

    for instr in INSTRUCTIONS:
        writer.writeln(f"Self::{instr.name}(instr) => {{")
        writer.indent()

        for idx, op in enumerate(instr.operands):
            rewrite = op.rewrite_vregs()

            if rewrite is not None:
                writer.writeln(f"instr.op{idx}.{rewrite};")

        writer.dedent()
        writer.writeln("}")

    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()

    generate_instructions(writer)


def generate_instructions(writer: Writer):
    for instr in INSTRUCTIONS:
        writer.writeln(
            '#[allow(non_camel_case_types, reason="easier to read, feels more asm-like")]'
        )
        writer.writeln('#[allow(dead_code, reason="generated code")]')
        writer.writeln("#[derive(Debug)]")
        writer.writeln(f"pub(crate) struct {instr.name} {{")
        writer.indent()

        for idx, operand in enumerate(instr.operands):
            writer.writeln(f"pub(super) op{idx}: {operand.type()},")

        writer.dedent()
        writer.writeln("}")
        writer.writeln()
        writer.writeln('#[allow(dead_code, reason="generated code")]')
        writer.writeln(f"impl {instr.name} {{")
        writer.indent()
        writer.write("pub(super) fn new(")

        for idx, operand in enumerate(instr.operands):
            writer.buf.write(f"op{idx}: impl Into<{operand.type()}>, ")

        writer.buf.write(") -> Self {\n")
        writer.indent()
        writer.writeln("Self {")
        writer.indent()

        for idx, operand in enumerate(instr.operands):
            writer.writeln(f"op{idx}: op{idx}.into(),")

        writer.dedent()
        writer.writeln("}")
        writer.dedent()
        writer.writeln("}")
        writer.dedent()
        writer.writeln("}")
        writer.writeln()

        writer.writeln(f"impl From<{instr.name}> for Instruction {{")
        writer.indent()
        writer.writeln(f"fn from(instr: {instr.name}) -> Self {{")
        writer.indent()
        writer.writeln(f"Self::Target(TargetInstruction::{instr.name}(instr))")
        writer.dedent()
        writer.writeln("}")
        writer.dedent()
        writer.writeln("}")
        writer.writeln()
