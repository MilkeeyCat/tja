from io import TextIOWrapper

from dgen.writer import Writer

from .instruction import INSTRUCTIONS


def generate_assembly(buf: TextIOWrapper):
    writer = Writer(buf)

    writer.writeln("impl Emitter<'_> {")
    writer.indent()
    writer.writeln('#[allow(unused_variables, reason = "generated code")]')
    writer.writeln(
        "fn emit_target_instr(&mut self, func: FunctionIdx, instr: &TargetInstruction) -> fmt::Result {"
    )
    writer.indent()
    writer.writeln('write!(self.out, "\\t{} ", instr.mnemonic())?;')
    writer.writeln()
    writer.writeln("match instr {")
    writer.indent()

    for instr in INSTRUCTIONS:
        writer.writeln(f"TargetInstruction::{instr.name}(instr) => {{")
        writer.indent()

        first = True

        for idx, op in enumerate(instr.operands):
            asm = op.asm(f"instr.op{idx}")

            if asm is not None:
                if first is not True:
                    writer.writeln('write!(self.out, ", ")?;')

                writer.writeln(asm + "?;")

                first = False

        writer.dedent()
        writer.writeln("}")

    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("writeln!(self.out)")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
