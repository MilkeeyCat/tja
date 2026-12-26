from collections.abc import Iterator
from io import TextIOWrapper

from dgen.register import REGISTERS, Register
from dgen.register_class import REGISTER_CLASSES
from dgen.writer import Writer


def generate_register(buf: TextIOWrapper):
    writer = Writer(buf)

    writer.writeln('#[allow(dead_code, reason="generated code")]')
    writer.writeln("impl Register {")
    writer.indent()

    for i, reg in enumerate(REGISTERS):
        writer.writeln(f"pub(super) const {reg.name.upper()}: Self = Self({i});")

    writer.writeln()
    writer.writeln("pub(super) fn size(&self) -> OperandSize {")
    writer.indent()
    writer.writeln("match *self {")
    writer.indent()

    for reg in REGISTERS:
        bits_to_size = {
            8: "Byte",
            16: "Word",
            32: "Dword",
            64: "Qword",
        }

        writer.writeln(
            f"Self::{reg.name.upper()} => OperandSize::{bits_to_size[reg.bits]},"
        )

    writer.writeln(f"_ => unreachable!(),")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("pub(super) fn resize(self, size: OperandSize) -> Self {")
    writer.indent()
    writer.writeln("match self {")
    writer.indent()

    for reg in [reg for reg in REGISTERS if reg.bits == 64]:
        regs: dict[int, Register] = {}

        def collect(regs: dict[int, Register], reg: Register):
            if regs.get(reg.bits) is None:
                regs[reg.bits] = reg

                for subreg in reg.subregs:
                    collect(regs, subreg)

        collect(regs, reg)
        writer.write("")

        for i, (_, reg) in enumerate(regs.items()):
            writer.buf.write(f"Self::{reg.name.upper()}")

            if i < len(regs) - 1:
                writer.buf.write(" | ")

        writer.buf.write(" => {\n")
        writer.indent()
        writer.writeln("match size {")
        writer.indent()

        size_to_bits = {
            "Byte": 8,
            "Word": 16,
            "Dword": 32,
            "Qword": 64,
        }

        for variant, bits in size_to_bits.items():
            writer.writeln(
                f"OperandSize::{variant} => Self::{regs[bits].name.upper()},"
            )

        writer.dedent()
        writer.writeln("}")
        writer.dedent()
        writer.writeln("}")

    writer.writeln(f"_ => unreachable!(),")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("fn class(&self) -> RegisterClass {")
    writer.indent()
    writer.writeln("match *self {")
    writer.indent()

    for reg in REGISTERS:
        reg_class = next(
            (reg_class for reg_class in REGISTER_CLASSES if reg in reg_class.registers),
            None,
        )
        assert reg_class is not None

        writer.writeln(
            f"Self::{reg.name.upper()} => RegisterClass::{reg_class.name.upper()},"
        )

    writer.writeln("_ => unreachable!(),")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("fn atoms(&self) -> &'static [RegisterAtom] {")
    writer.indent()
    writer.writeln("match *self {")
    writer.indent()

    for reg in REGISTERS:

        def leaves(reg: Register) -> Iterator[Register]:
            if not reg.subregs:
                yield reg
            else:
                for subreg in reg.subregs:
                    yield from leaves(subreg)

        atoms = [
            f"atoms::{reg.name.upper()}"
            for reg in sorted(set(leaves(reg)), key=lambda reg: reg.name)
        ]

        writer.writeln(f"Self::{reg.name.upper()} => &[{', '.join(atoms)}],")

    writer.writeln(f"_ => unreachable!(),")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")

    writer.writeln()
    writer.writeln("impl fmt::Display for Register {")
    writer.indent()
    writer.writeln("fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {")
    writer.indent()
    writer.writeln("match *self {")
    writer.indent()

    for i, reg in enumerate(REGISTERS):
        writer.writeln(f'Self::{reg.name.upper()} => write!(f, "{reg.name}"),')

    writer.writeln(f"_ => unreachable!(),")

    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")

    writer.writeln()
    generate_atoms(writer)


def generate_atoms(writer: Writer):
    writer.writeln("mod atoms {")
    writer.indent()
    writer.writeln("use super::RegisterAtom;")
    writer.writeln()

    for idx, reg in enumerate(filter(lambda reg: not reg.subregs, REGISTERS)):
        writer.writeln(
            f"pub(super) const {reg.name.upper()}: RegisterAtom = RegisterAtom::new({idx});"
        )

    writer.dedent()
    writer.writeln("}")
