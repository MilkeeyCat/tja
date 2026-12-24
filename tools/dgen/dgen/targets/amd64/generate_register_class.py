from io import TextIOWrapper

from dgen.register_class import REGISTER_CLASSES
from dgen.writer import Writer


def generate_register_class(buf: TextIOWrapper):
    writer = Writer(buf)

    writer.writeln('#[allow(dead_code, reason="generated code")]')
    writer.writeln("impl RegisterClass {")
    writer.indent()

    for i, reg_class in enumerate(REGISTER_CLASSES):
        writer.writeln(f"pub(super) const {reg_class.name.upper()}: Self = Self({i});")

    writer.writeln()
    writer.writeln("pub(super) fn allocatable_regs(&self) -> &'static [Register] {")
    writer.indent()
    writer.writeln("match *self {")
    writer.indent()

    for i, reg_class in enumerate(REGISTER_CLASSES):
        regs = [f"Register::{reg.name.upper()}" for reg in reg_class.registers]

        writer.writeln(f"Self::{reg_class.name.upper()} => &[{', '.join(regs)}],")

    writer.writeln("_ => unreachable!(),")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.writeln()
    writer.writeln("impl fmt::Display for RegisterClass {")
    writer.indent()
    writer.writeln("fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {")
    writer.indent()
    writer.writeln("match *self {")
    writer.indent()

    for reg_class in REGISTER_CLASSES:
        writer.writeln(
            f'Self::{reg_class.name.upper()} => write!(f, "{reg_class.name.lower()}"),'
        )

    writer.writeln("_ => unreachable!(),")

    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
    writer.dedent()
    writer.writeln("}")
