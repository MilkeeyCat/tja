from abc import ABC, abstractmethod
from enum import Enum, IntFlag

from dgen.register import Register
from dgen.register_class import RegisterClass


class OperandFmtKind(Enum):
    DEF = "def"
    OPERAND = "operand"


class MIROperand(ABC):
    """MIR instruction operand."""

    @abstractmethod
    def type(self) -> str:
        pass

    @abstractmethod
    def fmt(self, op_name: str) -> tuple[OperandFmtKind, str]:
        pass

    def regalloc_operands(self, _op_name: str) -> str | None:
        return None

    def rewrite_vregs(self, _op_name: str) -> str | None:
        return None

    def asm(self, _op_name: str) -> str | None:
        pass


class HwOperand(ABC):
    """Hardware instruction operand.
    One hardware operand can expand into multiple MIR operands.
    """

    @abstractmethod
    def mir_operands(self) -> list[MIROperand]:
        pass


class ImmediateOperand(MIROperand):
    bits: int

    def __init__(self, bits: int) -> None:
        self.bits = bits

    def type(self) -> str:
        return "Immediate"

    def fmt(self, op_name: str) -> tuple[OperandFmtKind, str]:
        return OperandFmtKind.OPERAND, op_name

    def asm(self, op_name: str) -> str | None:
        return f'write!(self.out, "{{}}", {op_name})'


class MemoryOperand(MIROperand):
    bits: int
    operand_size: str

    def __init__(self, bits: int, operand_size: str) -> None:
        self.bits = bits
        self.operand_size = operand_size

    def type(self) -> str:
        return "Memory"

    def fmt(self, op_name: str) -> tuple[OperandFmtKind, str]:
        return (
            OperandFmtKind.OPERAND,
            f"DisplayMemory::new({op_name}, OperandSize::{self.operand_size}, f.decls)",
        )

    def regalloc_operands(self, op_name: str) -> str | None:
        return f"operands.extend(instr.{op_name}.regalloc_operands())"

    def rewrite_vregs(self, op_name: str) -> str | None:
        return f"instr.{op_name}.rewrite_vregs(rewriter)"

    def asm(self, op_name: str) -> str | None:
        return f"self.emit_memory(&{op_name}, OperandSize::{self.operand_size})"


class EffectiveAddressOperand(MIROperand):
    def type(self) -> str:
        return "EffectiveAddress"

    def fmt(self, op_name: str) -> tuple[OperandFmtKind, str]:
        return (
            OperandFmtKind.OPERAND,
            f"DisplayEffectiveAddress::new({op_name}, f.decls)",
        )

    def regalloc_operands(self, op_name: str) -> str | None:
        return f"operands.extend(instr.{op_name}.regalloc_operands())"

    def rewrite_vregs(self, op_name: str) -> str | None:
        return f"instr.{op_name}.rewrite_vregs(rewriter)"

    def asm(self, op_name: str) -> str | None:
        return f"self.emit_address(&{op_name})"


class BlockOperand(MIROperand):
    def type(self) -> str:
        return "BlockId"

    def fmt(self, op_name: str) -> tuple[OperandFmtKind, str]:
        return OperandFmtKind.OPERAND, '"TODO"'

    def asm(self, _op_name: str) -> str | None:
        return 'write!(self.out, "TODO")'


class AccessType(IntFlag):
    Read = 1
    Write = 2
    ReadWrite = Read | Write


class RegisterConstraint(ABC):
    @abstractmethod
    def __str__(self) -> str:
        pass


class FixedRegisterConstraint(RegisterConstraint):
    reg: Register

    def __init__(self, reg: Register) -> None:
        self.reg = reg

    def __str__(self) -> str:
        return f"Fixed(amd64::Register::{self.reg.name.upper()})"


class ReuseRegisterConstraint(RegisterConstraint):
    def __str__(self) -> str:
        return f"Reuse(operands.next_idx() + 1)"


class MIRRegisterOperand(MIROperand):
    constraint: RegisterConstraint | None
    is_def: bool
    is_implicit: bool

    def __init__(
        self, constraint: RegisterConstraint | None, is_def: bool, is_implicit: bool
    ) -> None:
        self.constraint = constraint
        self.is_def = is_def
        self.is_implicit = is_implicit

    def type(self) -> str:
        return "Register"

    def fmt(self, op_name: str) -> tuple[OperandFmtKind, str]:
        if self.is_def:
            return OperandFmtKind.DEF, f"*{op_name}"

        return OperandFmtKind.OPERAND, f"{op_name}"

    def regalloc_operands(self, op_name: str) -> str | None:
        variant = "Def" if self.is_def else "Use"
        constraint = (
            f"Some(OperandConstraint::{self.constraint})"
            if self.constraint is not None
            else "None"
        )

        return f"operands.push(Operand {{ vreg: instr.{op_name}.as_virtual().unwrap(), kind: OperandKind::{variant}, constraint: {constraint} }})"

    def rewrite_vregs(self, op_name: str) -> str | None:
        variant = "Def" if self.is_def else "Use"

        return f"rewriter.rewrite(&mut instr.{op_name}, OperandKind::{variant})"

    def asm(self, op_name: str) -> str | None:
        if self.is_implicit:
            return None

        return f"self.emit_reg({op_name})"


class HwRegisterOperand(HwOperand):
    reg_or_rc: Register | RegisterClass
    access_type: AccessType
    is_implicit: bool

    def __init__(
        self, reg_or_rc: Register | RegisterClass, access_type: AccessType
    ) -> None:
        self.reg_or_rc = reg_or_rc
        self.access_type = access_type
        self.is_implicit = False

    def constraint(self) -> RegisterConstraint | None:
        if isinstance(self.reg_or_rc, Register):
            return FixedRegisterConstraint(self.reg_or_rc)

        return None

    def mir_operands(self) -> list[MIROperand]:
        ops: list[MIROperand] = []

        if self.access_type & AccessType.Write:
            constraint = (
                ReuseRegisterConstraint()
                if AccessType.Read in self.access_type
                else self.constraint()
            )

            ops.append(
                MIRRegisterOperand(
                    constraint,
                    True,
                    self.is_implicit,
                )
            )

        if self.access_type & AccessType.Read:
            is_implicit = AccessType.Write in self.access_type or self.is_implicit

            ops.append(
                MIRRegisterOperand(
                    self.constraint(),
                    False,
                    is_implicit,
                )
            )

        return ops


def implicit(reg_op: HwRegisterOperand) -> HwRegisterOperand:
    reg_op.is_implicit = True

    return reg_op


def r(reg_or_rc: Register | RegisterClass) -> HwRegisterOperand:
    return HwRegisterOperand(reg_or_rc, AccessType.Read)


def w(reg_or_rc: Register | RegisterClass) -> HwRegisterOperand:
    return HwRegisterOperand(reg_or_rc, AccessType.Write)


def rw(reg_or_rc: Register | RegisterClass) -> HwRegisterOperand:
    return HwRegisterOperand(reg_or_rc, AccessType.ReadWrite)
