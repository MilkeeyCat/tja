from .operand import MIROperand, HwOperand


class Instruction:
    name: str
    mnemonic: str
    operands: list[MIROperand]

    def __init__(
        self, name: str, mnemonic: str, operands: list[MIROperand | HwOperand]
    ):
        ops: list[MIROperand] = []

        for op in operands:
            if isinstance(op, HwOperand):
                ops.extend(op.mir_operands())
            else:
                ops.append(op)

        self.name = name
        self.mnemonic = mnemonic
        self.operands = ops

        INSTRUCTIONS.append(self)


INSTRUCTIONS: list[Instruction] = []
