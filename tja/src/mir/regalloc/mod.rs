mod intervals;

use crate::{
    ir::OperandKind,
    mir::{
        BlockId, Function, FunctionCursor, Instruction, InstructionId, Isa, PhysicalRegister,
        Register, RegisterAtom, RegisterClass, VregIdx,
    },
};
use index_vec::IndexVec;
use indexmap::IndexMap;
use intervals::{Intervals, LiveRanges, VregInterval};
use slotmap::SecondaryMap;
use std::{collections::HashMap, ops::Range};
use tja_macros::define_index_type;

#[derive(Debug, Clone, Copy)]
enum Allocation<PR: PhysicalRegister> {
    Register(PR),
}

#[derive(Debug)]
pub(crate) struct Operand<PR: PhysicalRegister> {
    pub(crate) reg: Register<PR>,
    pub(crate) kind: OperandKind,
}

define_index_type! {
    struct VregIntervalIdx = usize;
}

struct Allocator<'a, I: Isa> {
    func: &'a Function<I>,
    intervals: IndexVec<VregIntervalIdx, VregInterval<I::Register>>,
    unhandled: Vec<VregIntervalIdx>,
    active: Vec<VregIntervalIdx>,
    inactive: Vec<VregIntervalIdx>,
    handled: Vec<VregIntervalIdx>,
    fixed: HashMap<RegisterAtom, LiveRanges>,
}

impl<'a, I: Isa> Allocator<'a, I> {
    fn new(func: &'a Function<I>, positions: &Positions) -> Self {
        let Intervals { vregs, fixed } = Intervals::new(func, positions);
        let intervals: IndexVec<_, _> = vregs.into();

        Self {
            func,
            unhandled: intervals.indices().collect(),
            intervals,
            active: Vec::new(),
            inactive: Vec::new(),
            handled: Vec::new(),
            fixed,
        }
    }

    fn try_alloc_free_reg(&mut self, current: VregIntervalIdx) -> bool {
        let allocatable_regs = self
            .func
            .vregs
            .get(self.intervals[current].vreg)
            .reg_class
            .allocatable_regs();
        let mut free_until_pos: IndexMap<_, _> = allocatable_regs
            .iter()
            .flat_map(|&reg| reg.atoms())
            .map(|&atom| (atom, usize::MAX))
            .collect();
        let interval_atom_ranges = |interval: VregIntervalIdx| {
            let atoms = match self.intervals[interval].allocation {
                Some(Allocation::Register(reg)) => reg.atoms(),
                _ => &[],
            };
            let ranges = &self.intervals[interval].ranges;

            atoms.iter().map(move |&atom| (atom, ranges))
        };

        for (atom, _) in self
            .active
            .iter()
            .flat_map(|&idx| interval_atom_ranges(idx))
            .chain(
                self.fixed
                    .iter()
                    .filter(|(_, ranges)| ranges.covers(self.intervals[current].ranges.start()))
                    .map(|(&atom, ranges)| (atom, ranges)),
            )
        {
            free_until_pos.insert(atom, 0);
        }

        for (atom, ranges) in self
            .inactive
            .iter()
            .flat_map(|&idx| interval_atom_ranges(idx))
            .chain(self.fixed.iter().map(|(&atom, ranges)| (atom, ranges)))
        {
            if let Some(pos) = ranges.intersection(&self.intervals[current].ranges) {
                free_until_pos.insert(atom, std::cmp::min(free_until_pos[&atom], pos));
            }
        }

        let (reg, pos) = allocatable_regs
            .iter()
            .map(|&reg| {
                let free_until = reg
                    .atoms()
                    .iter()
                    .map(|atom| free_until_pos[atom])
                    .min()
                    .unwrap();

                (reg, free_until)
            })
            .max_by_key(|&(_, pos)| pos)
            .unwrap();

        if pos == 0 {
            false
        } else {
            let interval = &mut self.intervals[current];

            interval.allocation = Some(Allocation::Register(reg));

            if interval.ranges.end() > pos {
                self.split(current, pos);
            }

            true
        }
    }

    fn alloc_blocked_reg(&mut self, _: VregIntervalIdx) {
        unimplemented!("spilling is not implemented");
    }

    fn split(&mut self, interval: VregIntervalIdx, at: usize) {
        let other = self.intervals[interval].split(at);
        let idx = self
            .unhandled
            .partition_point(|&idx| self.intervals[idx].ranges.start() > other.ranges.start());
        let other = self.intervals.push(other);

        self.unhandled.insert(idx, other);
    }

    fn run(mut self) -> IndexVec<VregIntervalIdx, VregInterval<I::Register>> {
        while !self.unhandled.is_empty() {
            let current = self.unhandled.remove(0);
            let pos = self.intervals[current].ranges.start();

            for interval in std::mem::take(&mut self.active) {
                let ranges = &self.intervals[interval].ranges;

                if ranges.end() < pos {
                    self.handled.push(interval);
                } else if !ranges.covers(pos) {
                    self.inactive.push(interval);
                } else {
                    self.active.push(interval);
                }
            }

            for interval in std::mem::take(&mut self.inactive) {
                let ranges = &self.intervals[interval].ranges;

                if ranges.end() < pos {
                    self.handled.push(interval);
                } else if ranges.covers(pos) {
                    self.active.push(interval);
                } else {
                    self.inactive.push(interval);
                }
            }

            if !self.try_alloc_free_reg(current) {
                self.alloc_blocked_reg(current);
            }

            if matches!(
                self.intervals[current].allocation,
                Some(Allocation::Register(_))
            ) {
                self.active.push(current);
            }
        }

        self.intervals
    }
}

#[derive(Debug)]
struct VregAllocation<PR: PhysicalRegister> {
    ranges: LiveRanges,
    allocation: Allocation<PR>,
}

#[derive(Debug)]
struct VregAllocations<PR: PhysicalRegister>(HashMap<VregIdx, Vec<VregAllocation<PR>>>);

impl<PR: PhysicalRegister> VregAllocations<PR> {
    fn new(intervals: IndexVec<VregIntervalIdx, VregInterval<PR>>) -> Self {
        let mut allocations: HashMap<_, Vec<_>> = HashMap::new();

        for interval in intervals {
            allocations
                .entry(interval.vreg)
                .or_default()
                .push(VregAllocation {
                    ranges: interval.ranges,
                    allocation: interval
                        .allocation
                        .expect("interval must've been assigned an allocation"),
                });
        }

        for allocations in allocations.values_mut() {
            allocations.sort_by_key(|alloc| alloc.ranges.start());
        }

        Self(allocations)
    }

    fn get(&self, vreg: VregIdx, pos: usize) -> Allocation<PR> {
        self.0[&vreg]
            .iter()
            .find_map(|alloc| alloc.ranges.covers(pos).then_some(alloc.allocation))
            .unwrap()
    }
}

pub(super) fn run(func: &mut Function<impl Isa>) {
    // TODO:
    // - critical edge splitting
    // - moves insertion between interval seams
    // - moves insertion between basic blocks
    // - constraints support

    let positions = Positions::new(func);
    let intervals = Allocator::new(func, &positions).run();
    let allocations = VregAllocations::new(intervals);
    let mut cursor = FunctionCursor::new(func);

    while cursor.next_block().is_some() {
        while let Some(instr) = cursor.next_instr() {
            cursor.func.instr_mut(instr).rewrite_vregs(|vreg, kind| {
                let pos = if kind == OperandKind::Def {
                    positions.instrs[instr]
                } else {
                    positions.instrs[instr] - 1
                };

                match allocations.get(vreg, pos) {
                    Allocation::Register(reg) => reg,
                }
            });
        }
    }
}

struct Positions {
    instrs: SecondaryMap<InstructionId, usize>,
    blocks: SecondaryMap<BlockId, Range<usize>>,
}

impl Positions {
    fn new(func: &Function<impl Isa>) -> Self {
        let mut blocks = SecondaryMap::new();
        let mut instrs = SecondaryMap::new();
        let mut pos = 0;

        for block in func.blocks_iter() {
            let start = pos;

            for instr in func.instrs_iter(block) {
                instrs.insert(instr, pos);

                pos += 2;
            }

            blocks.insert(block, start..pos);
        }

        Self { blocks, instrs }
    }
}
