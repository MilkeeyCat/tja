use crate::{
    ir::OperandKind,
    mir::{
        BlockId, Function, Instruction, Isa, PhysicalRegister, RegisterAtom, VregIdx,
        regalloc::{Allocation, Position, Positions, VregIntervalIdx},
    },
};
use index_vec::IndexVec;
use slotmap::SecondaryMap;
use std::{
    cmp,
    collections::{HashMap, HashSet},
    ops::Range,
};

struct Liveness {
    live_out: SecondaryMap<BlockId, HashSet<VregIdx>>,
}

impl Liveness {
    fn new(func: &Function<impl Isa>) -> Self {
        let mut defs: SecondaryMap<_, HashSet<_>> = SecondaryMap::new();
        let mut uses: SecondaryMap<_, HashSet<_>> = SecondaryMap::new();

        for block in func.blocks_iter() {
            let defs = defs.entry(block).unwrap().or_default();
            let uses = uses.entry(block).unwrap().or_default();

            defs.extend(func.block_params(block));

            for instr in func.instrs_iter(block) {
                let ops = func.instr(instr).regalloc_operands();
                let vregs = |kind| {
                    ops.iter()
                        .filter_map(move |op| (op.kind == kind).then_some(op.vreg))
                };

                uses.extend(vregs(OperandKind::Use).filter(|vreg| !defs.contains(vreg)));
                defs.extend(vregs(OperandKind::Def));
            }
        }

        let cfg = ControlFlowGraph::new(func);
        let [mut live_in, mut live_out]: [SecondaryMap<_, _>; 2] = std::array::from_fn(|_| {
            func.blocks_iter()
                .map(|block| (block, HashSet::new()))
                .collect()
        });
        let mut changed = true;

        while changed {
            changed = false;

            for block in func
                .blocks_iter()
                // TODO: implement `DoubleEndedIterator` for `BlocksIter`
                .collect::<Vec<_>>()
                .into_iter()
                .rev()
            {
                let out = cfg.blocks[block]
                    .succs
                    .iter()
                    .flat_map(|&block| live_in[block].iter())
                    .copied()
                    .collect();
                let in_ = uses[block]
                    .union(&(&live_out[block] - &defs[block]))
                    .copied()
                    .collect();

                changed |= live_out[block] != out || live_in[block] != in_;
                live_out[block] = out;
                live_in[block] = in_;
            }
        }

        Self { live_out }
    }
}

#[derive(Debug, Default, PartialEq)]
pub(super) struct LiveRanges(Vec<Range<Position>>);

impl LiveRanges {
    fn add(&mut self, range: Range<Position>) {
        if let Some(first) = self.0.first_mut()
            && first.start <= range.end
        {
            first.start = cmp::min(first.start, range.start);
            first.end = cmp::max(first.end, range.end);

            return;
        }

        self.0.insert(0, range);
    }

    fn set_from(&mut self, block_from: Position, from: Position) {
        match self.0.first_mut() {
            Some(range) if range.start == block_from => range.start = from,
            _ => self.0.insert(0, from..from + 1),
        }
    }

    pub(super) fn start(&self) -> Position {
        self.0.first().unwrap().start
    }

    pub(super) fn end(&self) -> Position {
        self.0.last().unwrap().end
    }

    pub(super) fn covers(&self, pos: Position) -> bool {
        self.0.iter().any(|r| r.contains(&pos))
    }

    pub(super) fn intersection(&self, other: &Self) -> Option<Position> {
        let mut s = 0;
        let mut o = 0;

        while s < self.0.len() && o < other.0.len() {
            let start = cmp::max(self.0[s].start, other.0[o].start);
            let end = cmp::min(self.0[s].end, other.0[o].end);

            if start < end {
                return Some(start);
            }

            if self.0[s].end < other.0[o].end {
                s += 1;
            } else {
                o += 1;
            }
        }

        None
    }

    fn split(&mut self, at: Position) -> Self {
        let idx = self.0.partition_point(|range| range.start < at);
        let mut other = self.0.split_off(idx);
        let last = self.0.last_mut().expect("range must not be empty");

        if last.contains(&at) {
            other.insert(0, at..last.end);

            last.end = at;
        }

        assert!(!other.is_empty());

        Self(other)
    }
}

#[derive(Debug)]
pub(super) struct Use {
    pub(super) position: Position,
}

#[derive(Debug)]
pub(super) struct VregInterval<PR: PhysicalRegister> {
    pub(super) vreg: VregIdx,
    pub(super) ranges: LiveRanges,
    pub(super) uses: Vec<Use>,
    pub(super) allocation: Option<Allocation<PR>>,
}

impl<PR: PhysicalRegister> VregInterval<PR> {
    fn new(vreg: VregIdx) -> Self {
        Self {
            vreg,
            ranges: LiveRanges::default(),
            uses: Vec::new(),
            allocation: None,
        }
    }

    pub(super) fn split(&mut self, at: Position) -> Self {
        let uses = {
            let idx = self.uses.partition_point(|u| u.position < at);

            self.uses.split_off(idx)
        };

        Self {
            vreg: self.vreg,
            ranges: self.ranges.split(at),
            uses,
            allocation: None,
        }
    }
}

#[derive(Debug)]
pub(super) struct Intervals<PR: PhysicalRegister> {
    pub(super) vregs: IndexVec<VregIntervalIdx, VregInterval<PR>>,
    pub(super) clobbers: HashMap<RegisterAtom, Vec<Position>>,
}

impl<PR: PhysicalRegister> Intervals<PR> {
    pub(super) fn new<I: Isa<Register = PR>>(func: &Function<I>, positions: &Positions) -> Self {
        let liveness = Liveness::new(func);
        let mut vregs = HashMap::new();
        let mut clobbers: HashMap<RegisterAtom, Vec<_>> = HashMap::new();

        // TODO: implement `DoubleEndedIterator` for `BlocksIter`
        for block in func.blocks_iter().collect::<Vec<_>>().into_iter().rev() {
            for &vreg in &liveness.live_out[block] {
                vregs
                    .entry(vreg)
                    .or_insert(VregInterval::new(vreg))
                    .ranges
                    .add(positions.blocks[block].clone());
            }

            // TODO: implement `DoubleEndedIterator` for `InstructionsIter`
            for instr in func
                .instrs_iter(block)
                .collect::<Vec<_>>()
                .into_iter()
                .rev()
            {
                let pos = positions.instrs[instr];
                let instr = func.instr(instr);
                let ops = instr.regalloc_operands();

                fn ranges<PR: PhysicalRegister>(
                    vregs: &mut HashMap<VregIdx, VregInterval<PR>>,
                    vreg: VregIdx,
                ) -> &mut LiveRanges {
                    &mut vregs
                        .entry(vreg)
                        .or_insert_with(|| VregInterval::new(vreg))
                        .ranges
                }

                for op in &ops {
                    if op.kind == OperandKind::Def {
                        ranges(&mut vregs, op.vreg).set_from(positions.blocks[block].start, pos);
                    }
                }

                for &atom in instr.clobbers().into_iter().flat_map(|preg| preg.atoms()) {
                    clobbers.entry(atom).or_default().insert(0, pos);
                }

                for op in &ops {
                    if op.kind == OperandKind::Use {
                        ranges(&mut vregs, op.vreg).add(positions.blocks[block].start..pos);
                    }
                }

                for op in &ops {
                    let interval = vregs.get_mut(&op.vreg).unwrap();
                    let pos = if op.kind == OperandKind::Def {
                        pos
                    } else {
                        pos - 1
                    };

                    if interval.uses.iter().find(|u| u.position == pos).is_none() {
                        interval.uses.insert(0, Use { position: pos });
                    }
                }
            }

            for &param in func.block_params(block) {
                vregs
                    .entry(param)
                    .or_insert(VregInterval::new(param))
                    .ranges
                    .set_from(positions.blocks[block].start, positions.blocks[block].start);
            }
        }

        let mut vregs: IndexVec<_, _> = vregs.into_values().collect();

        vregs.sort_by_key(|interval| interval.ranges.start());

        Self { vregs, clobbers }
    }
}

struct Block {
    preds: HashSet<BlockId>,
    succs: HashSet<BlockId>,
}

struct ControlFlowGraph {
    blocks: SecondaryMap<BlockId, Block>,
}

impl ControlFlowGraph {
    fn new(func: &Function<impl Isa>) -> Self {
        let mut blocks: SecondaryMap<_, _> = func
            .blocks_iter()
            .map(|block| {
                (
                    block,
                    Block {
                        preds: HashSet::new(),
                        succs: HashSet::new(),
                    },
                )
            })
            .collect();

        for block in func.blocks_iter() {
            for succ in func
                .instr(func.block(block).last_instr.unwrap())
                .branch_succs()
            {
                blocks[block].succs.insert(succ);
                blocks[succ].preds.insert(block);
            }
        }

        Self { blocks }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    mod liveranges {
        use super::*;

        fn pos(pos: usize) -> Position {
            Position(pos)
        }

        fn pos_range(range: Range<usize>) -> Range<Position> {
            pos(range.start)..pos(range.end)
        }

        fn pos_ranges(ranges: impl IntoIterator<Item = Range<usize>>) -> Vec<Range<Position>> {
            ranges.into_iter().map(pos_range).collect()
        }

        impl LiveRanges {
            fn new(ranges: impl IntoIterator<Item = Range<usize>>) -> Self {
                Self(pos_ranges(ranges))
            }
        }

        #[test]
        fn add() {
            let mut ranges = LiveRanges::new([8..16]);

            ranges.add(pos_range(6..8));
            assert_eq!(ranges.0, pos_ranges([6..16]));

            ranges.add(pos_range(6..10));
            assert_eq!(ranges.0, pos_ranges([6..16]));

            ranges.add(pos_range(2..4));
            assert_eq!(ranges.0, pos_ranges([2..4, 6..16]));
        }

        #[test]
        fn set_from() {
            let mut ranges = LiveRanges::new([2..16]);

            ranges.set_from(pos(2), pos(6));
            assert_eq!(ranges.0, pos_ranges([6..16]));

            ranges.set_from(pos(2), pos(4));
            assert_eq!(ranges.0, pos_ranges([4..5, 6..16]));
        }

        #[test]
        fn intersection() {
            let a = LiveRanges::new([2..8, 10..18]);
            let b = LiveRanges::new([6..12, 14..20]);

            assert_eq!(a.intersection(&b), Some(pos(6)));

            let a = LiveRanges::new([2..8, 10..18, 24..30]);
            let b = LiveRanges::new([12..14]);

            assert_eq!(a.intersection(&b), Some(pos(12)));

            let a = LiveRanges::new([6..12]);
            let b = LiveRanges::new([14..20]);

            assert_eq!(a.intersection(&b), None);

            let a = LiveRanges::new([2..6]);
            let b = LiveRanges::new([6..10]);

            assert_eq!(a.intersection(&b), None);
        }

        #[test]
        fn split() {
            let mut ranges = LiveRanges::new([0..8, 12..16, 24..40]);

            assert_eq!(ranges.split(pos(24)), LiveRanges::new([24..40]));
            assert_eq!(ranges, LiveRanges::new([0..8, 12..16]));

            assert_eq!(ranges.split(pos(6)), LiveRanges::new([6..8, 12..16]));
            assert_eq!(ranges, LiveRanges::new([0..6]));
        }
    }
}
