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

#[derive(Debug, PartialEq)]
pub(super) struct LiveRange {
    pub(super) range: Range<Position>,
    pub(super) uses: Vec<Use>,
}

impl LiveRange {
    fn new(range: Range<Position>) -> Self {
        Self {
            range,
            uses: Vec::new(),
        }
    }

    fn split(&mut self, at: Position) -> Self {
        assert!(self.range.start < at && at < self.range.end);

        let idx = self.uses.partition_point(|u| u.position < at);
        let other = Self {
            range: at..self.range.end,
            uses: self.uses.split_off(idx),
        };

        self.range.end = at;

        other
    }
}

#[derive(Debug, Default, PartialEq)]
pub(super) struct LiveRanges(Vec<LiveRange>);

impl LiveRanges {
    fn add_range(&mut self, range: Range<Position>) {
        if let Some(first) = self.0.first_mut()
            && first.range.start <= range.end
        {
            first.range.start = cmp::min(first.range.start, range.start);
            first.range.end = cmp::max(first.range.end, range.end);

            return;
        }

        self.0.insert(0, LiveRange::new(range));
    }

    fn add_use(&mut self, use_: Use) {
        let uses = &mut self.0.first_mut().unwrap().uses;

        if !uses.contains(&use_) {
            uses.insert(0, use_);
        }
    }

    fn set_from(&mut self, block_from: Position, from: Position) {
        match self.0.first_mut() {
            Some(live_range) if live_range.range.start == block_from => {
                live_range.range.start = from
            }
            _ => self.0.insert(0, LiveRange::new(from..from + 1)),
        }
    }

    pub(super) fn start(&self) -> Position {
        self.0.first().unwrap().range.start
    }

    pub(super) fn end(&self) -> Position {
        self.0.last().unwrap().range.end
    }

    pub(super) fn covers(&self, pos: Position) -> bool {
        self.0.iter().any(|lr| lr.range.contains(&pos))
    }

    pub(super) fn intersection(&self, other: &Self) -> Option<Position> {
        let mut s = 0;
        let mut o = 0;

        while s < self.0.len() && o < other.0.len() {
            let start = cmp::max(self.0[s].range.start, other.0[o].range.start);
            let end = cmp::min(self.0[s].range.end, other.0[o].range.end);

            if start < end {
                return Some(start);
            }

            if self.0[s].range.end < other.0[o].range.end {
                s += 1;
            } else {
                o += 1;
            }
        }

        None
    }

    fn split(&mut self, at: Position) -> Self {
        let idx = self.0.partition_point(|lr| lr.range.start < at);
        let mut other = self.0.split_off(idx);
        let last = self.0.last_mut().expect("range must not be empty");

        if last.range.contains(&at) {
            other.insert(0, last.split(at));
        }

        assert!(!other.is_empty());

        Self(other)
    }
}

#[derive(Debug, PartialEq)]
pub(super) struct Use {
    pub(super) position: Position,
}

#[derive(Debug)]
pub(super) struct VregInterval<PR: PhysicalRegister> {
    pub(super) vreg: VregIdx,
    pub(super) ranges: LiveRanges,
    pub(super) allocation: Option<Allocation<PR>>,
}

impl<PR: PhysicalRegister> VregInterval<PR> {
    fn new(vreg: VregIdx) -> Self {
        Self {
            vreg,
            ranges: LiveRanges::default(),
            allocation: None,
        }
    }

    pub(super) fn split(&mut self, at: Position) -> Self {
        Self {
            vreg: self.vreg,
            ranges: self.ranges.split(at),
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
                    .add_range(positions.blocks[block].clone());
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
                        ranges(&mut vregs, op.vreg).add_range(positions.blocks[block].start..pos);
                    }
                }

                for op in &ops {
                    let interval = vregs.get_mut(&op.vreg).unwrap();
                    let pos = if op.kind == OperandKind::Def {
                        pos
                    } else {
                        pos - 1
                    };

                    interval.ranges.add_use(Use { position: pos });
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

        fn live_range(range: Range<usize>, uses: impl IntoIterator<Item = Use>) -> LiveRange {
            LiveRange {
                range: pos_range(range),
                uses: uses.into_iter().collect(),
            }
        }

        fn live_ranges(live_ranges: impl IntoIterator<Item = LiveRange>) -> LiveRanges {
            LiveRanges(live_ranges.into_iter().collect())
        }

        fn use_(position: usize) -> Use {
            Use {
                position: pos(position),
            }
        }

        #[test]
        fn add() {
            let mut ranges = live_ranges([live_range(8..16, [use_(10)])]);

            ranges.add_range(pos_range(6..8));
            assert_eq!(ranges.0, vec![live_range(6..16, [use_(10)])]);

            ranges.add_range(pos_range(6..10));
            assert_eq!(ranges.0, vec![live_range(6..16, [use_(10)])]);

            ranges.add_range(pos_range(2..4));
            assert_eq!(
                ranges.0,
                vec![live_range(2..4, []), live_range(6..16, [use_(10)])]
            );
        }

        #[test]
        fn set_from() {
            let mut ranges = live_ranges([live_range(2..16, [use_(12)])]);

            ranges.set_from(pos(2), pos(6));
            assert_eq!(ranges.0, vec![live_range(6..16, [use_(12)])]);

            ranges.set_from(pos(2), pos(4));
            assert_eq!(
                ranges.0,
                vec![live_range(4..5, []), live_range(6..16, [use_(12)])]
            );
        }

        #[test]
        fn intersection() {
            let a = live_ranges([live_range(2..8, []), live_range(10..18, [])]);
            let b = live_ranges([live_range(6..12, []), live_range(14..20, [])]);

            assert_eq!(a.intersection(&b), Some(pos(6)));

            let a = live_ranges([
                live_range(2..8, []),
                live_range(10..18, []),
                live_range(24..30, []),
            ]);
            let b = live_ranges([live_range(12..14, [])]);

            assert_eq!(a.intersection(&b), Some(pos(12)));

            let a = live_ranges([live_range(6..12, [])]);
            let b = live_ranges([live_range(14..20, [])]);

            assert_eq!(a.intersection(&b), None);

            let a = live_ranges([live_range(2..6, [])]);
            let b = live_ranges([live_range(6..10, [])]);

            assert_eq!(a.intersection(&b), None);
        }

        #[test]
        fn split() {
            let mut ranges = live_ranges([
                live_range(0..8, [use_(2), use_(6)]),
                live_range(12..16, [use_(12), use_(14)]),
                live_range(24..40, [use_(30), use_(32)]),
            ]);

            assert_eq!(
                ranges.split(pos(24)),
                live_ranges([live_range(24..40, [use_(30), use_(32)])])
            );
            assert_eq!(
                ranges,
                live_ranges([
                    live_range(0..8, [use_(2), use_(6)]),
                    live_range(12..16, [use_(12), use_(14)])
                ])
            );

            assert_eq!(
                ranges.split(pos(6)),
                live_ranges([
                    live_range(6..8, [use_(6)]),
                    live_range(12..16, [use_(12), use_(14)])
                ])
            );
            assert_eq!(ranges, live_ranges([live_range(0..6, [use_(2)])]));
        }
    }
}
