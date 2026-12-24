use crate::{
    ir::OperandKind,
    mir::{
        BlockId, Function, Instruction, Isa, PhysicalRegister, Register, RegisterAtom, VregIdx,
        regalloc::{Allocation, Positions},
    },
};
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
                let ops = func.instr(instr).operands();
                let vregs = |kind| {
                    ops.iter()
                        .filter(move |op| op.kind == kind)
                        .filter_map(|op| op.reg.as_virtual())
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
pub(super) struct LiveRanges(Vec<Range<usize>>);

impl LiveRanges {
    fn add(&mut self, range: Range<usize>) {
        if let Some(first) = self.0.first_mut()
            && first.start <= range.end
        {
            first.start = cmp::min(first.start, range.start);
            first.end = cmp::max(first.end, range.end);

            return;
        }

        self.0.insert(0, range);
    }

    fn set_from(&mut self, block_from: usize, from: usize) {
        match self.0.first_mut() {
            Some(range) if range.start == block_from => range.start = from,
            _ => self.0.insert(0, from..from + 1),
        }
    }

    pub(super) fn start(&self) -> usize {
        self.0.first().unwrap().start
    }

    pub(super) fn end(&self) -> usize {
        self.0.last().unwrap().end
    }

    pub(super) fn covers(&self, pos: usize) -> bool {
        self.0.iter().any(|r| r.contains(&pos))
    }

    pub(super) fn intersection(&self, other: &Self) -> Option<usize> {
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

    fn split(&mut self, at: usize) -> Self {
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
    pub(super) position: usize,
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

    pub(super) fn split(&mut self, at: usize) -> Self {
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
    pub(super) vregs: Vec<VregInterval<PR>>,
    pub(super) fixed: HashMap<RegisterAtom, LiveRanges>,
}

impl<PR: PhysicalRegister> Intervals<PR> {
    pub(super) fn new<I: Isa<Register = PR>>(func: &Function<I>, positions: &Positions) -> Self {
        let liveness = Liveness::new(func);
        let mut vregs = HashMap::new();
        let mut fixed = HashMap::new();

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
                let ops = func.instr(instr).operands();

                fn for_each_ranges<PR: PhysicalRegister>(
                    vregs: &mut HashMap<VregIdx, VregInterval<PR>>,
                    fixed: &mut HashMap<RegisterAtom, LiveRanges>,
                    reg: Register<PR>,
                    f: impl Fn(&mut LiveRanges),
                ) {
                    match reg {
                        Register::Virtual(vreg) => f(&mut vregs
                            .entry(vreg)
                            .or_insert_with(|| VregInterval::new(vreg))
                            .ranges),
                        Register::Physical(reg) => {
                            for &atom in reg.atoms() {
                                f(fixed.entry(atom).or_default())
                            }
                        }
                    }
                }

                for op in &ops {
                    if op.kind == OperandKind::Def {
                        for_each_ranges(&mut vregs, &mut fixed, op.reg, |ranges| {
                            ranges.set_from(positions.blocks[block].start, pos)
                        });
                    }
                }

                for op in &ops {
                    if op.kind == OperandKind::Use {
                        for_each_ranges(&mut vregs, &mut fixed, op.reg, |ranges| {
                            ranges.add(positions.blocks[block].start..pos)
                        });
                    }
                }

                for op in &ops {
                    if let Register::Virtual(vreg) = &op.reg {
                        let interval = vregs.get_mut(vreg).unwrap();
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
            }

            for &param in func.block_params(block) {
                vregs
                    .entry(param)
                    .or_insert(VregInterval::new(param))
                    .ranges
                    .set_from(positions.blocks[block].start, positions.blocks[block].start);
            }
        }

        let mut vregs: Vec<_> = vregs.into_values().collect();

        vregs.sort_by_key(|interval| interval.ranges.start());

        Self { vregs, fixed }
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

        impl LiveRanges {
            fn new(ranges: Vec<Range<usize>>) -> Self {
                Self(ranges)
            }
        }

        #[test]
        fn add() {
            let mut ranges = LiveRanges::new(vec![8..16]);

            ranges.add(6..8);
            assert_eq!(ranges.0, vec![6..16]);

            ranges.add(6..10);
            assert_eq!(ranges.0, vec![6..16]);

            ranges.add(2..4);
            assert_eq!(ranges.0, vec![2..4, 6..16]);
        }

        #[test]
        fn set_from() {
            let mut ranges = LiveRanges::new(vec![2..16]);

            ranges.set_from(2, 6);
            assert_eq!(ranges.0, vec![6..16]);

            ranges.set_from(2, 4);
            assert_eq!(ranges.0, vec![4..5, 6..16]);
        }

        #[test]
        fn intersection() {
            let a = LiveRanges::new(vec![2..8, 10..18]);
            let b = LiveRanges::new(vec![6..12, 14..20]);

            assert_eq!(a.intersection(&b), Some(6));

            let a = LiveRanges::new(vec![2..8, 10..18, 24..30]);
            let b = LiveRanges::new(vec![12..14]);

            assert_eq!(a.intersection(&b), Some(12));

            let a = LiveRanges::new(vec![6..12]);
            let b = LiveRanges::new(vec![14..20]);

            assert_eq!(a.intersection(&b), None);

            let a = LiveRanges::new(vec![2..6]);
            let b = LiveRanges::new(vec![6..10]);

            assert_eq!(a.intersection(&b), None);
        }

        #[test]
        fn split() {
            let mut ranges = LiveRanges::new(vec![0..8, 12..16, 24..40]);

            assert_eq!(ranges.split(24), LiveRanges::new(vec![24..40]));
            assert_eq!(ranges, LiveRanges::new(vec![0..8, 12..16]));

            assert_eq!(ranges.split(6), LiveRanges::new(vec![6..8, 12..16]));
            assert_eq!(ranges, LiveRanges::new(vec![0..6]));
        }
    }
}
