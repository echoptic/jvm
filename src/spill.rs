//! Where references are while compiled code runs.
//!
//! A collection moves objects, so during a call every reference that is
//! needed later has to be in the frame, where the collector finds and
//! updates it; a copy in a register is worthless after the call. The IR that
//! `translate` makes ignores all that. Here, each reference that is needed
//! after some call gets a place in the frame. It is stored there once, when
//! it comes into being, and after a call it is loaded before its next use,
//! to stay in a register until the next call.
//!
//! Where paths meet, a reference is in a register if it is on all common
//! paths. Those that are marked cold load it just before: a common path does
//! not pay for the calls next to it.
//!
//! (Cranelift offers the same, but loads a reference before every use, even
//! if the only call is on a cold path.)
use crate::jit::MEM;
use cranelift_codegen::cursor::{Cursor, FuncCursor};
use cranelift_codegen::entity::{EntitySet, SecondaryMap};
use cranelift_codegen::ir::{self, Block, BlockArg, Function, Inst, InstBuilder, Opcode, StackSlot, Value, types as ty};
use cranelift_codegen::traversals::Dfs;
use std::cmp::Reverse;
use std::collections::BinaryHeap;
use std::ops::Range;

/// What the pass has to know about a function.
#[derive(Default)]
pub struct Refs {
    /// The references. Block parameters that get one need not be here.
    pub values: Vec<Value>,
    /// Calls during which no collection can happen.
    pub leaves: Vec<Inst>,
}

const NONE: u32 = u32::MAX;

/// A basic block. They are numbered so that, loops aside, control only goes
/// to higher numbers. So are the positions of blocks and instructions.
struct Node {
    block: Block,
    cold: bool,
    start: u32,
    /// The last instruction, which is a branch or a return.
    end: u32,
    last: Inst,
    /// Ranges of `Graph::calls` and `preds`.
    calls: Range<u32>,
    preds: Range<u32>,
}

struct Ref {
    value: Value,
    node: u32,
    at: u32,
    /// What defines it; None: it is a block parameter.
    inst: Option<Inst>,
}

struct Use {
    of: u32,
    node: u32,
    at: u32,
    inst: Inst,
}

struct Graph {
    nodes: Vec<Node>,
    preds: Vec<u32>,
    /// Calls that may collect: position and instruction.
    calls: Vec<(u32, Inst)>,
    refs: Vec<Ref>,
    /// In the order of `refs`, then positions.
    uses: Vec<Use>,
}

impl Graph {
    fn new(f: &mut Function, info: &Refs) -> Graph {
        let mut is_ref = EntitySet::new();
        for &v in &info.values {
            let v = f.dfg.resolve_aliases(v);
            // Null needs no care.
            if f.dfg.value_def(v).inst().is_none_or(|i| f.dfg.insts[i].opcode() != Opcode::Iconst) {
                is_ref.insert(v);
            }
        }
        f.dfg.resolve_all_aliases();
        let mut order: Vec<Block> = Dfs::new().post_order_iter(f).collect();
        order.reverse();
        let mut number = SecondaryMap::with_default(NONE);
        for (i, &b) in order.iter().enumerate() {
            number[b] = i as u32;
        }
        // Block parameters that get a reference are references.
        let mut again = true;
        while std::mem::take(&mut again) {
            for &b in &order {
                let last = f.layout.last_inst(b).unwrap();
                let dfg = &f.dfg;
                for to in dfg.insts[last].branch_destination(&dfg.jump_tables, &dfg.exception_tables) {
                    let args = to.args(&dfg.value_lists);
                    for (a, &p) in args.zip(dfg.block_params(to.block(&dfg.value_lists))) {
                        if matches!(a, BlockArg::Value(v) if is_ref.contains(v)) && is_ref.insert(p) {
                            again = true;
                        }
                    }
                }
            }
        }
        let mut leaves = EntitySet::new();
        leaves.extend(info.leaves.iter().copied());
        let mut g = Graph { nodes: Vec::with_capacity(order.len()), preds: vec![], calls: vec![], refs: vec![], uses: vec![] };
        let mut ids = SecondaryMap::with_default(NONE);
        let mut edges: Vec<(u32, u32)> = vec![];
        let mut at = 0;
        for (n, &block) in order.iter().enumerate() {
            let node = n as u32;
            let (start, first_call) = (at, g.calls.len() as u32);
            for &value in f.dfg.block_params(block) {
                if is_ref.contains(value) {
                    ids[value] = g.refs.len() as u32;
                    g.refs.push(Ref { value, node, at, inst: None });
                }
            }
            for inst in f.layout.block_insts(block) {
                at += 1;
                if f.dfg.insts[inst].opcode().is_safepoint() && !leaves.contains(inst) {
                    g.calls.push((at, inst));
                }
                for v in f.dfg.inst_values(inst) {
                    let of = ids[v];
                    if of != NONE {
                        g.uses.push(Use { of, node, at, inst });
                    }
                }
                for &value in f.dfg.inst_results(inst) {
                    if is_ref.contains(value) {
                        ids[value] = g.refs.len() as u32;
                        g.refs.push(Ref { value, node, at, inst: Some(inst) });
                    }
                }
            }
            edges.extend(f.block_successors(block).map(|to| (number[to], node)));
            let last = f.layout.last_inst(block).unwrap();
            let calls = first_call..g.calls.len() as u32;
            g.nodes.push(Node { block, cold: f.layout.is_cold(block), start, end: at, last, calls, preds: 0..0 });
            at += 1;
        }
        g.uses.sort_by_key(|u| u.of);
        // A branch can go to the same block both ways.
        edges.sort_unstable();
        edges.dedup();
        let mut i = 0;
        for (n, node) in g.nodes.iter_mut().enumerate() {
            let first = i;
            while edges.get(i).is_some_and(|e| e.0 == n as u32) {
                i += 1;
            }
            node.preds = first as u32..i as u32;
        }
        g.preds = edges.into_iter().map(|e| e.1).collect();
        g
    }
    fn preds(&self, n: u32) -> &[u32] {
        let r = &self.nodes[n as usize].preds;
        &self.preds[r.start as usize..r.end as usize]
    }
    /// The calls in block `n` between two positions.
    fn calls(&self, n: u32, after: u32, before: u32) -> Range<u32> {
        let r = self.nodes[n as usize].calls.clone();
        let c = &self.calls[r.start as usize..r.end as usize];
        let (a, b) = (c.partition_point(|c| c.0 <= after), c.partition_point(|c| c.0 < before));
        r.start + a as u32..r.start + b.max(a) as u32
    }
}

/// Where the current reference can be read.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Place {
    /// Only in the frame.
    Frame,
    Value(Value),
    /// The parameter to be added to a block: an index of `Pass::joins`.
    Join(u32),
}

/// What is known of a block about the current reference.
#[derive(Clone)]
struct State {
    /// The number of the reference that this is about.
    of: u32,
    /// It is needed at the end, and in later blocks.
    live_out: bool,
    live_in: bool,
    /// Its uses, a range of `Graph::uses`.
    uses: Range<u32>,
    /// The calls it is needed after, a range of `Graph::calls`.
    calls: Range<u32>,
    /// It is in a register at the start.
    has: bool,
    /// It has to be in a register at the end.
    load: bool,
    /// Where it is at the end.
    out: Place,
}
const NEW: State = State { of: NONE, live_out: false, live_in: false, uses: 0..0, calls: 0..0, has: false, load: false, out: Place::Frame };

struct Join {
    node: u32,
    /// All paths bring the same copy, or this one itself.
    same: Option<Place>,
}

struct Pass<'a> {
    f: &'a mut Function,
    g: Graph,
    state: Vec<State>,
    /// The blocks that the current reference is alive in, its own first.
    live: Vec<u32>,
    joins: Vec<Join>,
    slot: StackSlot,
}

/// Rewrites `f`, which has no unreachable blocks.
pub fn run(f: &mut Function, info: &Refs) {
    if info.values.is_empty() {
        return;
    }
    let g = Graph::new(f, info);
    if g.calls.is_empty() {
        return;
    }
    let slot = f.create_sized_stack_slot(ir::StackSlotData::new(ir::StackSlotKind::ExplicitSlot, 0, 2));
    let state = vec![NEW; g.nodes.len()];
    let mut p = Pass { f, g, state, live: vec![], joins: vec![], slot };
    // Places in the frame, and up to where they are taken. References come
    // in the order of their definitions.
    let mut taken: BinaryHeap<Reverse<(u32, u32)>> = BinaryHeap::new();
    let mut places = 0;
    let mut first_use = 0;
    for r in 0..p.g.refs.len() as u32 {
        let n = p.g.uses[first_use..].partition_point(|u| u.of == r);
        let uses = first_use..first_use + n;
        first_use += n;
        let Some(end) = p.liveness(r, uses) else { continue };
        let place = match taken.peek() {
            Some(&Reverse((e, place))) if e <= p.g.refs[r as usize].at => {
                taken.pop();
                place
            }
            _ => {
                places += 1;
                places - 1
            }
        };
        taken.push(Reverse((end, place)));
        p.keep(r, 4 * place);
    }
    f.sized_stack_slots[slot].size = 4 * places;
}

impl Pass<'_> {
    fn at(&mut self, n: u32, r: u32) -> &mut State {
        let s = &mut self.state[n as usize];
        if s.of != r {
            *s = State { of: r, ..NEW };
        }
        s
    }

    /// Finds out where reference `r` is alive and which calls it is needed
    /// after. If there are any, returns the last position where it is.
    fn liveness(&mut self, r: u32, uses: Range<usize>) -> Option<u32> {
        let Ref { node: home, at: born, .. } = self.g.refs[r as usize];
        self.live.clear();
        self.live.push(home);
        self.at(home, r);
        for i in uses {
            let n = self.g.uses[i].node;
            let s = self.at(n, r);
            if s.uses.is_empty() {
                s.uses = i as u32..i as u32;
            }
            s.uses.end += 1;
            if n != home && !std::mem::replace(&mut s.live_in, true) {
                self.live.push(n);
            }
        }
        let mut i = 1;
        while let Some(&n) = self.live.get(i) {
            i += 1;
            for j in self.g.nodes[n as usize].preds.clone() {
                let p = self.g.preds[j as usize];
                let s = self.at(p, r);
                s.live_out = true;
                if p != home && !std::mem::replace(&mut s.live_in, true) {
                    self.live.push(p);
                }
            }
        }
        let (mut end, mut any) = (born, false);
        for &n in &self.live {
            let s = &mut self.state[n as usize];
            let node = &self.g.nodes[n as usize];
            let after = if n == home { born } else { node.start };
            let last = if s.uses.is_empty() { after } else { self.g.uses[s.uses.end as usize - 1].at };
            s.calls = self.g.calls(n, after, if s.live_out { NONE } else { last });
            any |= !s.calls.is_empty();
            end = end.max(if s.live_out { node.end } else { last });
        }
        any.then_some(end)
    }

    /// Is the current reference in a register at the end of block `n`,
    /// without loading it there?
    fn keeps(&self, n: u32) -> bool {
        let s = &self.state[n as usize];
        match (s.uses.is_empty(), s.calls.is_empty()) {
            (_, true) => s.has || !s.uses.is_empty() || n == self.live[0],
            (true, false) => false,
            (false, false) => self.g.uses[s.uses.end as usize - 1].at > self.g.calls[s.calls.end as usize - 1].0,
        }
    }

    /// Decides at the start of which blocks the reference is in a register.
    fn meet(&mut self) {
        // Where it is used before the next call.
        let mut todo = vec![];
        for &n in &self.live[1..] {
            let s = &mut self.state[n as usize];
            let used = !s.uses.is_empty() && (s.calls.is_empty() || self.g.uses[s.uses.start as usize].at <= self.g.calls[s.calls.start as usize].0);
            if used {
                s.has = true;
                todo.push(n);
            }
        }
        while let Some(n) = todo.pop() {
            for &p in self.g.preds(n) {
                let s = &self.state[p as usize];
                if s.live_in && !s.has && s.calls.is_empty() {
                    self.state[p as usize].has = true;
                    todo.push(p);
                }
            }
        }
        // And all common paths have it.
        let mut again = true;
        while std::mem::take(&mut again) {
            for i in 1..self.live.len() {
                let n = self.live[i];
                if !self.state[n as usize].has {
                    continue;
                }
                let preds = self.g.preds(n);
                let all_cold = preds.iter().all(|&p| self.g.nodes[p as usize].cold);
                if preds.iter().any(|&p| (all_cold || !self.g.nodes[p as usize].cold) && !self.keeps(p)) {
                    self.state[n as usize].has = false;
                    again = true;
                }
            }
        }
        for i in 1..self.live.len() {
            let n = self.live[i];
            if self.state[n as usize].has {
                for &p in self.g.preds(n) {
                    if !self.keeps(p) {
                        self.state[p as usize].load = true;
                    }
                }
            }
        }
    }

    /// Keeps reference `r` at `offset` in the frame's slot.
    fn keep(&mut self, r: u32, offset: u32) {
        let Ref { value, inst, .. } = self.g.refs[r as usize];
        self.live.sort_unstable();
        self.meet();
        self.joins.clear();
        let slot = self.slot;
        let load = |f: &mut Function, before: Inst| {
            let mut c = FuncCursor::new(f).at_inst(before);
            let a = c.ins().stack_addr(ty::I64, slot, offset as i32);
            Place::Value(c.ins().load(ty::I32, MEM, a, 0))
        };
        let mut changes: Vec<(Inst, Place)> = vec![];
        for i in 0..self.live.len() {
            let n = self.live[i];
            let mut now = if i == 0 {
                Place::Value(value)
            } else if self.state[n as usize].has {
                self.enter(n)
            } else {
                Place::Frame
            };
            let s = &self.state[n as usize];
            let mut calls = s.calls.clone();
            for c in calls.clone() {
                self.f.dfg.append_user_stack_map_entry(self.g.calls[c as usize].1, ir::UserStackMapEntry { ty: ty::I32, slot, offset });
            }
            for u in &self.g.uses[s.uses.start as usize..s.uses.end as usize] {
                while calls.start < calls.end && self.g.calls[calls.start as usize].0 < u.at {
                    calls.start += 1;
                    now = Place::Frame;
                }
                if now == Place::Frame {
                    now = load(self.f, u.inst);
                }
                if now != Place::Value(value) {
                    changes.push((u.inst, now));
                }
            }
            if !calls.is_empty() {
                now = Place::Frame;
            }
            if s.load && now == Place::Frame {
                now = load(self.f, self.g.nodes[n as usize].last);
            }
            self.state[n as usize].out = now;
        }
        // Now that all copies are known: which joins are of different ones?
        let mut again = true;
        while std::mem::take(&mut again) {
            for j in 0..self.joins.len() {
                if self.joins[j].same.is_some() {
                    continue;
                }
                let me = Place::Join(j as u32);
                let mut others = self.g.preds(self.joins[j].node).iter().map(|&p| self.original(self.state[p as usize].out)).filter(|&c| c != me);
                let first = others.next().expect("a loop is entered from outside");
                if others.all(|c| c == first) {
                    self.joins[j].same = Some(first);
                    again = true;
                }
            }
        }
        let params: Vec<Option<Value>> = self
            .joins
            .iter()
            .map(|j| j.same.is_none().then(|| self.f.dfg.append_block_param(self.g.nodes[j.node as usize].block, ty::I32)))
            .collect();
        let read = |p: &Self, c: Place| match p.original(c) {
            Place::Value(v) => v,
            Place::Join(j) => params[j as usize].unwrap(),
            Place::Frame => unreachable!("not in a register"),
        };
        for (inst, copy) in changes {
            let new = read(self, copy);
            self.f.dfg.map_inst_values(inst, |v| if v == value { new } else { v });
        }
        for j in self.joins.iter().filter(|j| j.same.is_none()) {
            let to = self.g.nodes[j.node as usize].block;
            for &p in self.g.preds(j.node) {
                let v = read(self, self.state[p as usize].out);
                let dfg = &mut self.f.dfg;
                for b in dfg.insts[self.g.nodes[p as usize].last].branch_destination_mut(&mut dfg.jump_tables, &mut dfg.exception_tables) {
                    if b.block(&dfg.value_lists) == to {
                        b.append_argument(v, &mut dfg.value_lists);
                    }
                }
            }
        }
        let mut c = match inst {
            Some(i) => FuncCursor::new(self.f).after_inst(i),
            None => {
                let first = self.f.layout.first_inst(self.g.nodes[self.live[0] as usize].block).unwrap();
                FuncCursor::new(self.f).at_inst(first)
            }
        };
        let a = c.ins().stack_addr(ty::I64, slot, offset as i32);
        c.ins().store(MEM, value, a, 0);
    }

    /// The copy of the reference that is in a register at the start of `n`.
    fn enter(&mut self, n: u32) -> Place {
        let preds = self.g.preds(n);
        let first = self.state[preds[0] as usize].out;
        // Later blocks are not done yet.
        if preds.iter().all(|&p| p < n && self.state[p as usize].out == first) {
            return first;
        }
        self.joins.push(Join { node: n, same: None });
        Place::Join(self.joins.len() as u32 - 1)
    }
    fn original(&self, mut c: Place) -> Place {
        while let Place::Join(j) = c {
            match self.joins[j as usize].same {
                Some(s) => c = s,
                None => break,
            }
        }
        c
    }
}
