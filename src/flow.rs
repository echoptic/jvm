//! The types of an interpreted frame's slots at a bytecode index.
//!
//! The interpreter does not track what its slots hold. When that matters,
//! which is for the garbage collector and when a loop moves to compiled
//! code, a data flow analysis of the method finds out: valid bytecode
//! gives every readable slot one type at each instruction.
use crate::classfile::tag;
use crate::translate::{i16_at, i32_at, instr_len, u16_at};
use crate::types::*;
use crate::vm::*;
use rustc_hash::FxHashMap;

/// What a slot holds. Long and double take two slots, the value being in
/// the first.
pub type Cell = u8;
pub const NONE: Cell = 0;
pub const INT: Cell = 1;
pub const LONG: Cell = 2;
pub const FLOAT: Cell = 3;
pub const DOUBLE: Cell = 4;
pub const REF: Cell = 5;
/// The second slot of a long or double.
pub const HALF: Cell = 6;

const TYPES: [Cell; 5] = [INT, LONG, FLOAT, DOUBLE, REF];

fn of(k: Kind) -> Cell {
    match k {
        Kind::Long => LONG,
        Kind::Double => DOUBLE,
        Kind::Float => FLOAT,
        Kind::Ref => REF,
        Kind::Void => NONE,
        _ => INT,
    }
}
fn is_wide(c: Cell) -> bool {
    c == LONG || c == DOUBLE
}

/// Locals, then the operand stack.
#[derive(Clone, PartialEq)]
pub struct State(pub Vec<Cell>);

impl State {
    fn push(&mut self, c: Cell) {
        if c != NONE {
            self.0.push(c);
            if is_wide(c) {
                self.0.push(HALF);
            }
        }
    }
    fn pop(&mut self, n: usize) {
        self.0.truncate(self.0.len() - n);
    }
    fn set(&mut self, i: usize, c: Cell) {
        self.0[i] = c;
        if is_wide(c) {
            self.0[i + 1] = HALF;
        }
    }
}

struct Flow {
    m: M,
    code: &'static [u8],
    leaders: Vec<bool>,
    at: FxHashMap<usize, State>,
    work: Vec<usize>,
    want: usize,
    found: Option<State>,
}

/// The state before the instruction at `pc`, which must be reachable.
pub fn state_at(m: M, pc: usize) -> State {
    let code: &'static [u8] = &m.get().code;
    let mut f = Flow { m, code, leaders: vec![false; code.len() + 1], at: FxHashMap::default(), work: vec![], want: pc, found: None };
    let mut s = State(vec![]);
    if !m.is_static() {
        s.push(REF);
    }
    for k in param_kinds(m.desc.get()) {
        s.push(of(k));
    }
    s.0.resize(m.max_locals as usize, NONE);
    if pc == 0 && !f.is_target(0) {
        return s;
    }
    f.find_leaders();
    f.reach(0, &s);
    while let Some(pc) = f.work.pop() {
        f.block(pc);
    }
    f.found.unwrap_or_else(|| panic!("{} has no path to {pc}", *m))
}

impl Flow {
    fn is_target(&mut self, pc: usize) -> bool {
        self.find_leaders();
        self.leaders[pc]
    }
    fn find_leaders(&mut self) {
        let code = self.code;
        let mut pc = 0;
        while pc < code.len() {
            let next = pc + instr_len(code, pc);
            for_targets(code, pc, next, |t| self.leaders[t] = true);
            pc = next;
        }
        for h in self.m.handlers.iter() {
            self.leaders[h.handler as usize] = true;
        }
    }
    /// Control can get to `pc` with `s`.
    fn reach(&mut self, pc: usize, s: &State) {
        let Some(old) = self.at.get_mut(&pc) else {
            self.at.insert(pc, s.clone());
            self.work.push(pc);
            return;
        };
        let mut changed = false;
        for (a, b) in old.0.iter_mut().zip(&s.0) {
            if *a != *b && *a != NONE {
                *a = NONE;
                changed = true;
            }
        }
        if changed && !self.work.contains(&pc) {
            self.work.push(pc);
        }
    }
    fn throws(&mut self, pc: usize, s: &State) {
        let n = self.m.max_locals as usize;
        for h in self.m.get().handlers.iter() {
            if (h.start as usize) <= pc && pc < h.end as usize {
                let mut l = State(s.0[..n].to_vec());
                l.push(REF);
                self.reach(h.handler as usize, &l);
            }
        }
    }
    fn block(&mut self, start: usize) {
        let code = self.code;
        let mut s = self.at[&start].clone();
        let mut pc = start;
        let covered = !self.m.handlers.is_empty();
        loop {
            if pc == self.want {
                self.found = Some(s.clone());
            }
            if covered {
                self.throws(pc, &s);
            }
            let next = pc + instr_len(code, pc);
            let falls = self.step(&mut s, pc);
            let mut targets = vec![];
            for_targets(code, pc, next, |t| targets.push(t));
            for t in targets {
                self.reach(t, &s);
            }
            if !falls {
                return;
            }
            pc = next;
            if self.leaders[pc] {
                self.reach(pc, &s);
                return;
            }
        }
    }

    /// The effect of an instruction. Returns whether control can go on to
    /// the next one.
    fn step(&self, s: &mut State, pc: usize) -> bool {
        let code = self.code;
        let k = self.m.klass;
        let op = code[pc];
        let index = |i: usize| code[pc + i] as usize;
        match op {
            0x00 | 0x84 | 0xc0 => {}
            0x01 => s.push(REF),
            0x02..=0x08 | 0x10 | 0x11 => s.push(INT),
            0x09 | 0x0a => s.push(LONG),
            0x0b..=0x0d => s.push(FLOAT),
            0x0e | 0x0f => s.push(DOUBLE),
            0x12..=0x14 => {
                let i = if op == 0x12 { code[pc + 1] as u16 } else { u16_at(code, pc + 1) };
                s.push(match k.cp.tag(i) {
                    tag::INTEGER => INT,
                    tag::FLOAT => FLOAT,
                    tag::LONG => LONG,
                    tag::DOUBLE => DOUBLE,
                    _ => REF,
                })
            }
            0x15..=0x19 => s.push(TYPES[op as usize - 0x15]),
            0x1a..=0x2d => s.push(TYPES[(op as usize - 0x1a) / 4]),
            0x2e..=0x35 => {
                s.pop(2);
                s.push([INT, LONG, FLOAT, DOUBLE, REF, INT, INT, INT][op as usize - 0x2e]);
            }
            0x36..=0x3a => self.store(s, op - 0x36, index(1)),
            0x3b..=0x4e => self.store(s, (op - 0x3b) / 4, (op as usize - 0x3b) % 4),
            0x4f..=0x56 => s.pop(if matches!(op, 0x50 | 0x52) { 4 } else { 3 }),
            0x57 => s.pop(1),
            0x58 => s.pop(2),
            0x59..=0x5e => {
                // dup n slots to below m others.
                let (n, m) = [(1, 0), (1, 1), (1, 2), (2, 0), (2, 1), (2, 2)][op as usize - 0x59];
                let v = &mut s.0;
                let top = v[v.len() - n..].to_vec();
                let at = v.len() - n - m;
                v.splice(at..at, top);
            }
            0x5f => {
                let n = s.0.len();
                s.0.swap(n - 1, n - 2);
            }
            0x60..=0x73 => s.pop(1 + (op & 1) as usize),
            0x74..=0x77 => {}
            0x78..=0x7d => s.pop(1),
            0x7e..=0x83 => s.pop(1 + (op & 1) as usize),
            0x85..=0x93 => {
                let from = [1, 1, 1, 2, 2, 2, 1, 1, 1, 2, 2, 2, 1, 1, 1][op as usize - 0x85];
                let to = [LONG, FLOAT, DOUBLE, INT, FLOAT, DOUBLE, INT, LONG, DOUBLE, INT, LONG, FLOAT, INT, INT, INT];
                s.pop(from);
                s.push(to[op as usize - 0x85]);
            }
            0x94..=0x98 => {
                s.pop(if matches!(op, 0x95 | 0x96) { 2 } else { 4 });
                s.push(INT);
            }
            0x99..=0x9e | 0xc6 | 0xc7 => s.pop(1),
            0x9f..=0xa6 => s.pop(2),
            0xa7 | 0xc8 => return false,
            0xaa | 0xab => {
                s.pop(1);
                return false;
            }
            0xac..=0xb1 | 0xbf => return false,
            0xb2..=0xb5 => {
                let c = of(Kind::from_desc(member_info(k, u16_at(code, pc + 1)).2.get()[0]));
                let this = (op >= 0xb4) as usize;
                if op & 1 == 0 {
                    s.pop(this);
                    s.push(c);
                } else {
                    s.pop(this + 1 + is_wide(c) as usize);
                }
            }
            0xb6..=0xba => {
                let cp = u16_at(code, pc + 1);
                if op == 0xba {
                    s.pop(crate::indy::captures(k, cp).iter().map(|k| 1 + (k.bytes() == 8) as usize).sum());
                    s.push(REF);
                    return true;
                }
                let desc = member_info(k, cp).2;
                s.pop(slots(desc.get()) + (op != 0xb8) as usize);
                s.push(of(ret_kind(desc.get())));
            }
            0xbb => s.push(REF),
            0xbc | 0xbd => {
                s.pop(1);
                s.push(REF);
            }
            0xbe | 0xc1 => {
                s.pop(1);
                s.push(INT);
            }
            0xc2 | 0xc3 => s.pop(1),
            0xc4 => {
                let i = u16_at(code, pc + 2) as usize;
                match code[pc + 1] {
                    o @ 0x15..=0x19 => s.push(TYPES[o as usize - 0x15]),
                    o @ 0x36..=0x3a => self.store(s, o - 0x36, i),
                    _ => {}
                }
            }
            0xc5 => {
                s.pop(index(3));
                s.push(REF);
            }
            _ => return false,
        }
        true
    }
    fn store(&self, s: &mut State, t: u8, i: usize) {
        let c = TYPES[t as usize];
        s.pop(1 + is_wide(c) as usize);
        s.set(i, c);
    }
}

pub fn has_subroutines(code: &[u8]) -> bool {
    let mut pc = 0;
    while pc < code.len() {
        if matches!(code[pc], 0xa8 | 0xc9) {
            return true;
        }
        pc += instr_len(code, pc);
    }
    false
}

/// Argument slots of a method descriptor, long and double counting twice.
pub fn slots(desc: &[u8]) -> usize {
    param_kinds(desc).map(|k| 1 + (k.bytes() == 8) as usize).sum()
}

fn for_targets(code: &[u8], pc: usize, next: usize, mut f: impl FnMut(usize)) {
    let to = |off: i32| (pc as i32 + off) as usize;
    match code[pc] {
        0x99..=0xa8 | 0xc6 | 0xc7 => f(to(i16_at(code, pc + 1))),
        0xc8 | 0xc9 => f(to(i32_at(code, pc + 1))),
        op @ (0xaa | 0xab) => {
            let p = (pc + 4) & !3;
            f(to(i32_at(code, p)));
            for q in (p + 12..next).step_by(if op == 0xaa { 4 } else { 8 }) {
                f(to(i32_at(code, q)));
            }
        }
        _ => {}
    }
}
