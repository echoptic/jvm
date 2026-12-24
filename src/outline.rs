//! What the compiler knows about a method before it translates it: its basic
//! blocks, how control moves between them, and its loops.
use crate::jit::Ty;
use crate::translate::{LOCAL_TYPES, i16_at, i32_at, instr_len, u16_at};
use crate::vm::M;
use rustc_hash::FxHashMap;
use std::collections::BTreeSet;

/// What a method's code looks like at a glance.
pub struct Outline {
    /// Bytecode indexes where a basic block starts, except 0.
    pub leaders: Vec<bool>,
    pub branches: bool,
    pub this_written: bool,
    pub calls: bool,
}
impl Outline {
    pub fn of(m: M) -> Outline {
        let code = &m.get().code;
        let mut leaders = vec![false; code.len() + 1];
        let mut o = Outline { leaders: vec![], branches: !m.handlers.is_empty(), this_written: false, calls: m.flags.is_synchronized() };
        let mut pc = 0;
        while pc < code.len() {
            let op = code[pc];
            let next = pc + instr_len(code, pc);
            let mut to = |offset: i32| leaders[(pc as i32 + offset) as usize] = true;
            match op {
                0x99..=0xa8 | 0xc6 | 0xc7 => to(i16_at(code, pc + 1)),
                0xc8 | 0xc9 => to(i32_at(code, pc + 1)),
                0xaa | 0xab => {
                    let p = (pc + 4) & !3;
                    to(i32_at(code, p));
                    for q in (p + 12..next).step_by(if op == 0xaa { 4 } else { 8 }) {
                        to(i32_at(code, q));
                    }
                }
                0x4b => o.this_written = true,
                0x3a if code[pc + 1] == 0 => o.this_written = true,
                0xc4 if code[pc + 1] == 0x3a && u16_at(code, pc + 2) == 0 => o.this_written = true,
                0xb6..=0xba => o.calls = true,
                // Not the end of straight-line code, or not valid.
                0xbf | 0xca.. => o.branches |= next < code.len(),
                _ => {}
            }
            if matches!(op, 0x99..=0xa8 | 0xaa | 0xab | 0xc6..=0xc9) {
                o.branches = true;
                leaders[next] = true;
            }
            pc = next;
        }
        for h in m.handlers.iter() {
            leaders[h.handler as usize] = true;
        }
        o.leaders = leaders;
        o
    }
}

/// Where control goes in a method, as far as it does. Blocks are translated
/// in the order of their bytecode indexes, as soon as something goes there,
/// and the ones for exceptions last.
#[derive(Default)]
pub struct Flow {
    /// How many ways lead to the block at a bytecode index. 0 if that is not
    /// known, as for exception handlers.
    ways: Vec<u16>,
    loops: FxHashMap<u32, Loop>,
}
/// A block that everything in the loop passes on its way in.
pub struct Loop {
    /// How many ways lead back.
    pub back: u16,
    /// Locals that the loop reads and does not change.
    pub kept: Vec<(u16, Ty)>,
}

/// The locals that a block reads and writes.
#[derive(Default)]
struct Uses {
    reads: Vec<(u16, Ty)>,
    writes: Vec<u16>,
}

impl Flow {
    pub fn ways(&self, pc: u32) -> u16 {
        self.ways.get(pc as usize).copied().unwrap_or(0)
    }
    pub fn loop_at(&self, pc: u32) -> Option<&Loop> {
        self.loops.get(&pc)
    }
    /// For `m` entered at `entry`. Knows nothing if there are subroutines:
    /// their code is translated more than once.
    pub fn of(m: M, leaders: &[bool], entry: usize) -> Flow {
        let code = &m.get().code;
        // Blocks, by number.
        let mut starts = vec![0u32];
        starts.extend((1..code.len()).filter(|&pc| leaders[pc]).map(|pc| pc as u32));
        let number = |pc: usize| starts.partition_point(|&s| s as usize <= pc) - 1;
        let mut next: Vec<Vec<u32>> = vec![];
        let mut uses: Vec<Uses> = vec![];
        for (b, &start) in starts.iter().enumerate() {
            let end = starts.get(b + 1).map_or(code.len(), |&e| e as usize);
            let (mut to, mut u) = (vec![], Uses::default());
            let mut pc = start as usize;
            let mut falls = true;
            while pc < end {
                let op = code[pc];
                let after = pc + instr_len(code, pc);
                let at = |offset: i32| number((pc as i32 + offset) as usize) as u32;
                let load = |t: u8| LOCAL_TYPES[t as usize];
                match op {
                    0x15..=0x19 => u.reads.push((code[pc + 1] as u16, load(op - 0x15))),
                    0x1a..=0x2d => u.reads.push(((op as u16 - 0x1a) % 4, load((op - 0x1a) / 4))),
                    0x36..=0x3a => u.writes.push(code[pc + 1] as u16),
                    0x3b..=0x4e => u.writes.push((op as u16 - 0x3b) % 4),
                    0x84 => u.writes.push(code[pc + 1] as u16),
                    0xc4 => {
                        let i = u16_at(code, pc + 2);
                        match code[pc + 1] {
                            o @ 0x15..=0x19 => u.reads.push((i, load(o - 0x15))),
                            _ => u.writes.push(i),
                        }
                    }
                    0x99..=0xa6 | 0xc6 | 0xc7 => to.push(at(i16_at(code, pc + 1))),
                    0xa7 => to.push(at(i16_at(code, pc + 1))),
                    0xc8 => to.push(at(i32_at(code, pc + 1))),
                    0xa8 | 0xa9 | 0xc9 => return Flow::default(),
                    0xaa | 0xab => {
                        let p = (pc + 4) & !3;
                        to.push(at(i32_at(code, p)));
                        for q in (p + 12..after).step_by(if op == 0xaa { 4 } else { 8 }) {
                            to.push(at(i32_at(code, q)));
                        }
                    }
                    _ => {}
                }
                falls = !matches!(op, 0xa7 | 0xaa | 0xab | 0xac..=0xb1 | 0xbf | 0xc8);
                pc = after;
            }
            if falls && b + 1 < starts.len() {
                to.push(b as u32 + 1);
            }
            next.push(to);
            uses.push(u);
        }
        let entry = number(entry) as u32;
        // Any instruction may throw.
        let mut handlers: Vec<Vec<u32>> = vec![vec![]; starts.len()];
        let mut is_handler = vec![false; starts.len()];
        for h in m.handlers.iter() {
            let to = number(h.handler as usize);
            is_handler[to] = true;
            if h.start < h.end {
                for from in &mut handlers[number(h.start as usize)..=number(h.end as usize - 1)] {
                    from.push(to as u32);
                }
            }
        }
        // The order of translation.
        const NEVER: u32 = u32::MAX;
        let mut order = vec![NEVER; starts.len()];
        let mut work = BTreeSet::from([entry]);
        let mut later = BTreeSet::new();
        let mut n = 0;
        while let Some(b) = work.pop_first().or_else(|| later.pop_first()) {
            if order[b as usize] != NEVER {
                continue;
            }
            order[b as usize] = n;
            n += 1;
            work.extend(&next[b as usize]);
            later.extend(&handlers[b as usize]);
        }
        let mut from: Vec<Vec<u32>> = vec![vec![]; starts.len()];
        let mut thrown: Vec<Vec<u32>> = vec![vec![]; starts.len()];
        for b in (0..starts.len()).filter(|&b| order[b] != NEVER) {
            for &to in &next[b] {
                from[to as usize].push(b as u32);
            }
            for &to in &handlers[b] {
                thrown[to as usize].push(b as u32);
            }
        }
        let mut flow = Flow { ways: vec![0; code.len()], loops: FxHashMap::default() };
        let mut seen = vec![false; starts.len()];
        for b in (0..starts.len()).filter(|&b| order[b] != NEVER && !is_handler[b]) {
            let ways = from[b].len() + (b as u32 == entry) as usize;
            let Ok(ways) = u16::try_from(ways) else { continue };
            flow.ways[starts[b] as usize] = ways;
            let mut back: Vec<u32> = from[b].iter().copied().filter(|&p| order[p as usize] >= order[b]).collect();
            if back.is_empty() {
                continue;
            }
            let ways_back = back.len() as u16;
            // Does each way back start inside, or is there another way in?
            seen.fill(false);
            seen[b] = true;
            let mut todo = if b as u32 == entry { vec![] } else { vec![entry] };
            while let Some(x) = todo.pop() {
                if !std::mem::replace(&mut seen[x as usize], true) {
                    todo.extend(next[x as usize].iter().chain(&handlers[x as usize]));
                }
            }
            if back.iter().any(|&p| p as usize != b && seen[p as usize]) {
                continue;
            }
            // The loop is what can get to a way back.
            seen.fill(false);
            seen[b] = true;
            let (mut reads, mut writes) = (uses[b].reads.clone(), uses[b].writes.clone());
            while let Some(x) = back.pop() {
                if !std::mem::replace(&mut seen[x as usize], true) {
                    let u = &uses[x as usize];
                    reads.extend(&u.reads);
                    writes.extend(&u.writes);
                    back.extend(from[x as usize].iter().chain(&thrown[x as usize]));
                }
            }
            writes.sort_unstable();
            reads.sort_unstable_by_key(|r| (r.0, r.1 as u8));
            reads.dedup();
            reads.retain(|r| writes.binary_search(&r.0).is_err());
            flow.loops.insert(starts[b], Loop { back: ways_back, kept: reads });
        }
        flow
    }
}
