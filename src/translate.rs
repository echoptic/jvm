//! Bytecode to Cranelift IR.
//!
//! Locals and, between blocks, operand stack entries are Cranelift
//! variables, one per (index, type): bytecode reuses a slot for different
//! types, but never reads one as a type it did not last write. Within a
//! block the operand stack holds plain SSA values.
//!
//! What a constant pool entry refers to is embedded in the code when it is
//! already known. Otherwise the instruction gets a `Site` that a runtime
//! function fills in on first use, so compiling a method loads no classes.
//!
//! jsr/ret: a subroutine is compiled once per call site chain (its
//! "context"), which makes every return address a compile-time constant.
use crate::arena;
use crate::classfile::tag;
use crate::heap::{DATA, LENGTH};
use crate::inline;
use crate::jit::{MEM, Ty, arg_types, call_helper, finalize, java_sig, loc, zero_return};
use crate::rt::{self, H, HEADER_KLASS, S, site};
use crate::stack::{PC_IN_THREAD, Scope, position};
use crate::types::*;
use crate::vm::*;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{self, Block, BlockArg, InstBuilder, Value, types as ty};
use cranelift_frontend::{FunctionBuilder, Switch, Variable};
use rustc_hash::{FxHashMap, FxHashSet};
use std::collections::BTreeSet;
use std::mem::offset_of;

type Ctx = u32;

/// Positions have 15 bits for the scope, as Cranelift's source locations
/// have 31, and the last ones are taken.
const MAX_SCOPES: usize = 0x7f00;

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Trap {
    Npe,
    Index,
    Arith,
}

struct BlockInfo {
    block: Block,
    stack: Option<Vec<Ty>>,
    done: bool,
}

/// A method being translated: the one to compile, or one whose code replaces
/// a call in another body.
struct Body {
    m: M,
    k: K,
    code: &'static [u8],
    /// Its number in the upper half of a position (see `stack::position`).
    scope: u32,
    /// The bytecode index of the replaced call in the outer body.
    call_pc: usize,
    /// Where it returns to; None: the compiled method returns.
    done: Option<Block>,
    leaders: Vec<bool>,
    blocks: FxHashMap<(u32, Ctx), BlockInfo>,
    work: BTreeSet<(Ctx, u32)>,
    /// jsr contexts: (outer context, return pc). 0: not in a subroutine.
    ctxs: Vec<(Ctx, u32)>,
    ctx: Ctx,
    locals: FxHashMap<(u16, Ty), Variable>,
    stack_vars: FxHashMap<(u16, Ty), Variable>,
    stack: Vec<(Value, Ty)>,
    /// Instead of `locals` if the code has no branches.
    values: Option<Vec<Option<Value>>>,
    /// `this`, if local 0 is never reassigned.
    this: Option<Value>,
    /// Known not null in all of it.
    nonnull: FxHashSet<Value>,
    /// Blocks where control goes with an exception pending, by the handlers
    /// that cover the throwing instruction.
    landings: FxHashMap<(Vec<u16>, Ctx), Block>,
    landing_work: Vec<(Vec<u16>, Ctx, Block)>,
}
impl Body {
    fn new(m: M, leaders: Vec<bool>) -> Body {
        Body {
            m,
            k: m.klass,
            code: &m.get().code,
            scope: 0,
            call_pc: 0,
            done: None,
            leaders,
            blocks: FxHashMap::default(),
            work: BTreeSet::new(),
            ctxs: vec![(0, 0)],
            ctx: 0,
            locals: FxHashMap::default(),
            stack_vars: FxHashMap::default(),
            stack: vec![],
            values: None,
            this: None,
            nonnull: FxHashSet::default(),
            landings: FxHashMap::default(),
            landing_work: vec![],
        }
    }
    /// The handlers that cover `pc`.
    fn handlers(&self, pc: usize) -> Vec<u16> {
        let p = pc as u16;
        let covers = |i: &u16| {
            let h = &self.m.handlers[*i as usize];
            h.start <= p && p < h.end
        };
        (0..self.m.handlers.len() as u16).filter(covers).collect()
    }
}

struct Tr<'a> {
    b: FunctionBuilder<'a>,
    t: Value,
    body: Body,
    /// The bodies around `body`, the compiled method first.
    outer: Vec<Body>,
    scopes: Vec<Scope>,
    /// Bytecodes of all inlined methods so far.
    inlined: usize,
    /// Known not null, within the current block.
    nonnull: FxHashSet<Value>,
    consts: FxHashMap<Value, i64>,
    traps: FxHashMap<(Trap, Block), Block>,
    exit: Option<Block>,
    /// The monitor of a synchronized method.
    lock: Option<Variable>,
}

pub fn instr_len(code: &[u8], pc: usize) -> usize {
    match code[pc] {
        0x10 | 0x12 | 0x15..=0x19 | 0x36..=0x3a | 0xa9 | 0xbc => 2,
        0x11 | 0x13 | 0x14 | 0x84 | 0x99..=0xa8 | 0xb2..=0xb8 | 0xbb | 0xbd | 0xc0 | 0xc1 | 0xc6 | 0xc7 => 3,
        0xc5 => 4,
        0xb9 | 0xba | 0xc8 | 0xc9 => 5,
        0xaa => {
            let p = (pc + 4) & !3;
            let (lo, hi) = (i32_at(code, p + 4), i32_at(code, p + 8));
            p + 12 + 4 * (hi as i64 - lo as i64 + 1) as usize - pc
        }
        0xab => {
            let p = (pc + 4) & !3;
            p + 8 + 8 * i32_at(code, p + 4) as usize - pc
        }
        0xc4 => {
            if code[pc + 1] == 0x84 { 6 } else { 4 }
        }
        _ => 1,
    }
}
pub fn u16_at(c: &[u8], i: usize) -> u16 {
    u16::from_be_bytes([c[i], c[i + 1]])
}
pub fn i16_at(c: &[u8], i: usize) -> i32 {
    u16_at(c, i) as i16 as i32
}
pub fn i32_at(c: &[u8], i: usize) -> i32 {
    i32::from_be_bytes([c[i], c[i + 1], c[i + 2], c[i + 3]])
}

/// Where compiled code takes over from an interpreted frame: a bytecode
/// index and the types of the frame's slots there.
pub type Takeover = (usize, crate::flow::State);

/// Returns the calls that were replaced with the callee's code.
pub fn translate(b: FunctionBuilder, m: M, args: &[Ty], from: Option<Takeover>) -> Vec<Scope> {
    let shape = Outline::of(m);
    let mut tr = Tr {
        b,
        t: Value::from_u32(0),
        body: Body::new(m, shape.leaders),
        outer: vec![],
        scopes: vec![],
        inlined: 0,
        nonnull: FxHashSet::default(),
        consts: FxHashMap::default(),
        traps: FxHashMap::default(),
        exit: None,
        lock: None,
    };
    tr.run(args, from, shape.this_written, shape.calls);
    tr.b.seal_all_blocks();
    finalize(tr.b);
    tr.scopes
}

/// What a method's code looks like at a glance.
pub struct Outline {
    /// Bytecode indexes where a basic block starts, except 0.
    leaders: Vec<bool>,
    pub branches: bool,
    this_written: bool,
    calls: bool,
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

const NO_ARGS: [BlockArg; 0] = [];

impl Tr<'_> {
    fn run(&mut self, args: &[Ty], from: Option<Takeover>, this_written: bool, has_calls: bool) {
        let m = self.body.m;
        let entry = self.b.create_block();
        self.b.append_block_params_for_function_params(entry);
        self.b.switch_to_block(entry);
        self.at(0);
        self.t = self.b.ins().get_pinned_reg(ty::I64);
        let params = self.b.block_params(entry).to_vec();
        if let Some((_, state)) = &from {
            // The only parameter is the frame's address.
            self.take_over(params[0], &state.0, this_written);
        }
        let mut index = 0;
        for (i, (&v, &a)) in params.iter().zip(args).enumerate() {
            if a == Ty::L {
                self.b.declare_value_needs_stack_map(v);
            }
            if i == 0 && !m.is_static() && !this_written {
                self.body.this = Some(v);
            } else {
                self.set_local(index, a, v);
            }
            index += 1 + a.wide() as u16;
        }
        if has_calls {
            let sp = self.b.ins().get_stack_pointer(ty::I64);
            let limit = self.thread_load(ty::I64, offset_of!(Thread, stack_limit));
            let low = self.b.ins().icmp(IntCC::UnsignedLessThan, sp, limit);
            let (over, ok) = (self.cold_block(), self.b.create_block());
            self.b.ins().brif(low, over, &NO_ARGS, ok, &NO_ARGS);
            self.b.switch_to_block(over);
            self.helper(H::StackOverflow, &[]);
            zero_return(&mut self.b, m.ret);
            self.b.switch_to_block(ok);
        }
        // The interpreter unlocks what it has locked.
        if m.flags.is_synchronized() && from.is_none() {
            let obj = if m.is_static() {
                match rt::mirror_cell(self.body.k) {
                    Ok(cell) => {
                        let a = self.b.ins().iconst(ty::I64, cell as i64);
                        self.b.ins().load(ty::I32, MEM, a, 0)
                    }
                    Err(_) => unreachable!("mirror of a running class"),
                }
            } else {
                params[0]
            };
            self.b.declare_value_needs_stack_map(obj);
            let v = self.b.declare_var(ty::I32);
            self.b.declare_var_needs_stack_map(v);
            self.b.def_var(v, obj);
            self.helper(H::MonitorEnter, &[obj]);
            let exc = self.thread_load(ty::I32, offset_of!(Thread, exception));
            let (bad, ok) = (self.cold_block(), self.b.create_block());
            self.b.ins().brif(exc, bad, &NO_ARGS, ok, &NO_ARGS);
            self.b.switch_to_block(bad);
            zero_return(&mut self.b, m.ret);
            self.b.switch_to_block(ok);
            self.lock = Some(v);
        }
        self.goto(from.map_or(0, |f| f.0));
        self.blocks();
        for ((kind, out), b) in std::mem::take(&mut self.traps) {
            self.trap_body(kind, out, b);
        }
        if let Some(e) = self.exit {
            self.b.switch_to_block(e);
            if let Some(v) = self.lock {
                let v = self.b.use_var(v);
                self.helper(H::Unlock, &[v]);
            }
            zero_return(&mut self.b, m.ret);
        }
    }

    /// Translates everything reachable in the current body.
    fn blocks(&mut self) {
        loop {
            if let Some((ctx, pc)) = self.body.work.pop_first() {
                self.body.ctx = ctx;
                self.bytecodes(pc as usize);
            } else if let Some((list, ctx, block)) = self.body.landing_work.pop() {
                self.body.ctx = ctx;
                self.landing_body(list, block);
            } else {
                break;
            }
        }
    }

    /// Loads the slots at `frame` into variables.
    fn take_over(&mut self, frame: Value, state: &[u8], this_written: bool) {
        let locals = self.body.m.max_locals as usize;
        for (i, &c) in state.iter().enumerate() {
            let t = match c {
                crate::flow::INT => Ty::I,
                crate::flow::LONG => Ty::J,
                crate::flow::FLOAT => Ty::F,
                crate::flow::DOUBLE => Ty::D,
                crate::flow::REF => Ty::L,
                _ => continue,
            };
            let v = self.b.ins().load(t.ir(), MEM, frame, 8 * i as i32);
            if t == Ty::L {
                self.b.declare_value_needs_stack_map(v);
            }
            if i >= locals {
                self.body.stack.push((v, t));
            } else if i == 0 && !self.body.m.is_static() && !this_written {
                self.body.this = Some(v);
            } else {
                self.set_local(i as u16, t, v);
            }
        }
    }

    // --------------------------------------------------------- plumbing

    /// What `pc` of the current body is called in stack maps and traces.
    fn position(&self, pc: usize) -> u32 {
        position(self.body.scope, pc as u32)
    }
    /// The code that follows belongs to the bytecode at `pc`.
    fn at(&mut self, pc: usize) {
        let p = self.position(pc);
        self.b.set_srcloc(loc(p));
    }
    fn cold_block(&mut self) -> Block {
        let b = self.b.create_block();
        self.b.set_cold_block(b);
        b
    }
    fn helper(&mut self, h: H, args: &[Value]) -> Option<Value> {
        let c = call_helper(&mut self.b, self.t, h, args);
        self.b.inst_results(c).first().copied()
    }
    fn thread_load(&mut self, t: ir::Type, off: usize) -> Value {
        self.b.ins().load(t, MEM, self.t, off as i32)
    }
    fn iconst(&mut self, v: i64) -> Value {
        let x = self.b.ins().iconst(ty::I32, v);
        self.consts.insert(x, v as i32 as i64);
        x
    }
    fn addr(&mut self, r: Value) -> Value {
        self.b.ins().uextend(ty::I64, r)
    }
    /// A 32-bit field of the object or metadata `r` points to.
    fn field32(&mut self, r: Value, off: usize) -> Value {
        let a = self.addr(r);
        self.b.ins().load(ty::I32, MEM, a, off as i32)
    }
    fn klass_of(&mut self, r: Value) -> Value {
        let h = self.field32(r, 0);
        self.b.ins().band_imm_s(h, HEADER_KLASS)
    }

    fn var(map: &mut FxHashMap<(u16, Ty), Variable>, b: &mut FunctionBuilder, i: u16, t: Ty) -> Variable {
        *map.entry((i, t)).or_insert_with(|| {
            let v = b.declare_var(t.ir());
            if t == Ty::L {
                b.declare_var_needs_stack_map(v);
            }
            v
        })
    }
    fn set_local(&mut self, i: u16, t: Ty, v: Value) {
        if let Some(l) = &mut self.body.values {
            l[i as usize] = Some(v);
            return;
        }
        if t != Ty::Ret {
            let x = Self::var(&mut self.body.locals, &mut self.b, i, t);
            self.b.def_var(x, v);
        }
    }
    fn local(&mut self, i: u16, t: Ty) -> Value {
        if let (0, Ty::L, Some(v)) = (i, t, self.body.this) {
            return v;
        }
        if let Some(l) = &self.body.values {
            return l[i as usize].expect("local without a value");
        }
        let x = Self::var(&mut self.body.locals, &mut self.b, i, t);
        self.b.use_var(x)
    }

    fn push(&mut self, t: Ty, v: Value) {
        self.body.stack.push((v, t));
    }
    /// Push a reference that is a new value (loaded or returned).
    fn push_ref(&mut self, v: Value) {
        self.b.declare_value_needs_stack_map(v);
        self.body.stack.push((v, Ty::L));
    }
    fn pop(&mut self) -> Value {
        self.body.stack.pop().expect("operand stack underflow").0
    }

    // --------------------------------------------------------- control flow

    fn block_at(&mut self, pc: u32, ctx: Ctx) -> Block {
        if let Some(i) = self.body.blocks.get(&(pc, ctx)) {
            return i.block;
        }
        let block = self.b.create_block();
        self.body.blocks.insert((pc, ctx), BlockInfo { block, stack: None, done: false });
        block
    }

    /// The block at `pc`, to be reached with the current operand stack
    /// (which must have been flushed).
    fn target(&mut self, pc: u32) -> Block {
        let ctx = self.body.ctx;
        self.target_in(pc, ctx)
    }
    fn target_in(&mut self, pc: u32, ctx: Ctx) -> Block {
        let block = self.block_at(pc, ctx);
        let i = self.body.blocks.get_mut(&(pc, ctx)).unwrap();
        if i.stack.is_none() {
            i.stack = Some(self.body.stack.iter().map(|s| s.1).collect());
            self.body.work.insert((ctx, pc));
        }
        block
    }
    /// Store the operand stack in its variables, before leaving the block.
    fn flush(&mut self) {
        for i in 0..self.body.stack.len() {
            let (v, t) = self.body.stack[i];
            if t != Ty::Ret {
                let x = Self::var(&mut self.body.stack_vars, &mut self.b, i as u16, t);
                self.b.def_var(x, v);
            }
        }
    }
    fn goto(&mut self, pc: usize) {
        self.flush();
        let b = self.target(pc as u32);
        self.b.ins().jump(b, &NO_ARGS);
    }
    fn branch(&mut self, cond: Value, taken: usize, next: usize) {
        self.flush();
        let (a, b) = (self.target(taken as u32), self.target(next as u32));
        self.b.ins().brif(cond, a, &NO_ARGS, b, &NO_ARGS);
    }
    /// Before a branch backwards: serve safepoint requests.
    fn poll(&mut self, from: usize, to: usize) {
        if to > from {
            return;
        }
        let p = self.thread_load(ty::I32, offset_of!(Thread, pending));
        let (stop, go) = (self.cold_block(), self.b.create_block());
        self.b.ins().brif(p, stop, &NO_ARGS, go, &NO_ARGS);
        self.b.switch_to_block(stop);
        self.helper(H::Safepoint, &[]);
        self.b.ins().jump(go, &NO_ARGS);
        self.b.switch_to_block(go);
    }

    // --------------------------------------------------------- exceptions

    /// Where to go with an exception pending at `pc`.
    fn landing(&mut self, pc: usize) -> Block {
        self.landing_in(self.outer.len(), pc)
    }
    /// The same for `pc` of the body at `depth`.
    fn landing_in(&mut self, depth: usize, pc: usize) -> Block {
        let body = self.outer.get_mut(depth).unwrap_or(&mut self.body);
        let list = body.handlers(pc);
        if list.is_empty() {
            return self.uncaught(depth);
        }
        let key = (list, body.ctx);
        if let Some(&b) = body.landings.get(&key) {
            return b;
        }
        let b = self.b.create_block();
        self.b.set_cold_block(b);
        body.landing_work.push((key.0.clone(), key.1, b));
        body.landings.insert(key, b);
        b
    }
    /// Where exceptions go that the body at `depth` does not handle.
    fn uncaught(&mut self, depth: usize) -> Block {
        if depth > 0 {
            let call = self.outer.get(depth).unwrap_or(&self.body).call_pc;
            return self.landing_in(depth - 1, call);
        }
        if self.exit.is_none() {
            self.exit = Some(self.cold_block());
        }
        self.exit.unwrap()
    }
    fn landing_body(&mut self, list: Vec<u16>, block: Block) {
        self.b.switch_to_block(block);
        let n = list.len();
        let handlers: Vec<u32> = list.iter().map(|&i| self.body.m.handlers[i as usize].handler as u32).collect();
        self.at(handlers[0] as usize);
        let catch_all = self.body.m.handlers[list[0] as usize].catch_type == 0;
        let index = if catch_all {
            None
        } else {
            let list = arena::alloc_slice(list);
            let a = [self.body.m.0 as i64, list.as_ptr() as i64, n as i64];
            let a = a.map(|v| self.b.ins().iconst(ty::I32, v));
            self.helper(H::FindHandler, &a)
        };
        let exc = self.thread_load(ty::I32, offset_of!(Thread, exception));
        self.b.declare_value_needs_stack_map(exc);
        self.body.stack = vec![(exc, Ty::L)];
        self.flush();
        for (i, &h) in handlers.iter().enumerate() {
            let hit = self.b.create_block();
            let next = self.b.create_block();
            match index {
                None => {
                    self.b.ins().jump(hit, &NO_ARGS);
                }
                Some(x) => {
                    let c = self.b.ins().icmp_imm_s(IntCC::Equal, x, i as i64);
                    self.b.ins().brif(c, hit, &NO_ARGS, next, &NO_ARGS);
                }
            }
            self.b.switch_to_block(hit);
            let zero = self.b.ins().iconst(ty::I32, 0);
            self.b.ins().store(MEM, zero, self.t, offset_of!(Thread, exception) as i32);
            let target = self.target(h);
            self.b.ins().jump(target, &NO_ARGS);
            self.b.switch_to_block(next);
            if index.is_none() {
                self.b.ins().trap(ir::TrapCode::unwrap_user(1));
                return;
            }
        }
        self.body.stack.clear();
        let out = self.uncaught(self.outer.len());
        self.b.ins().jump(out, &NO_ARGS);
    }
    /// After a call at `pc`: leave if it threw.
    fn check(&mut self, pc: usize) {
        let exc = self.thread_load(ty::I32, offset_of!(Thread, exception));
        let out = self.landing(pc);
        let ok = self.b.create_block();
        self.b.ins().brif(exc, out, &NO_ARGS, ok, &NO_ARGS);
        self.b.switch_to_block(ok);
    }
    /// A helper that reports a throw by returning 0.
    fn check_nonzero(&mut self, v: Value, pc: usize) {
        let out = self.landing(pc);
        let ok = self.b.create_block();
        self.b.ins().brif(v, ok, &NO_ARGS, out, &NO_ARGS);
        self.b.switch_to_block(ok);
    }
    /// The shared block that throws `kind`; its parameters are the pc and
    /// (for `Index`) the index.
    fn trap(&mut self, kind: Trap, pc: usize) -> Block {
        let out = self.landing(pc);
        if let Some(&b) = self.traps.get(&(kind, out)) {
            return b;
        }
        let b = self.cold_block();
        self.traps.insert((kind, out), b);
        self.b.append_block_param(b, ty::I32);
        if kind == Trap::Index {
            self.b.append_block_param(b, ty::I32);
        }
        b
    }
    fn trap_body(&mut self, kind: Trap, out: Block, b: Block) {
        self.b.switch_to_block(b);
        self.b.set_srcloc(loc(PC_IN_THREAD));
        let args = self.b.block_params(b).to_vec();
        self.helper(
            match kind {
                Trap::Npe => H::ThrowNpe,
                Trap::Index => H::ThrowIndex,
                Trap::Arith => H::ThrowArith,
            },
            &args,
        );
        self.b.ins().jump(out, &NO_ARGS);
    }
    fn null_check(&mut self, r: Value, pc: usize) {
        if Some(r) == self.body.this || !self.nonnull.insert(r) {
            return;
        }
        let out = self.trap(Trap::Npe, pc);
        let ok = self.b.create_block();
        let p = self.position(pc);
        let p = self.b.ins().iconst(ty::I32, p as i64);
        self.b.ins().brif(r, ok, &NO_ARGS, out, &[BlockArg::Value(p)]);
        self.b.switch_to_block(ok);
    }

    // --------------------------------------------------------- heap access

    fn load_field(&mut self, kind: Kind, base: Value, off: i32) -> Value {
        let i = self.b.ins();
        match kind {
            Kind::Boolean => i.uload8(ty::I32, MEM, base, off),
            Kind::Byte => i.sload8(ty::I32, MEM, base, off),
            Kind::Char => i.uload16(ty::I32, MEM, base, off),
            Kind::Short => i.sload16(ty::I32, MEM, base, off),
            _ => i.load(Ty::of(kind).ir(), MEM, base, off),
        }
    }
    fn store_field(&mut self, kind: Kind, v: Value, base: Value, off: i32) {
        let v = if kind == Kind::Boolean { self.b.ins().band_imm_s(v, 1) } else { v };
        let i = self.b.ins();
        match kind {
            Kind::Boolean | Kind::Byte => i.istore8(MEM, v, base, off),
            Kind::Char | Kind::Short => i.istore16(MEM, v, base, off),
            _ => i.store(MEM, v, base, off),
        };
    }
    /// After storing reference `v` in `obj`.
    fn barrier(&mut self, obj: Value, v: Value) {
        if self.consts.contains_key(&v) {
            return; // null
        }
        let young = self.thread_load(ty::I32, offset_of!(Thread, young_start));
        let old = self.b.ins().icmp(IntCC::UnsignedLessThan, obj, young);
        let (maybe, slow, done) = (self.cold_block(), self.cold_block(), self.b.create_block());
        self.b.ins().brif(old, maybe, &NO_ARGS, done, &NO_ARGS);
        self.b.switch_to_block(maybe);
        let c = self.b.ins().icmp(IntCC::UnsignedGreaterThanOrEqual, v, young);
        self.b.ins().brif(c, slow, &NO_ARGS, done, &NO_ARGS);
        self.b.switch_to_block(slow);
        self.helper(H::Remember, &[obj]);
        self.b.ins().jump(done, &NO_ARGS);
        self.b.switch_to_block(done);
    }
    /// Checks and computes the address of an element (without `DATA`).
    fn element(&mut self, arr: Value, i: Value, size: u32, pc: usize) -> Value {
        self.null_check(arr, pc);
        let a = self.addr(arr);
        let len = self.b.ins().load(ty::I32, MEM, a, LENGTH as i32);
        let c = self.b.ins().icmp(IntCC::UnsignedLessThan, i, len);
        let out = self.trap(Trap::Index, pc);
        let ok = self.b.create_block();
        let p = self.position(pc);
        let p = self.b.ins().iconst(ty::I32, p as i64);
        self.b.ins().brif(c, ok, &NO_ARGS, out, &[BlockArg::Value(p), BlockArg::Value(i)]);
        self.b.switch_to_block(ok);
        let i = self.b.ins().uextend(ty::I64, i);
        let i = if size > 1 { self.b.ins().ishl_imm_u(i, size.trailing_zeros() as i64) } else { i };
        self.b.ins().iadd(a, i)
    }
    fn array_load(&mut self, kind: Kind, pc: usize) {
        let i = self.pop();
        let arr = self.pop();
        let a = self.element(arr, i, kind.bytes(), pc);
        let v = self.load_field(kind, a, DATA as i32);
        if kind == Kind::Ref { self.push_ref(v) } else { self.push(Ty::of(kind), v) }
    }
    fn array_store(&mut self, kind: Kind, pc: usize) {
        let v = self.pop();
        let i = self.pop();
        let arr = self.pop();
        let a = self.element(arr, i, kind.bytes(), pc);
        if kind == Kind::Ref && !self.consts.contains_key(&v) {
            // The element type must accept the value.
            let (test, slow, ok) = (self.b.create_block(), self.cold_block(), self.b.create_block());
            self.b.ins().brif(v, test, &NO_ARGS, ok, &NO_ARGS);
            self.b.switch_to_block(test);
            let ak = self.klass_of(arr);
            let comp = self.field32(ak, offset_of!(Klass, component));
            let vk = self.klass_of(v);
            let same = self.b.ins().icmp(IntCC::Equal, comp, vk);
            let obj = self.b.ins().icmp_imm_s(IntCC::Equal, comp, vm().wk.object.unwrap().0 as i32 as i64);
            let good = self.b.ins().bor(same, obj);
            self.b.ins().brif(good, ok, &NO_ARGS, slow, &NO_ARGS);
            self.b.switch_to_block(slow);
            self.helper(H::StoreCheck, &[arr, v]);
            self.check(pc);
            self.b.ins().jump(ok, &NO_ARGS);
            self.b.switch_to_block(ok);
            // A collection may have moved the array during the call.
            let base = self.addr(arr);
            let i = self.b.ins().uextend(ty::I64, i);
            let i = self.b.ins().ishl_imm_u(i, 2);
            let a = self.b.ins().iadd(base, i);
            self.store_field(kind, v, a, DATA as i32);
            self.barrier(arr, v);
            return;
        }
        // Booleans and bytes share bastore: no masking.
        let kind = if kind == Kind::Boolean { Kind::Byte } else { kind };
        self.store_field(kind, v, a, DATA as i32);
    }

    /// The value a site's cell holds once resolved, else the helper's.
    fn site_value(&mut self, s: S, h: H, pc: usize) -> Value {
        let a = self.b.ins().iconst(ty::I64, s.0 as i64);
        let v = self.b.ins().load(ty::I32, MEM, a, 0);
        let (slow, ok) = (self.cold_block(), self.b.create_block());
        let r = self.b.append_block_param(ok, ty::I32);
        self.b.ins().brif(v, ok, &[BlockArg::Value(v)], slow, &NO_ARGS);
        self.b.switch_to_block(slow);
        let sv = self.b.ins().iconst(ty::I32, s.0 as i64);
        let x = self.helper(h, &[sv]).unwrap();
        let out = self.landing(pc);
        self.b.ins().brif(x, ok, &[BlockArg::Value(x)], out, &NO_ARGS);
        self.b.switch_to_block(ok);
        r
    }

    fn get_put(&mut self, op: u8, cp: u16, pc: usize) {
        let k = self.body.k;
        let is_static = op <= 0xb3;
        let is_get = op & 1 == 0;
        let f = peek_field(k, cp).filter(|f| f.is_static() == is_static);
        let kind = match f {
            Some(f) => f.kind,
            None => Kind::from_desc(member_info(k, cp).2.get()[0]),
        };
        let val = if is_get { None } else { Some(self.pop()) };
        let (obj, base, off);
        if is_static {
            obj = None;
            off = 0;
            base = match f {
                Some(f) if f.klass.state == State::Initialized => self.b.ins().iconst(ty::I64, f.offset as i64),
                _ => {
                    let a = self.site_value(site(k, cp, rt::STATIC), H::StaticAddr, pc);
                    self.addr(a)
                }
            };
        } else {
            let o = self.pop();
            obj = Some(o);
            match f {
                Some(f) => {
                    self.null_check(o, pc);
                    base = self.addr(o);
                    off = f.offset as i32;
                }
                None => {
                    // Resolution errors come before the null check.
                    let d = self.site_value(site(k, cp, 0), H::FieldOffset, pc);
                    self.null_check(o, pc);
                    let a = self.b.ins().iadd(o, d);
                    base = self.addr(a);
                    off = 0;
                }
            }
        }
        match val {
            None => {
                let v = self.load_field(kind, base, off);
                if kind == Kind::Ref { self.push_ref(v) } else { self.push(Ty::of(kind), v) }
            }
            Some(v) => {
                self.store_field(kind, v, base, off);
                if let (Kind::Ref, Some(o)) = (kind, obj) {
                    self.barrier(o, v);
                }
            }
        }
    }

    /// Allocates `size` bytes for an object of class `k` inline, or calls
    /// `slow`, whose result is the object.
    fn allocate(&mut self, k: Value, size: Value, pc: usize, pre: Option<Value>, slow: impl FnOnce(&mut Self) -> Value) -> Value {
        let top = self.thread_load(ty::I32, offset_of!(Thread, top));
        let limit = self.thread_load(ty::I32, offset_of!(Thread, limit));
        let room = self.b.ins().isub(limit, top);
        let mut fits = self.b.ins().icmp(IntCC::UnsignedLessThanOrEqual, size, room);
        if let Some(p) = pre {
            fits = self.b.ins().band(fits, p);
        }
        let (fast, slow_b, done) = (self.b.create_block(), self.cold_block(), self.b.create_block());
        let r = self.b.append_block_param(done, ty::I32);
        self.b.ins().brif(fits, fast, &NO_ARGS, slow_b, &NO_ARGS);
        self.b.switch_to_block(slow_b);
        let x = slow(self);
        let out = self.landing(pc);
        self.b.ins().brif(x, done, &[BlockArg::Value(x)], out, &NO_ARGS);
        self.b.switch_to_block(fast);
        let new_top = self.b.ins().iadd(top, size);
        self.b.ins().store(MEM, new_top, self.t, offset_of!(Thread, top) as i32);
        let a = self.addr(top);
        self.b.ins().store(MEM, k, a, 0);
        self.b.ins().jump(done, &[BlockArg::Value(top)]);
        self.b.switch_to_block(done);
        self.b.declare_value_needs_stack_map(r);
        self.nonnull.insert(r);
        r
    }
    fn new_object(&mut self, k: K, pc: usize) -> Value {
        let kv = self.b.ins().iconst(ty::I32, k.0 as i64);
        let size = self.b.ins().iconst(ty::I32, k.object_bytes as i64);
        self.allocate(kv, size, pc, None, |s| s.helper(H::New, &[kv]).unwrap())
    }
    fn new_array(&mut self, k: K, pc: usize) {
        let len = self.pop();
        let kv = self.b.ins().iconst(ty::I32, k.0 as i64);
        let slow = |s: &mut Self| s.helper(H::NewArray, &[kv, len]).unwrap();
        // Small arrays inline; the length also rules out negative ones.
        let c = self.consts.get(&len).copied();
        let r = match c {
            Some(n) if (0..=1024).contains(&n) => {
                let size = self.b.ins().iconst(ty::I32, array_bytes(k, n as i32) as i64);
                self.allocate(kv, size, pc, None, slow)
            }
            Some(_) => {
                let r = slow(self);
                self.check_nonzero(r, pc);
                self.b.declare_value_needs_stack_map(r);
                self.push(Ty::L, r);
                return;
            }
            None => {
                let small = self.b.ins().icmp_imm_u(IntCC::UnsignedLessThanOrEqual, len, 4096);
                let sh = k.elem.bytes().trailing_zeros() as i64;
                let bytes = if sh > 0 { self.b.ins().ishl_imm_u(len, sh) } else { len };
                let bytes = self.b.ins().iadd_imm_s(bytes, 11);
                let bytes = self.b.ins().band_imm_s(bytes, !3);
                self.allocate(kv, bytes, pc, Some(small), slow)
            }
        };
        // The slow path has stored the same length already.
        let a = self.addr(r);
        self.b.ins().store(MEM, len, a, LENGTH as i32);
        self.push(Ty::L, r);
    }

    // --------------------------------------------------------- casts

    /// Is non-null `r` an instance of `k`? Leaves the current block; `yes`
    /// and `slow` get control.
    fn type_test(&mut self, r: Value, k: K, yes: Block, slow: Block, yes_args: &[BlockArg]) {
        let kv = k.0 as i32 as i64;
        let rk = self.klass_of(r);
        let c = if k.shape == Shape::Array || k.is_interface() || k.depth as usize >= DISPLAY {
            let same = self.b.ins().icmp_imm_s(IntCC::Equal, rk, kv);
            let last = self.field32(rk, offset_of!(Klass, last_cast));
            let hit = self.b.ins().icmp_imm_s(IntCC::Equal, last, kv);
            self.b.ins().bor(same, hit)
        } else if k.flags.is_final() {
            self.b.ins().icmp_imm_s(IntCC::Equal, rk, kv)
        } else {
            let d = self.field32(rk, offset_of!(Klass, display) + 4 * k.depth as usize);
            self.b.ins().icmp_imm_s(IntCC::Equal, d, kv)
        };
        self.b.ins().brif(c, yes, yes_args, slow, &NO_ARGS);
    }
    fn check_cast(&mut self, cp: u16, pc: usize) {
        let r = self.body.stack.last().unwrap().0;
        if self.consts.contains_key(&r) {
            return;
        }
        let (test, ok) = (self.b.create_block(), self.b.create_block());
        self.b.ins().brif(r, test, &NO_ARGS, ok, &NO_ARGS);
        self.b.switch_to_block(test);
        match peek_class(self.body.k, cp) {
            Some(k) => {
                let slow = self.cold_block();
                self.type_test(r, k, ok, slow, &NO_ARGS);
                self.b.switch_to_block(slow);
                let kv = self.b.ins().iconst(ty::I32, k.0 as i64);
                self.helper(H::CheckCast, &[r, kv]);
            }
            None => {
                let kv = self.site_value(site(self.body.k, cp, 0), H::ClassOf, pc);
                self.helper(H::CheckCast, &[r, kv]);
            }
        }
        self.check(pc);
        self.b.ins().jump(ok, &NO_ARGS);
        self.b.switch_to_block(ok);
    }
    fn instance_of(&mut self, cp: u16, pc: usize) {
        let r = self.pop();
        let (test, done) = (self.b.create_block(), self.b.create_block());
        let res = self.b.append_block_param(done, ty::I32);
        let zero = self.b.ins().iconst(ty::I32, 0);
        self.b.ins().brif(r, test, &NO_ARGS, done, &[BlockArg::Value(zero)]);
        self.b.switch_to_block(test);
        match peek_class(self.body.k, cp) {
            Some(k) => {
                let one = self.b.ins().iconst(ty::I32, 1);
                if k.shape == Shape::Array || k.is_interface() || k.depth as usize >= DISPLAY {
                    let slow = self.b.create_block();
                    self.type_test(r, k, done, slow, &[BlockArg::Value(one)]);
                    self.b.switch_to_block(slow);
                    let kv = self.b.ins().iconst(ty::I32, k.0 as i64);
                    let v = self.helper(H::InstanceOf, &[r, kv]).unwrap();
                    self.b.ins().jump(done, &[BlockArg::Value(v)]);
                } else {
                    let no = self.b.create_block();
                    self.type_test(r, k, done, no, &[BlockArg::Value(one)]);
                    self.b.switch_to_block(no);
                    let zero = self.b.ins().iconst(ty::I32, 0);
                    self.b.ins().jump(done, &[BlockArg::Value(zero)]);
                }
            }
            None => {
                let kv = self.site_value(site(self.body.k, cp, 0), H::ClassOf, pc);
                let v = self.helper(H::InstanceOf, &[r, kv]).unwrap();
                self.b.ins().jump(done, &[BlockArg::Value(v)]);
            }
        }
        self.b.switch_to_block(done);
        self.push(Ty::I, res);
    }

    // --------------------------------------------------------- calls

    fn invoke(&mut self, op: u8, cp: u16, pc: usize) {
        let k = self.body.k;
        let desc = member_info(k, cp).2.get();
        let mut types: Vec<Ty> = vec![];
        if op != 0xb8 {
            types.push(Ty::L);
        }
        types.extend(param_kinds(desc).map(Ty::of));
        debug_assert!(self.body.stack.len() >= types.len(), "stack underflow at {pc} (opcode {op:#x}) in {}: {} with {:?}; code {:x?}", *self.body.m, Show(desc), self.body.stack, self.body.code);
        let at = self.body.stack.len() - types.len();
        let args: Vec<Value> = self.body.stack.drain(at..).map(|s| s.0).collect();
        let ret = ret_kind(desc);
        let m = peek_method(k, cp).filter(|m| m.is_static() == (op == 0xb8));
        if op == 0xb8 {
            if let Some(v) = m.and_then(|m| self.intrinsic(m, &args)) {
                self.push(Ty::of(ret), v);
                return;
            }
        }
        if self.try_inline(op, m, &args, pc) {
            return;
        }
        // `target`: the Method to run.
        let target = match (op, m) {
            (0xb8, Some(m)) if m.klass.state == State::Initialized => self.b.ins().iconst(ty::I64, m.0 as i64),
            (0xb8, _) => {
                let v = self.site_value(site(k, cp, 0), H::InvokeStatic, pc);
                self.addr(v)
            }
            (0xb7, Some(m)) => {
                self.null_check(args[0], pc);
                self.b.ins().iconst(ty::I64, rt::special_target(k, m).0 as i64)
            }
            (0xb7, None) => {
                let v = self.site_value(site(k, cp, rt::SPECIAL), H::InvokeStatic, pc);
                self.null_check(args[0], pc);
                self.addr(v)
            }
            (0xb6, Some(m)) if inline::is_final(m) => {
                self.null_check(args[0], pc);
                self.b.ins().iconst(ty::I64, m.0 as i64)
            }
            (0xb6, Some(m)) if m.vtable_index != NO_VTABLE => {
                self.null_check(args[0], pc);
                let rk = self.klass_of(args[0]);
                let v = self.field32(rk, VTABLE + 4 * m.vtable_index as usize);
                self.addr(v)
            }
            _ => {
                self.null_check(args[0], pc);
                let s = site(k, cp, 0);
                let rk = self.klass_of(args[0]);
                let a = self.b.ins().iconst(ty::I64, s.0 as i64);
                let cached = self.b.ins().load(ty::I32, MEM, a, offset_of!(rt::Site, a) as i32);
                let hit = self.b.ins().icmp(IntCC::Equal, cached, rk);
                let (fast, slow, ok) = (self.b.create_block(), self.cold_block(), self.b.create_block());
                let r = self.b.append_block_param(ok, ty::I32);
                self.b.ins().brif(hit, fast, &NO_ARGS, slow, &NO_ARGS);
                self.b.switch_to_block(slow);
                let sv = self.b.ins().iconst(ty::I32, s.0 as i64);
                let x = self.helper(H::InvokeVirtual, &[sv, args[0]]).unwrap();
                let out = self.landing(pc);
                self.b.ins().brif(x, ok, &[BlockArg::Value(x)], out, &NO_ARGS);
                self.b.switch_to_block(fast);
                let x = self.b.ins().load(ty::I32, MEM, a, offset_of!(rt::Site, b) as i32);
                self.b.ins().jump(ok, &[BlockArg::Value(x)]);
                self.b.switch_to_block(ok);
                self.addr(r)
            }
        };
        self.call(target, &types, ret, &args, pc);
    }
    /// Calls the Method at `target` and pushes the result.
    fn call(&mut self, target: Value, types: &[Ty], ret: Kind, args: &[Value], pc: usize) {
        let sig = self.b.import_signature(java_sig(types, ret));
        let entry = self.b.ins().load(ty::I64, MEM, target, offset_of!(Method, entry) as i32);
        let c = self.b.ins().call_indirect(sig, entry, args);
        let r = self.b.inst_results(c).first().copied();
        if let (Kind::Ref, Some(r)) = (ret, r) {
            self.b.declare_value_needs_stack_map(r);
        }
        self.check(pc);
        if let Some(r) = r {
            self.push(Ty::of(ret), r);
        }
    }

    /// Puts the callee's code in place of a call of `m`, if that is known
    /// and worth it.
    fn try_inline(&mut self, op: u8, m: Option<M>, args: &[Value], pc: usize) -> bool {
        let Some(mut m) = m else { return false };
        let mut certain = true;
        match op {
            0xb7 => m = rt::special_target(self.body.k, m),
            0xb6 if !inline::is_final(m) => {
                if m.vtable_index == NO_VTABLE || m.overridden {
                    return false;
                }
                certain = false;
            }
            0xb6 | 0xb8 => {}
            _ => return false,
        }
        let depth = self.outer.len() + 1;
        let recursive = m == self.body.m || self.outer.iter().any(|b| b.m == m);
        if recursive || self.scopes.len() + 1 >= MAX_SCOPES || !inline::is_worth(m, depth, self.inlined) {
            return false;
        }
        if op != 0xb8 {
            self.null_check(args[0], pc);
        }
        self.inlined += m.code.len();
        vm().jit.stats.inlined += 1;
        if certain {
            if let Some(v) = self.inline_body(m, args, pc) {
                self.push(Ty::of(m.ret), v);
            }
            return true;
        }
        // A class loaded later may override it: compare with the receiver's
        // vtable entry.
        vm().jit.stats.guarded += 1;
        let rk = self.klass_of(args[0]);
        let actual = self.field32(rk, VTABLE + 4 * m.vtable_index as usize);
        let same = self.b.ins().icmp_imm_s(IntCC::Equal, actual, m.0 as i32 as i64);
        let (fast, slow, done) = (self.b.create_block(), self.cold_block(), self.b.create_block());
        let t = Ty::of(m.ret);
        let r = (m.ret != Kind::Void).then(|| self.b.append_block_param(done, t.ir()));
        self.b.ins().brif(same, fast, &NO_ARGS, slow, &NO_ARGS);

        self.b.switch_to_block(slow);
        let target = self.addr(actual);
        self.call(target, &arg_types(m), m.ret, args, pc);
        let v = r.map(|_| BlockArg::Value(self.pop()));
        self.b.ins().jump(done, v.as_slice());

        self.b.switch_to_block(fast);
        let known = self.nonnull.clone();
        let v = self.inline_body(m, args, pc).map(BlockArg::Value);
        self.nonnull = known;
        self.b.ins().jump(done, v.as_slice());

        self.b.switch_to_block(done);
        if let Some(r) = r {
            if t == Ty::L { self.push_ref(r) } else { self.push(t, r) }
        }
        true
    }
    /// The code of `m`, called at `pc` with `args`; continues where it
    /// returns.
    fn inline_body(&mut self, m: M, args: &[Value], pc: usize) -> Option<Value> {
        let o = Outline::of(m);
        self.scopes.push(Scope { method: m, call: self.position(pc) });
        let mut body = Body::new(m, o.leaders);
        body.scope = self.scopes.len() as u32;
        body.call_pc = pc;
        if !o.branches {
            body.values = Some(vec![None; m.max_locals as usize + 1]);
        }
        self.outer.push(std::mem::replace(&mut self.body, body));
        let mut i = 0;
        for (n, (&v, t)) in args.iter().zip(arg_types(m)).enumerate() {
            if n == 0 && !m.is_static() && !o.this_written {
                self.body.this = Some(v);
            } else {
                self.set_local(i, t, v);
            }
            i += 1 + t.wide() as u16;
        }
        let v = if o.branches { self.inline_blocks() } else { self.inline_line() };
        self.body = self.outer.pop().unwrap();
        self.at(pc);
        v
    }
    /// The current body, which has no branches.
    fn inline_line(&mut self) -> Option<Value> {
        let code = self.body.code;
        let mut pc = 0;
        while !(0xac..=0xb1).contains(&code[pc]) {
            let next = pc + instr_len(code, pc);
            self.at(pc);
            self.instruction(code[pc], pc, next);
            pc = next;
        }
        if code[pc] == 0xb1 { None } else { Some(self.pop()) }
    }
    fn inline_blocks(&mut self) -> Option<Value> {
        let done = self.b.create_block();
        let ret = self.body.m.ret;
        let r = (ret != Kind::Void).then(|| self.b.append_block_param(done, Ty::of(ret).ir()));
        if let (Kind::Ref, Some(r)) = (ret, r) {
            self.b.declare_value_needs_stack_map(r);
        }
        self.body.done = Some(done);
        // What the caller knows holds in every block.
        let known = std::mem::take(&mut self.nonnull);
        self.body.nonnull = known;
        self.goto(0);
        self.blocks();
        self.nonnull = std::mem::take(&mut self.body.nonnull);
        self.b.switch_to_block(done);
        r
    }

    /// Static methods that are a machine instruction or two.
    fn intrinsic(&mut self, m: M, args: &[Value]) -> Option<Value> {
        if m.klass.loader != 0 || !matches!(m.klass.name.get(), b"java/lang/Math" | b"java/lang/StrictMath") {
            return None;
        }
        Some(match (m.name.get(), m.desc.get()) {
            (b"sqrt", _) => self.b.ins().sqrt(args[0]),
            (b"abs", b"(D)D" | b"(F)F") => self.b.ins().fabs(args[0]),
            (b"max", b"(II)I") => self.b.ins().smax(args[0], args[1]),
            (b"min", b"(II)I") => self.b.ins().smin(args[0], args[1]),
            _ => return None,
        })
    }

    /// The function object's class implements the interface; its fields are
    /// the captured values, laid out from the call site's descriptor.
    fn invoke_dynamic(&mut self, cp: u16, pc: usize) {
        let k = self.body.k;
        let kinds = crate::indy::captures(k, cp);
        let (offsets, size) = crate::indy::layout(&kinds);
        let at = self.body.stack.len() - kinds.len();
        let s = site(k, cp, 0);
        let kv = self.site_value(s, H::Indy, pc);
        let args: Vec<Value> = self.body.stack.drain(at..).map(|s| s.0).collect();
        let size = self.b.ins().iconst(ty::I32, size as i64);
        let r = self.allocate(kv, size, pc, None, |s| s.helper(H::New, &[kv]).unwrap());
        let a = self.addr(r);
        for ((v, &kind), off) in args.iter().zip(&kinds).zip(offsets) {
            self.store_field(kind, *v, a, off as i32);
        }
        self.push(Ty::L, r);
    }

    // --------------------------------------------------------- the bytecodes

    fn bytecodes(&mut self, start: usize) {
        let ctx = self.body.ctx;
        let info = self.body.blocks.get_mut(&(start as u32, ctx)).unwrap();
        if info.done {
            return;
        }
        info.done = true;
        let block = info.block;
        let types = info.stack.clone().unwrap();
        self.b.switch_to_block(block);
        self.nonnull.clone_from(&self.body.nonnull);
        self.body.stack.clear();
        for (i, t) in types.into_iter().enumerate() {
            let v = if t == Ty::Ret {
                self.t
            } else {
                let x = Self::var(&mut self.body.stack_vars, &mut self.b, i as u16, t);
                self.b.use_var(x)
            };
            self.body.stack.push((v, t));
        }
        let code = self.body.code;
        let mut pc = start;
        loop {
            self.at(pc);
            let next = pc + instr_len(code, pc);
            if self.instruction(code[pc], pc, next) {
                return;
            }
            pc = next;
            if self.body.leaders[pc] {
                self.goto(pc);
                return;
            }
        }
    }

    fn load_local(&mut self, i: u16, t: Ty) {
        let v = self.local(i, t);
        self.push(t, v);
    }
    fn store_local(&mut self, i: u16) {
        let (v, t) = self.body.stack.pop().unwrap();
        self.set_local(i, t, v);
    }
    fn binary(&mut self, t: Ty, f: impl FnOnce(&mut Self, Value, Value) -> Value) {
        let y = self.pop();
        let x = self.pop();
        let v = f(self, x, y);
        self.push(t, v);
    }
    fn unary(&mut self, t: Ty, f: impl FnOnce(&mut Self, Value) -> Value) {
        let x = self.pop();
        let v = f(self, x);
        self.push(t, v);
    }
    /// idiv, ldiv, irem, lrem.
    fn divide(&mut self, t: Ty, rem: bool, pc: usize) {
        let y = self.pop();
        let x = self.pop();
        let known = self.consts.get(&y).copied();
        if !known.is_some_and(|c| c != 0) {
            let out = self.trap(Trap::Arith, pc);
            let ok = self.b.create_block();
            let p = self.position(pc);
        let p = self.b.ins().iconst(ty::I32, p as i64);
            self.b.ins().brif(y, ok, &NO_ARGS, out, &[BlockArg::Value(p)]);
            self.b.switch_to_block(ok);
        }
        let v = if known.is_some_and(|c| c != 0 && c != -1) {
            if rem { self.b.ins().srem(x, y) } else { self.b.ins().sdiv(x, y) }
        } else {
            // MIN / -1 overflows in hardware; x / -1 = -x, x % -1 = 0.
            let c = self.b.ins().icmp_imm_s(IntCC::Equal, y, -1);
            let (neg, div, done) = (self.cold_block(), self.b.create_block(), self.b.create_block());
            let r = self.b.append_block_param(done, t.ir());
            self.b.ins().brif(c, neg, &NO_ARGS, div, &NO_ARGS);
            self.b.switch_to_block(neg);
            let v = if rem { self.b.ins().iconst(t.ir(), 0) } else { self.b.ins().ineg(x) };
            self.b.ins().jump(done, &[BlockArg::Value(v)]);
            self.b.switch_to_block(div);
            let v = if rem { self.b.ins().srem(x, y) } else { self.b.ins().sdiv(x, y) };
            self.b.ins().jump(done, &[BlockArg::Value(v)]);
            self.b.switch_to_block(done);
            r
        };
        self.push(t, v);
    }

    /// lcmp, fcmp*, dcmp*: together with the comparison with zero that
    /// usually follows. Returns true if it ended the block.
    fn compare(&mut self, op: u8, pc: usize, next: usize) -> Option<(usize, bool)> {
        let y = self.pop();
        let x = self.pop();
        let nop = self.body.code.get(next).copied().unwrap_or(0);
        if !self.body.leaders[next] && (0x99..=0x9e).contains(&nop) {
            let to = (next as i32 + i16_at(self.body.code, next + 1)) as usize;
            let c = if op == 0x94 {
                self.b.ins().icmp(int_cc(nop - 0x99), x, y)
            } else {
                // NaN compares as -1 (…l) or 1 (…g).
                let g = op == 0x96 || op == 0x98;
                let cc = match nop {
                    0x99 => FloatCC::Equal,
                    0x9a => FloatCC::NotEqual,
                    0x9b if g => FloatCC::LessThan,
                    0x9b => FloatCC::UnorderedOrLessThan,
                    0x9c if g => FloatCC::UnorderedOrGreaterThanOrEqual,
                    0x9c => FloatCC::GreaterThanOrEqual,
                    0x9d if g => FloatCC::UnorderedOrGreaterThan,
                    0x9d => FloatCC::GreaterThan,
                    _ if g => FloatCC::LessThanOrEqual,
                    _ => FloatCC::UnorderedOrLessThanOrEqual,
                };
                self.b.ins().fcmp(cc, x, y)
            };
            self.poll(next, to);
            self.branch(c, to, next + 3);
            return Some((pc, true));
        }
        let (gt, lt) = match op {
            0x94 => (self.b.ins().icmp(IntCC::SignedGreaterThan, x, y), self.b.ins().icmp(IntCC::SignedLessThan, x, y)),
            0x95 | 0x97 => (self.b.ins().fcmp(FloatCC::GreaterThan, x, y), self.b.ins().fcmp(FloatCC::UnorderedOrLessThan, x, y)),
            _ => (self.b.ins().fcmp(FloatCC::UnorderedOrGreaterThan, x, y), self.b.ins().fcmp(FloatCC::LessThan, x, y)),
        };
        let gt = self.b.ins().uextend(ty::I32, gt);
        let lt = self.b.ins().uextend(ty::I32, lt);
        let v = self.b.ins().isub(gt, lt);
        self.push(Ty::I, v);
        None
    }

    fn method_return(&mut self, v: Option<Value>) {
        if let Some(done) = self.body.done {
            let v = v.map(BlockArg::Value);
            self.b.ins().jump(done, v.as_slice());
            return;
        }
        if let Some(l) = self.lock {
            if let (Some(v), Kind::Ref) = (v, self.body.m.ret) {
                self.b.declare_value_needs_stack_map(v);
            }
            let l = self.b.use_var(l);
            self.helper(H::Unlock, &[l]);
        }
        self.b.ins().return_(v.as_slice());
    }

    fn constant(&mut self, cp: u16, pc: usize) {
        let k = self.body.k;
        match k.cp.tag(cp) {
            tag::INTEGER => {
                let v = self.iconst(k.cp.data(cp) as i32 as i64);
                self.push(Ty::I, v);
            }
            tag::FLOAT => {
                let v = self.b.ins().f32const(ir::immediates::Ieee32::with_bits(k.cp.data(cp)));
                self.push(Ty::F, v);
            }
            tag::LONG => {
                let v = self.b.ins().iconst(ty::I64, k.cp.long(cp) as i64);
                self.consts.insert(v, k.cp.long(cp) as i64);
                self.push(Ty::J, v);
            }
            tag::DOUBLE => {
                let v = self.b.ins().f64const(ir::immediates::Ieee64::with_bits(k.cp.long(cp)));
                self.push(Ty::D, v);
            }
            t => {
                let cell = match t {
                    tag::OBJECT_R => Some(k.cp.data(cp)),
                    tag::CLASS_R => rt::mirror_cell(P::from_raw(k.cp.data(cp))).ok(),
                    _ => None,
                };
                let a = match cell {
                    Some(c) => self.b.ins().iconst(ty::I64, c as i64),
                    None => {
                        let c = self.site_value(site(k, cp, 0), H::Ldc, pc);
                        self.addr(c)
                    }
                };
                let v = self.b.ins().load(ty::I32, MEM, a, 0);
                self.nonnull.insert(v);
                self.push_ref(v);
            }
        }
    }

    /// Returns true if the instruction ended the block.
    fn instruction(&mut self, op: u8, pc: usize, next: usize) -> bool {
        use Ty::*;
        let code = self.body.code;
        let to16 = |s: &Self| (pc as i32 + i16_at(s.body.code, pc + 1)) as usize;
        match op {
            0x00 => {}
            0x01 => {
                let v = self.iconst(0);
                self.push(L, v);
            }
            0x02..=0x08 => {
                let v = self.iconst(op as i64 - 3);
                self.push(I, v);
            }
            0x09 | 0x0a => {
                let v = self.b.ins().iconst(ty::I64, op as i64 - 9);
                self.consts.insert(v, op as i64 - 9);
                self.push(J, v);
            }
            0x0b..=0x0d => {
                let v = self.b.ins().f32const((op - 0x0b) as f32);
                self.push(F, v);
            }
            0x0e | 0x0f => {
                let v = self.b.ins().f64const((op - 0x0e) as f64);
                self.push(D, v);
            }
            0x10 => {
                let v = self.iconst(code[pc + 1] as i8 as i64);
                self.push(I, v);
            }
            0x11 => {
                let v = self.iconst(i16_at(code, pc + 1) as i64);
                self.push(I, v);
            }
            0x12 => self.constant(code[pc + 1] as u16, pc),
            0x13 | 0x14 => self.constant(u16_at(code, pc + 1), pc),
            0x15..=0x19 => self.load_local(code[pc + 1] as u16, LOCAL_TYPES[op as usize - 0x15]),
            0x1a..=0x2d => self.load_local((op as u16 - 0x1a) % 4, LOCAL_TYPES[(op as usize - 0x1a) / 4]),
            0x2e => self.array_load(Kind::Int, pc),
            0x2f => self.array_load(Kind::Long, pc),
            0x30 => self.array_load(Kind::Float, pc),
            0x31 => self.array_load(Kind::Double, pc),
            0x32 => self.array_load(Kind::Ref, pc),
            0x33 => self.array_load(Kind::Byte, pc),
            0x34 => self.array_load(Kind::Char, pc),
            0x35 => self.array_load(Kind::Short, pc),
            0x36..=0x3a => self.store_local(code[pc + 1] as u16),
            0x3b..=0x4e => self.store_local((op as u16 - 0x3b) % 4),
            0x4f => self.array_store(Kind::Int, pc),
            0x50 => self.array_store(Kind::Long, pc),
            0x51 => self.array_store(Kind::Float, pc),
            0x52 => self.array_store(Kind::Double, pc),
            0x53 => self.array_store(Kind::Ref, pc),
            0x54 => self.array_store(Kind::Byte, pc),
            0x55 => self.array_store(Kind::Char, pc),
            0x56 => self.array_store(Kind::Short, pc),
            0x57..=0x5f => self.stack_op(op),
            0x60 => self.binary(I, |s, x, y| s.b.ins().iadd(x, y)),
            0x61 => self.binary(J, |s, x, y| s.b.ins().iadd(x, y)),
            0x62 => self.binary(F, |s, x, y| s.b.ins().fadd(x, y)),
            0x63 => self.binary(D, |s, x, y| s.b.ins().fadd(x, y)),
            0x64 => self.binary(I, |s, x, y| s.b.ins().isub(x, y)),
            0x65 => self.binary(J, |s, x, y| s.b.ins().isub(x, y)),
            0x66 => self.binary(F, |s, x, y| s.b.ins().fsub(x, y)),
            0x67 => self.binary(D, |s, x, y| s.b.ins().fsub(x, y)),
            0x68 => self.binary(I, |s, x, y| s.b.ins().imul(x, y)),
            0x69 => self.binary(J, |s, x, y| s.b.ins().imul(x, y)),
            0x6a => self.binary(F, |s, x, y| s.b.ins().fmul(x, y)),
            0x6b => self.binary(D, |s, x, y| s.b.ins().fmul(x, y)),
            0x6c => self.divide(I, false, pc),
            0x6d => self.divide(J, false, pc),
            0x6e => self.binary(F, |s, x, y| s.b.ins().fdiv(x, y)),
            0x6f => self.binary(D, |s, x, y| s.b.ins().fdiv(x, y)),
            0x70 => self.divide(I, true, pc),
            0x71 => self.divide(J, true, pc),
            0x72 => self.binary(F, |s, x, y| s.helper(H::Fmodf, &[x, y]).unwrap()),
            0x73 => self.binary(D, |s, x, y| s.helper(H::Fmod, &[x, y]).unwrap()),
            0x74 => self.unary(I, |s, x| s.b.ins().ineg(x)),
            0x75 => self.unary(J, |s, x| s.b.ins().ineg(x)),
            0x76 => self.unary(F, |s, x| s.b.ins().fneg(x)),
            0x77 => self.unary(D, |s, x| s.b.ins().fneg(x)),
            0x78 => self.binary(I, |s, x, y| s.b.ins().ishl(x, y)),
            0x79 => self.binary(J, |s, x, y| s.b.ins().ishl(x, y)),
            0x7a => self.binary(I, |s, x, y| s.b.ins().sshr(x, y)),
            0x7b => self.binary(J, |s, x, y| s.b.ins().sshr(x, y)),
            0x7c => self.binary(I, |s, x, y| s.b.ins().ushr(x, y)),
            0x7d => self.binary(J, |s, x, y| s.b.ins().ushr(x, y)),
            0x7e => self.binary(I, |s, x, y| s.b.ins().band(x, y)),
            0x7f => self.binary(J, |s, x, y| s.b.ins().band(x, y)),
            0x80 => self.binary(I, |s, x, y| s.b.ins().bor(x, y)),
            0x81 => self.binary(J, |s, x, y| s.b.ins().bor(x, y)),
            0x82 => self.binary(I, |s, x, y| s.b.ins().bxor(x, y)),
            0x83 => self.binary(J, |s, x, y| s.b.ins().bxor(x, y)),
            0x84 => self.iinc(code[pc + 1] as u16, code[pc + 2] as i8 as i64),
            0x85 => self.unary(J, |s, x| s.b.ins().sextend(ty::I64, x)),
            0x86 => self.unary(F, |s, x| s.b.ins().fcvt_from_sint(ty::F32, x)),
            0x87 => self.unary(D, |s, x| s.b.ins().fcvt_from_sint(ty::F64, x)),
            0x88 => self.unary(I, |s, x| s.b.ins().ireduce(ty::I32, x)),
            0x89 => self.unary(F, |s, x| s.b.ins().fcvt_from_sint(ty::F32, x)),
            0x8a => self.unary(D, |s, x| s.b.ins().fcvt_from_sint(ty::F64, x)),
            0x8b | 0x8e => self.unary(I, |s, x| s.b.ins().fcvt_to_sint_sat(ty::I32, x)),
            0x8c | 0x8f => self.unary(J, |s, x| s.b.ins().fcvt_to_sint_sat(ty::I64, x)),
            0x8d => self.unary(D, |s, x| s.b.ins().fpromote(ty::F64, x)),
            0x90 => self.unary(F, |s, x| s.b.ins().fdemote(ty::F32, x)),
            0x91 => self.unary(I, |s, x| {
                let v = s.b.ins().ireduce(ty::I8, x);
                s.b.ins().sextend(ty::I32, v)
            }),
            0x92 => self.unary(I, |s, x| {
                let v = s.b.ins().ireduce(ty::I16, x);
                s.b.ins().uextend(ty::I32, v)
            }),
            0x93 => self.unary(I, |s, x| {
                let v = s.b.ins().ireduce(ty::I16, x);
                s.b.ins().sextend(ty::I32, v)
            }),
            0x94..=0x98 => return self.compare(op, pc, next).is_some(),
            0x99..=0x9e | 0xc6 | 0xc7 => {
                let to = to16(self);
                let x = self.pop();
                self.poll(pc, to);
                let cc = match op {
                    0xc6 => IntCC::Equal,
                    0xc7 => IntCC::NotEqual,
                    _ => int_cc(op - 0x99),
                };
                self.flush();
                let (a, b) = (self.target(to as u32), self.target(next as u32));
                match cc {
                    IntCC::NotEqual => self.b.ins().brif(x, a, &NO_ARGS, b, &NO_ARGS),
                    IntCC::Equal => self.b.ins().brif(x, b, &NO_ARGS, a, &NO_ARGS),
                    _ => {
                        let c = self.b.ins().icmp_imm_s(cc, x, 0);
                        self.b.ins().brif(c, a, &NO_ARGS, b, &NO_ARGS)
                    }
                };
                return true;
            }
            0x9f..=0xa6 => {
                let to = to16(self);
                let y = self.pop();
                let x = self.pop();
                self.poll(pc, to);
                let cc = int_cc((op - 0x9f) % 6);
                let c = self.b.ins().icmp(cc, x, y);
                self.branch(c, to, next);
                return true;
            }
            0xa7 | 0xc8 => {
                let to = if op == 0xa7 { to16(self) } else { (pc as i32 + i32_at(code, pc + 1)) as usize };
                self.poll(pc, to);
                self.goto(to);
                return true;
            }
            0xa8 | 0xc9 => {
                let to = if op == 0xa8 { to16(self) } else { (pc as i32 + i32_at(code, pc + 1)) as usize };
                let key = (self.body.ctx, next as u32);
                let ctx = match self.body.ctxs[1..].iter().position(|&c| c == key) {
                    Some(i) => i + 1,
                    None => {
                        self.body.ctxs.push(key);
                        self.body.ctxs.len() - 1
                    }
                };
                self.push(Ret, self.t);
                self.flush();
                let b = self.target_in(to as u32, ctx as u32);
                self.b.ins().jump(b, &NO_ARGS);
                return true;
            }
            0xa9 => {
                self.subroutine_return();
                return true;
            }
            0xaa => {
                let x = self.pop();
                let p = (pc + 4) & !3;
                let at = |i: usize| (pc as i32 + i32_at(code, i)) as u32;
                let lo = i32_at(code, p + 4);
                self.poll(pc, pc);
                self.flush();
                let x = if lo != 0 { self.b.ins().iadd_imm_s(x, -(lo as i64) as i32 as i64) } else { x };
                let default = self.target(at(p));
                let targets: Vec<Block> = (p + 12..next).step_by(4).map(|q| self.target(at(q))).collect();
                let pool = &mut self.b.func.dfg.value_lists;
                let default = ir::BlockCall::new(default, [], pool);
                let table: Vec<_> = targets.into_iter().map(|b| ir::BlockCall::new(b, [], pool)).collect();
                let jt = self.b.create_jump_table(ir::JumpTableData::new(default, &table));
                self.b.ins().br_table(x, jt);
                return true;
            }
            0xab => {
                let x = self.pop();
                let p = (pc + 4) & !3;
                let at = |i: usize| (pc as i32 + i32_at(code, i)) as u32;
                self.poll(pc, pc);
                self.flush();
                let default = self.target(at(p));
                let mut s = Switch::new();
                for q in (p + 8..next).step_by(8) {
                    let b = self.target(at(q + 4));
                    s.set_entry(i32_at(code, q) as u32 as u128, b);
                }
                s.emit(&mut self.b, x, default);
                return true;
            }
            0xac..=0xb0 => {
                let v = self.pop();
                self.method_return(Some(v));
                return true;
            }
            0xb1 => {
                self.method_return(None);
                return true;
            }
            0xb2..=0xb5 => self.get_put(op, u16_at(code, pc + 1), pc),
            0xb6..=0xb9 => self.invoke(op, u16_at(code, pc + 1), pc),
            0xba => self.invoke_dynamic(u16_at(code, pc + 1), pc),
            0xbb => {
                let cp = u16_at(code, pc + 1);
                match peek_class(self.body.k, cp) {
                    Some(k) if k.state == State::Initialized && k.flags.0 & 0x600 == 0 && k.object_bytes < 4096 => {
                        let v = self.new_object(k, pc);
                        self.push(L, v);
                    }
                    _ => {
                        let s = self.b.ins().iconst(ty::I32, site(self.body.k, cp, 0).0 as i64);
                        let v = self.helper(H::NewSite, &[s]).unwrap();
                        self.check_nonzero(v, pc);
                        self.nonnull.insert(v);
                        self.push_ref(v);
                    }
                }
            }
            0xbc => self.new_array(prim_array_class(Kind::from_atype(code[pc + 1])), pc),
            0xbd => {
                let cp = u16_at(code, pc + 1);
                match peek_class(self.body.k, cp) {
                    Some(k) => self.new_array(array_class_of(k), pc),
                    None => {
                        let k = self.site_value(site(self.body.k, cp, rt::ARRAY_OF), H::ClassOf, pc);
                        let len = self.pop();
                        let v = self.helper(H::NewArray, &[k, len]).unwrap();
                        self.check_nonzero(v, pc);
                        self.push_ref(v);
                    }
                }
            }
            0xbe => {
                let r = self.pop();
                self.null_check(r, pc);
                let v = self.field32(r, LENGTH as usize);
                self.push(I, v);
            }
            0xbf => {
                let r = self.pop();
                self.helper(H::Throw, &[r]);
                let out = self.landing(pc);
                self.b.ins().jump(out, &NO_ARGS);
                return true;
            }
            0xc0 => self.check_cast(u16_at(code, pc + 1), pc),
            0xc1 => self.instance_of(u16_at(code, pc + 1), pc),
            0xc2 | 0xc3 => {
                let r = self.pop();
                self.null_check(r, pc);
                self.helper(if op == 0xc2 { H::MonitorEnter } else { H::MonitorExit }, &[r]);
                self.check(pc);
            }
            0xc4 => {
                let i = u16_at(code, pc + 2);
                match code[pc + 1] {
                    o @ 0x15..=0x19 => self.load_local(i, LOCAL_TYPES[o as usize - 0x15]),
                    0x36..=0x3a => self.store_local(i),
                    0x84 => self.iinc(i, i16_at(code, pc + 4) as i64),
                    _ => {
                        self.subroutine_return();
                        return true;
                    }
                }
            }
            0xc5 => {
                let cp = u16_at(code, pc + 1);
                let n = code[pc + 3] as usize;
                let k = match peek_class(self.body.k, cp) {
                    Some(k) => self.b.ins().iconst(ty::I32, k.0 as i64),
                    None => self.site_value(site(self.body.k, cp, 0), H::ClassOf, pc),
                };
                let slot = self.b.create_sized_stack_slot(ir::StackSlotData::new(ir::StackSlotKind::ExplicitSlot, 4 * n as u32, 2));
                for i in (0..n).rev() {
                    let v = self.pop();
                    self.b.ins().stack_store(ty::I64, v, slot, 4 * i as i32);
                }
                let p = self.b.ins().stack_addr(ty::I64, slot, 0);
                let nv = self.b.ins().iconst(ty::I32, n as i64);
                let v = self.helper(H::MultiNewArray, &[k, nv, p]).unwrap();
                self.check_nonzero(v, pc);
                self.push_ref(v);
            }
            _ => {
                let m = self.b.ins().iconst(ty::I32, self.body.m.0 as i64);
                self.helper(H::VerifyError, &[m]);
                let out = self.landing(pc);
                self.b.ins().jump(out, &NO_ARGS);
                return true;
            }
        }
        false
    }

    fn subroutine_return(&mut self) {
        let (outer, ret) = self.body.ctxs[self.body.ctx as usize];
        self.flush();
        let b = self.target_in(ret, outer);
        self.b.ins().jump(b, &NO_ARGS);
    }
    fn iinc(&mut self, i: u16, by: i64) {
        let v = self.local(i, Ty::I);
        let v = self.b.ins().iadd_imm_s(v, by);
        self.set_local(i, Ty::I, v);
    }

    /// pop, dup and swap variants. Long and double count as two entries in
    /// the instructions' definitions, but are one here.
    fn stack_op(&mut self, op: u8) {
        let s = &mut self.body.stack;
        let n = s.len();
        let wide = |s: &Vec<(Value, Ty)>, i: usize| s[s.len() - i].1.wide();
        match op {
            0x57 => {
                s.pop();
            }
            0x58 => {
                if !s.pop().unwrap().1.wide() {
                    s.pop();
                }
            }
            0x59 => s.push(s[n - 1]),
            0x5a => s.insert(n - 2, s[n - 1]),
            0x5b => {
                let at = if wide(s, 2) { n - 2 } else { n - 3 };
                s.insert(at, s[n - 1]);
            }
            0x5c => {
                if wide(s, 1) {
                    s.push(s[n - 1]);
                } else {
                    s.extend_from_within(n - 2..);
                }
            }
            0x5d => {
                if wide(s, 1) {
                    s.insert(n - 2, s[n - 1]);
                } else {
                    let (a, b) = (s[n - 2], s[n - 1]);
                    s.splice(n - 3..n - 3, [a, b]);
                }
            }
            0x5e => {
                if wide(s, 1) {
                    let at = if wide(s, 2) { n - 2 } else { n - 3 };
                    s.insert(at, s[n - 1]);
                } else {
                    let (a, b) = (s[n - 2], s[n - 1]);
                    let at = if wide(s, 3) { n - 3 } else { n - 4 };
                    s.splice(at..at, [a, b]);
                }
            }
            _ => s.swap(n - 1, n - 2),
        }
    }
}

const LOCAL_TYPES: [Ty; 5] = [Ty::I, Ty::J, Ty::F, Ty::D, Ty::L];

/// Conditions in the order of if<cond> opcodes.
fn int_cc(i: u8) -> IntCC {
    [
        IntCC::Equal,
        IntCC::NotEqual,
        IntCC::SignedLessThan,
        IntCC::SignedGreaterThanOrEqual,
        IntCC::SignedGreaterThan,
        IntCC::SignedLessThanOrEqual,
    ][i as usize]
}

