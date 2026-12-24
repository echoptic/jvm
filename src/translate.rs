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
use crate::inline::{self, Builtin, Guard};
use crate::interp::{DISPATCHES, Dispatch};
use crate::jit::{self, MEM, Ty, arg_types, call_helper, finalize, java_sig, loc, zero_return};
use crate::natives::STATIC_OFFSET;
use crate::outline::{Flow, Outline};
use crate::rt::{self, H, HEADER_KLASS, S, site};
use crate::spill::Refs;
use crate::stack::{PC_IN_THREAD, Scope, position};
use crate::types::*;
use crate::vm::*;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{self, Block, BlockArg, InstBuilder, MemFlagsData, Value, types as ty};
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

/// What a call runs.
#[derive(Clone, Copy)]
enum Target {
    Known(M),
    /// The Method at this address.
    Method(Value),
    /// This code.
    Code(Value),
}

/// Something that stays true of a value, or of two.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Fact {
    NotNull(Value),
    /// The second is an index of the first, an array.
    Within(Value, Value),
    /// It is null or of this class.
    Is(Value, K),
}
type Facts = FxHashSet<Fact>;
/// More than this are not worth passing on between blocks.
const MAX_FACTS: usize = 64;

struct BlockInfo {
    block: Block,
    /// For the start of a loop, the block that everything goes to that does
    /// not come from inside it.
    entrance: Option<Block>,
    stack: Option<Vec<Ty>>,
    /// The jumps so far, and what is known at all of them.
    ways: u16,
    known: Option<Facts>,
    sealed: bool,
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
    flow: Flow,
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
    /// Known in all of it.
    known: Facts,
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
            flow: Flow::default(),
            blocks: FxHashMap::default(),
            work: BTreeSet::new(),
            ctxs: vec![(0, 0)],
            ctx: 0,
            locals: FxHashMap::default(),
            stack_vars: FxHashMap::default(),
            stack: vec![],
            values: None,
            this: None,
            known: Facts::default(),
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
    refs: &'a mut Refs,
    body: Body,
    /// The bodies around `body`, the compiled method first.
    outer: Vec<Body>,
    scopes: Vec<Scope>,
    /// Bytecodes of all inlined methods so far.
    inlined: usize,
    /// Known here.
    known: Facts,
    consts: FxHashMap<Value, i64>,
    /// The results of instanceof: of what, and which class.
    tests: FxHashMap<Value, (Value, K)>,
    traps: FxHashMap<(Trap, Block), Block>,
    exit: Option<Block>,
    /// The monitor of a synchronized method.
    lock: Option<Variable>,
    /// The method that all of this code is.
    itself: Option<M>,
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
pub fn translate<'a>(b: FunctionBuilder<'a>, refs: &'a mut Refs, m: M, args: &[Ty], from: Option<Takeover>) -> Vec<Scope> {
    let shape = Outline::of(m);
    let mut tr = Tr {
        b,
        refs,
        body: Body::new(m, shape.leaders),
        outer: vec![],
        scopes: vec![],
        inlined: 0,
        known: Facts::default(),
        consts: FxHashMap::default(),
        tests: FxHashMap::default(),
        traps: FxHashMap::default(),
        exit: None,
        lock: None,
        itself: from.is_none().then_some(m),
    };
    tr.run(args, from, shape.this_written, shape.calls);
    tr.b.seal_all_blocks();
    finalize(tr.b);
    tr.scopes
}

const NO_ARGS: [BlockArg; 0] = [];

impl Tr<'_> {
    fn run(&mut self, args: &[Ty], from: Option<Takeover>, this_written: bool, has_calls: bool) {
        let m = self.body.m;
        let entry = self.b.create_block();
        self.b.append_block_params_for_function_params(entry);
        self.enter(entry);
        self.at(0);
        let params = self.b.block_params(entry).to_vec();
        if let Some((_, state)) = &from {
            // The only parameter is the frame's address.
            self.take_over(params[0], &state.0, this_written);
        }
        let mut index = 0;
        for (i, (&v, &a)) in params.iter().zip(args).enumerate() {
            if a == Ty::L {
                self.refs.values.push(v);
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
            self.enter(over);
            self.helper(H::StackOverflow, &[]);
            zero_return(&mut self.b, m.ret);
            self.enter(ok);
        }
        // The interpreter unlocks what it has locked.
        if m.flags.is_synchronized() && from.is_none() {
            let obj = if m.is_static() {
                match rt::mirror_cell(self.body.k) {
                    Ok(cell) => {
                        let a = self.b.ins().iconst(ty::I64, cell as i64);
                        self.b.ins().uload32(jit::java(), a, 0)
                    }
                    Err(_) => unreachable!("mirror of a running class"),
                }
            } else {
                params[0]
            };
            self.refs.values.push(obj);
            let v = self.b.declare_var(Ty::L.ir());
            self.b.def_var(v, obj);
            self.helper(H::MonitorEnter, &[obj]);
            let exc = self.thread_load(ty::I32, offset_of!(Thread, exception));
            let (bad, ok) = (self.cold_block(), self.b.create_block());
            self.b.ins().brif(exc, bad, &NO_ARGS, ok, &NO_ARGS);
            self.enter(bad);
            zero_return(&mut self.b, m.ret);
            self.enter(ok);
            self.lock = Some(v);
        }
        let start = from.map_or(0, |f| f.0);
        self.body.flow = Flow::of(m, &self.body.leaders, start);
        self.goto(start);
        self.blocks();
        for ((kind, out), b) in std::mem::take(&mut self.traps) {
            self.trap_body(kind, out, b);
        }
        if let Some(e) = self.exit {
            self.enter(e);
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
            let v = if t == Ty::L { self.b.ins().uload32(MEM, frame, 8 * i as i32) } else { self.b.ins().load(t.ir(), MEM, frame, 8 * i as i32) };
            if t == Ty::L {
                self.refs.values.push(v);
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
    /// The code that follows is that of `b`, and all jumps to it exist. Then
    /// a variable that did not change on the way is still the same value.
    fn enter(&mut self, b: Block) {
        self.b.seal_block(b);
        self.b.switch_to_block(b);
    }
    fn cold_block(&mut self) -> Block {
        let b = self.b.create_block();
        self.b.set_cold_block(b);
        b
    }
    fn helper(&mut self, h: H, args: &[Value]) -> Option<Value> {
        let c = call_helper(&mut self.b, h, args);
        if matches!(h, H::Remember | H::InstanceOf | H::Fmod | H::Fmodf | H::StringEquals | H::IdentityHash) {
            self.refs.leaves.push(c);
        }
        self.b.inst_results(c).first().copied()
    }
    /// The current thread. Compiled code has it in a register of its own,
    /// so there is no need to keep it in another one.
    fn thread(&mut self) -> Value {
        self.b.ins().get_pinned_reg(ty::I64)
    }
    fn thread_load(&mut self, t: ir::Type, off: usize) -> Value {
        let a = self.thread();
        self.b.ins().load(t, jit::vm_data(), a, off as i32)
    }
    /// An address in the thread's data.
    fn thread_address(&mut self, off: usize) -> Value {
        let a = self.thread();
        self.b.ins().uload32(jit::vm_data(), a, off as i32)
    }
    fn iconst(&mut self, v: i64) -> Value {
        let x = self.b.ins().iconst(ty::I32, v);
        self.consts.insert(x, v as i32 as i64);
        x
    }
    fn lconst(&mut self, v: i64) -> Value {
        let x = self.b.ins().iconst(ty::I64, v);
        self.consts.insert(x, v);
        x
    }
    /// The address of an object or of metadata.
    fn address(&mut self, a: u32) -> Value {
        self.b.ins().iconst(ty::I64, a as i64)
    }
    /// The address at `off` in an object or metadata at `r`, which never
    /// changes.
    fn fixed(&mut self, r: Value, off: usize) -> Value {
        self.b.ins().uload32(jit::fixed(), r, off as i32)
    }
    fn length(&mut self, arr: Value) -> Value {
        self.b.ins().load(ty::I32, jit::fixed(), arr, LENGTH as i32)
    }
    fn klass_of(&mut self, r: Value) -> Value {
        let h = self.fixed(r, 0);
        self.b.ins().band_imm_s(h, HEADER_KLASS)
    }

    fn var(map: &mut FxHashMap<(u16, Ty), Variable>, b: &mut FunctionBuilder, i: u16, t: Ty) -> Variable {
        *map.entry((i, t)).or_insert_with(|| {
            b.declare_var(t.ir())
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
        self.refs.values.push(v);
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
        let entrance = self.body.flow.loop_at(pc).map(|_| self.b.create_block());
        self.body.blocks.insert((pc, ctx), BlockInfo { block, entrance, stack: None, ways: 0, known: None, sealed: false, done: false });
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
        i.ways += 1;
        if i.done {
            return block;
        }
        if self.body.flow.ways(pc) != 0 {
            match &mut i.known {
                Some(k) => k.retain(|f| self.known.contains(f)),
                None => i.known = Some(self.known.clone()),
            }
        }
        i.entrance.unwrap_or(block)
    }
    /// The same, where `fact` is known too.
    fn target_if(&mut self, pc: u32, fact: &[Fact]) -> Block {
        let new: Vec<Fact> = fact.iter().copied().filter(|&f| self.known.insert(f)).collect();
        let b = self.target(pc);
        for f in new {
            self.known.remove(&f);
        }
        b
    }
    /// Notes `f`. Was it new?
    fn learn(&mut self, f: Fact) -> bool {
        if self.known.len() >= MAX_FACTS {
            return !self.known.contains(&f);
        }
        self.known.insert(f)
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
        self.enter(stop);
        self.helper(H::Safepoint, &[]);
        self.b.ins().jump(go, &NO_ARGS);
        self.enter(go);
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
        let exc = self.thread_address(offset_of!(Thread, exception));
        self.refs.values.push(exc);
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
            self.enter(hit);
            let zero = self.b.ins().iconst(ty::I32, 0);
            let t = self.thread();
            self.b.ins().store(jit::vm_data(), zero, t, offset_of!(Thread, exception) as i32);
            let target = self.target(h);
            self.b.ins().jump(target, &NO_ARGS);
            self.enter(next);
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
        self.enter(ok);
    }
    /// A helper that reports a throw by returning 0.
    fn check_nonzero(&mut self, v: Value, pc: usize) {
        let out = self.landing(pc);
        let ok = self.b.create_block();
        self.b.ins().brif(v, ok, &NO_ARGS, out, &NO_ARGS);
        self.enter(ok);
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
    /// Throws `kind` at `pc` if `c` is zero. What that takes is out of the
    /// usual path's way.
    fn require(&mut self, c: Value, kind: Trap, pc: usize, index: Option<Value>) {
        let out = self.trap(kind, pc);
        let (ok, fail) = (self.b.create_block(), self.cold_block());
        self.b.ins().brif(c, ok, &NO_ARGS, fail, &NO_ARGS);
        self.enter(fail);
        let p = self.position(pc);
        let p = self.b.ins().iconst(ty::I32, p as i64);
        let args: Vec<_> = std::iter::once(p).chain(index).map(BlockArg::Value).collect();
        self.b.ins().jump(out, &args);
        self.enter(ok);
    }
    fn trap_body(&mut self, kind: Trap, out: Block, b: Block) {
        self.enter(b);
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
        if Some(r) == self.body.this || !self.learn(Fact::NotNull(r)) {
            return;
        }
        self.require(r, Trap::Npe, pc, None);
    }

    // --------------------------------------------------------- heap access

    fn load_field(&mut self, kind: Kind, base: Value, off: i32, mem: MemFlagsData) -> Value {
        let i = self.b.ins();
        match kind {
            Kind::Boolean => i.uload8(ty::I32, mem, base, off),
            Kind::Byte => i.sload8(ty::I32, mem, base, off),
            Kind::Char => i.uload16(ty::I32, mem, base, off),
            Kind::Short => i.sload16(ty::I32, mem, base, off),
            Kind::Ref => i.uload32(mem, base, off),
            _ => i.load(Ty::of(kind).ir(), mem, base, off),
        }
    }
    fn store_field(&mut self, kind: Kind, v: Value, base: Value, off: i32, mem: MemFlagsData) {
        let v = if kind == Kind::Boolean { self.b.ins().band_imm_s(v, 1) } else { v };
        let i = self.b.ins();
        match kind {
            Kind::Boolean | Kind::Byte => i.istore8(mem, v, base, off),
            Kind::Char | Kind::Short => i.istore16(mem, v, base, off),
            Kind::Ref => i.istore32(mem, v, base, off),
            _ => i.store(mem, v, base, off),
        };
    }
    /// After storing reference `v` in `obj`.
    fn barrier(&mut self, obj: Value, v: Value) {
        if self.consts.contains_key(&v) {
            return; // null
        }
        let young = self.thread_address(offset_of!(Thread, young_start));
        let old = self.b.ins().icmp(IntCC::UnsignedLessThan, obj, young);
        let (maybe, slow, done) = (self.cold_block(), self.cold_block(), self.b.create_block());
        self.b.ins().brif(old, maybe, &NO_ARGS, done, &NO_ARGS);
        self.enter(maybe);
        let c = self.b.ins().icmp(IntCC::UnsignedGreaterThanOrEqual, v, young);
        self.b.ins().brif(c, slow, &NO_ARGS, done, &NO_ARGS);
        self.enter(slow);
        self.helper(H::Remember, &[obj]);
        self.b.ins().jump(done, &NO_ARGS);
        self.enter(done);
    }
    /// Checks and computes the address of an element (without `DATA`).
    fn element(&mut self, arr: Value, i: Value, size: u32, pc: usize) -> Value {
        self.null_check(arr, pc);
        if self.learn(Fact::Within(arr, i)) {
            let len = self.length(arr);
            let c = self.b.ins().icmp(IntCC::UnsignedLessThan, i, len);
            self.require(c, Trap::Index, pc, Some(i));
        }
        let i = self.b.ins().uextend(ty::I64, i);
        let i = if size > 1 { self.b.ins().ishl_imm_u(i, size.trailing_zeros() as i64) } else { i };
        self.b.ins().iadd(arr, i)
    }
    fn array_load(&mut self, kind: Kind, pc: usize) {
        let i = self.pop();
        let arr = self.pop();
        let a = self.element(arr, i, kind.bytes(), pc);
        let v = self.load_field(kind, a, DATA as i32, jit::elements());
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
            self.enter(test);
            let ak = self.klass_of(arr);
            let comp = self.fixed(ak, offset_of!(Klass, component));
            let vk = self.klass_of(v);
            let same = self.b.ins().icmp(IntCC::Equal, comp, vk);
            let obj = self.b.ins().icmp_imm_s(IntCC::Equal, comp, vm().wk.object.unwrap().0 as i32 as i64);
            let good = self.b.ins().bor(same, obj);
            self.b.ins().brif(good, ok, &NO_ARGS, slow, &NO_ARGS);
            self.enter(slow);
            self.helper(H::StoreCheck, &[arr, v]);
            self.check(pc);
            self.b.ins().jump(ok, &NO_ARGS);
            self.enter(ok);
            // A collection may have moved the array during the call.
            let i = self.b.ins().uextend(ty::I64, i);
            let i = self.b.ins().ishl_imm_u(i, 2);
            let a = self.b.ins().iadd(arr, i);
            self.store_field(kind, v, a, DATA as i32, jit::elements());
            self.barrier(arr, v);
            return;
        }
        // Booleans and bytes share bastore: no masking.
        let kind = if kind == Kind::Boolean { Kind::Byte } else { kind };
        self.store_field(kind, v, a, DATA as i32, jit::elements());
    }

    /// The value a site's cell holds once resolved, else the helper's.
    fn site_value(&mut self, s: S, h: H, pc: usize) -> Value {
        let a = self.b.ins().iconst(ty::I64, s.0 as i64);
        let v = self.b.ins().uload32(jit::vm_data(), a, 0);
        let (slow, ok) = (self.cold_block(), self.b.create_block());
        let r = self.b.append_block_param(ok, ty::I64);
        self.b.ins().brif(v, ok, &[BlockArg::Value(v)], slow, &NO_ARGS);
        self.enter(slow);
        let x = self.helper(h, &[a]).unwrap();
        let out = self.landing(pc);
        self.b.ins().brif(x, ok, &[BlockArg::Value(x)], out, &NO_ARGS);
        self.enter(ok);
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
        if let Some(f) = f.filter(|f| is_get && is_static && f.flags.is_final() && kind != Kind::Ref && f.klass.state == State::Initialized) {
            // It has its value by now, for good.
            let v = f.value();
            let v = match kind {
                Kind::Long => self.lconst(v as i64),
                Kind::Float => self.b.ins().f32const(ir::immediates::Ieee32::with_bits(v as u32)),
                Kind::Double => self.b.ins().f64const(ir::immediates::Ieee64::with_bits(v)),
                _ => self.iconst(v as i32 as i64),
            };
            self.push(Ty::of(kind), v);
            return;
        }
        let val = if is_get { None } else { Some(self.pop()) };
        let (obj, base, off);
        if is_static {
            obj = None;
            off = 0;
            base = match f {
                Some(f) if f.klass.state == State::Initialized => self.b.ins().iconst(ty::I64, f.offset as i64),
                _ => self.site_value(site(k, cp, rt::STATIC), H::StaticAddr, pc),
            };
        } else {
            let o = self.pop();
            obj = Some(o);
            match f {
                Some(f) => {
                    self.null_check(o, pc);
                    base = o;
                    off = f.offset as i32;
                }
                None => {
                    // Resolution errors come before the null check.
                    let d = self.site_value(site(k, cp, 0), H::FieldOffset, pc);
                    self.null_check(o, pc);
                    base = self.b.ins().iadd(o, d);
                    off = 0;
                }
            }
        }
        match val {
            None => {
                let v = self.load_field(kind, base, off, jit::java());
                if kind == Kind::Ref { self.push_ref(v) } else { self.push(Ty::of(kind), v) }
            }
            Some(v) => {
                self.store_field(kind, v, base, off, jit::java());
                if let (Kind::Ref, Some(o)) = (kind, obj) {
                    self.barrier(o, v);
                }
            }
        }
    }

    /// Allocates `size` bytes for an object of class `k` inline, or calls
    /// `slow`, whose result is the object.
    fn allocate(&mut self, k: Value, size: Value, pc: usize, pre: Option<Value>, slow: impl FnOnce(&mut Self) -> Value) -> Value {
        let top = self.thread_address(offset_of!(Thread, top));
        let limit = self.thread_address(offset_of!(Thread, limit));
        let room = self.b.ins().isub(limit, top);
        let mut fits = self.b.ins().icmp(IntCC::UnsignedLessThanOrEqual, size, room);
        if let Some(p) = pre {
            fits = self.b.ins().band(fits, p);
        }
        let (fast, slow_b, done) = (self.b.create_block(), self.cold_block(), self.b.create_block());
        let r = self.b.append_block_param(done, ty::I64);
        self.b.ins().brif(fits, fast, &NO_ARGS, slow_b, &NO_ARGS);
        self.enter(slow_b);
        let x = slow(self);
        let out = self.landing(pc);
        self.b.ins().brif(x, done, &[BlockArg::Value(x)], out, &NO_ARGS);
        self.enter(fast);
        let new_top = self.b.ins().iadd(top, size);
        let t = self.thread();
        self.b.ins().istore32(jit::vm_data(), new_top, t, offset_of!(Thread, top) as i32);
        self.b.ins().istore32(jit::fixed().with_readonly(false), k, top, 0);
        self.b.ins().jump(done, &[BlockArg::Value(top)]);
        self.enter(done);
        self.refs.values.push(r);
        self.learn(Fact::NotNull(r));
        r
    }
    fn new_object(&mut self, k: K, pc: usize) -> Value {
        let kv = self.address(k.0);
        let size = self.b.ins().iconst(ty::I64, k.object_bytes as i64);
        self.allocate(kv, size, pc, None, |s| s.helper(H::New, &[kv]).unwrap())
    }
    fn new_array(&mut self, k: K, pc: usize) {
        let len = self.pop();
        let kv = self.address(k.0);
        let slow = |s: &mut Self| s.helper(H::NewArray, &[kv, len]).unwrap();
        // Small arrays inline; the length also rules out negative ones.
        let c = self.consts.get(&len).copied();
        let r = match c {
            Some(n) if (0..=1024).contains(&n) => {
                let size = self.b.ins().iconst(ty::I64, array_bytes(k, n as i32) as i64);
                self.allocate(kv, size, pc, None, slow)
            }
            Some(_) => {
                let r = slow(self);
                self.check_nonzero(r, pc);
                self.refs.values.push(r);
                self.push(Ty::L, r);
                return;
            }
            None => {
                let small = self.b.ins().icmp_imm_u(IntCC::UnsignedLessThanOrEqual, len, 4096);
                let sh = k.elem.bytes().trailing_zeros() as i64;
                let bytes = self.b.ins().uextend(ty::I64, len);
                let bytes = if sh > 0 { self.b.ins().ishl_imm_u(bytes, sh) } else { bytes };
                let bytes = self.b.ins().iadd_imm_s(bytes, 11);
                let bytes = self.b.ins().band_imm_s(bytes, !3);
                self.allocate(kv, bytes, pc, Some(small), slow)
            }
        };
        // The slow path has stored the same length already.
        self.b.ins().store(jit::fixed().with_readonly(false), len, r, LENGTH as i32);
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
            let last = self.b.ins().uload32(jit::vm_data(), rk, offset_of!(Klass, last_cast) as i32);
            let hit = self.b.ins().icmp_imm_s(IntCC::Equal, last, kv);
            self.b.ins().bor(same, hit)
        } else if k.flags.is_final() {
            self.b.ins().icmp_imm_s(IntCC::Equal, rk, kv)
        } else {
            let d = self.fixed(rk, offset_of!(Klass, display) + 4 * k.depth as usize);
            self.b.ins().icmp_imm_s(IntCC::Equal, d, kv)
        };
        self.b.ins().brif(c, yes, yes_args, slow, &NO_ARGS);
    }
    fn check_cast(&mut self, cp: u16, pc: usize) {
        let r = self.body.stack.last().unwrap().0;
        if self.consts.contains_key(&r) {
            return;
        }
        let class = peek_class(self.body.k, cp);
        if class.is_some_and(|k| !self.learn(Fact::Is(r, k))) {
            return;
        }
        let ok = self.b.create_block();
        if !self.known.contains(&Fact::NotNull(r)) {
            let test = self.b.create_block();
            self.b.ins().brif(r, test, &NO_ARGS, ok, &NO_ARGS);
            self.enter(test);
        }
        match class {
            Some(k) => {
                let slow = self.cold_block();
                self.type_test(r, k, ok, slow, &NO_ARGS);
                self.enter(slow);
                let kv = self.address(k.0);
                self.helper(H::CheckCast, &[r, kv]);
            }
            None => {
                let kv = self.site_value(site(self.body.k, cp, 0), H::ClassOf, pc);
                self.helper(H::CheckCast, &[r, kv]);
            }
        }
        self.check(pc);
        self.b.ins().jump(ok, &NO_ARGS);
        self.enter(ok);
    }
    fn instance_of(&mut self, cp: u16, pc: usize) {
        let r = self.pop();
        let (test, done) = (self.b.create_block(), self.b.create_block());
        let res = self.b.append_block_param(done, ty::I32);
        let zero = self.b.ins().iconst(ty::I32, 0);
        self.b.ins().brif(r, test, &NO_ARGS, done, &[BlockArg::Value(zero)]);
        self.enter(test);
        let class = peek_class(self.body.k, cp);
        match class {
            Some(k) => {
                let one = self.b.ins().iconst(ty::I32, 1);
                if k.shape == Shape::Array || k.is_interface() || k.depth as usize >= DISPLAY {
                    let slow = self.b.create_block();
                    self.type_test(r, k, done, slow, &[BlockArg::Value(one)]);
                    self.enter(slow);
                    let kv = self.address(k.0);
                    let v = self.helper(H::InstanceOf, &[r, kv]).unwrap();
                    self.b.ins().jump(done, &[BlockArg::Value(v)]);
                } else {
                    let no = self.b.create_block();
                    self.type_test(r, k, done, no, &[BlockArg::Value(one)]);
                    self.enter(no);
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
        self.enter(done);
        self.push(Ty::I, res);
        if let Some(k) = class {
            self.tests.insert(res, (r, k));
        }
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
        if m.is_some_and(|m| self.shortcut(op, cp, m, &args, pc)) {
            return;
        }
        if op != 0xb8 && m.is_some() {
            self.null_check(args[0], pc);
        }
        let target = match (op, m) {
            (0xb8, Some(m)) if m.klass.state == State::Initialized => Target::Known(m),
            (0xb8, _) => {
                let v = self.site_value(site(k, cp, 0), H::InvokeStatic, pc);
                Target::Method(v)
            }
            (0xb7, Some(m)) => Target::Known(rt::special_target(k, m)),
            (0xb7, None) => {
                let v = self.site_value(site(k, cp, rt::SPECIAL), H::InvokeStatic, pc);
                self.null_check(args[0], pc);
                Target::Method(v)
            }
            (0xb6, Some(m)) if inline::is_final(m) => Target::Known(m),
            (0xb6, Some(m)) if m.vtable_index != NO_VTABLE => self.vtable_entry(args[0], m.vtable_index),
            _ => {
                self.null_check(args[0], pc);
                self.dispatch(cp, args[0], pc)
            }
        };
        self.call(target, &types, ret, &args, pc);
    }
    fn vtable_slot(&mut self, recv: Value, i: u16) -> Value {
        let rk = self.klass_of(recv);
        self.fixed(rk, VTABLE + 4 * i as usize)
    }
    fn vtable_entry(&mut self, recv: Value, i: u16) -> Target {
        let m = self.vtable_slot(recv, i);
        Target::Method(m)
    }
    /// The code of the Method at address `m`.
    fn entry(&mut self, m: Value) -> Value {
        self.b.ins().load(ty::I64, jit::vm_data(), m, offset_of!(Method, entry) as i32)
    }
    /// See `inline::Notes`.
    fn note(&mut self, a: u32) -> Value {
        let a = self.b.ins().iconst(ty::I64, a as i64);
        self.b.ins().uload8(ty::I32, jit::vm_data(), a, 0)
    }
    /// The method that a call of `cp` runs on `recv`, by the call's inline
    /// cache, or by the VM's for calls with many kinds of receivers.
    fn dispatch(&mut self, cp: u16, recv: Value, pc: usize) -> Target {
        let s = site(self.body.k, cp, 0);
        let rk = self.klass_of(recv);
        let a = self.b.ins().iconst(ty::I64, s.0 as i64);
        let cached = self.b.ins().uload32(jit::vm_data(), a, offset_of!(rt::Site, a) as i32);
        let hit = self.b.ins().icmp(IntCC::Equal, cached, rk);
        let (fast, slow, ok) = (self.b.create_block(), self.cold_block(), self.b.create_block());
        let r = self.b.append_block_param(ok, ty::I64);
        let miss = self.b.create_block();
        self.b.ins().brif(hit, fast, &NO_ARGS, miss, &NO_ARGS);
        self.enter(miss);
        match peek_method(self.body.k, cp) {
            None => {
                self.b.ins().jump(slow, &NO_ARGS);
            }
            Some(m) => {
                // As in `interp::dispatch`.
                let i = self.b.ins().bxor_imm_u(rk, m.0 as i64);
                let i = self.b.ins().ushr_imm_u(i, 3);
                let i = self.b.ins().band_imm_u(i, DISPATCHES as i64 - 1);
                let i = self.b.ins().imul_imm_s(i, size_of::<Dispatch>() as i64);
                let d = self.b.ins().iconst(ty::I64, vm().dispatches.as_ptr() as i64);
                let d = self.b.ins().iadd(d, i);
                let dk = self.b.ins().uload32(jit::vm_data(), d, offset_of!(Dispatch, k) as i32);
                let dm = self.b.ins().uload32(jit::vm_data(), d, offset_of!(Dispatch, m) as i32);
                let x = self.b.ins().uload32(jit::vm_data(), d, offset_of!(Dispatch, target) as i32);
                let dk = self.b.ins().bxor(dk, rk);
                let dm = self.b.ins().bxor_imm_u(dm, m.0 as i64);
                let differs = self.b.ins().bor(dk, dm);
                let found = self.b.create_block();
                self.b.ins().brif(differs, slow, &NO_ARGS, found, &NO_ARGS);
                self.enter(found);
                let x = self.entry(x);
                self.b.ins().jump(ok, &[BlockArg::Value(x)]);
            }
        }
        self.enter(slow);
        let x = self.helper(H::InvokeVirtual, &[a, recv]).unwrap();
        self.check_nonzero(x, pc);
        let x = self.entry(x);
        self.b.ins().jump(ok, &[BlockArg::Value(x)]);
        self.enter(fast);
        let x = self.b.ins().load(ty::I64, jit::vm_data(), a, offset_of!(rt::Site, code) as i32);
        self.b.ins().jump(ok, &[BlockArg::Value(x)]);
        self.enter(ok);
        Target::Code(r)
    }
    /// Calls `target` and pushes the result.
    fn call(&mut self, target: Target, types: &[Ty], ret: Kind, args: &[Value], pc: usize) {
        if let Some(r) = self.call_only(target, types, ret, args, pc) {
            if ret == Kind::Ref { self.push_ref(r) } else { self.push(Ty::of(ret), r) }
        }
    }
    /// Calls `target`, and goes on only if it does not throw.
    fn call_only(&mut self, target: Target, types: &[Ty], ret: Kind, args: &[Value], pc: usize) -> Option<Value> {
        let sig = self.b.import_signature(java_sig(types, ret));
        let code = match target {
            Target::Known(m) if jit::DIRECT => {
                let index = if self.itself == Some(m) { jit::ITSELF } else { arena::code_offset(m.entry) };
                let name = ir::UserExternalName { namespace: 0, index };
                let name = ir::ExternalName::user(self.b.func.declare_imported_user_function(name));
                let f = self.b.import_function(ir::ExtFuncData { name, signature: sig, colocated: true, patchable: false });
                let c = self.b.ins().call(f, args);
                self.check(pc);
                return self.b.inst_results(c).first().copied();
            }
            Target::Known(m) => {
                let m = self.b.ins().iconst(ty::I64, m.0 as i64);
                self.entry(m)
            }
            Target::Method(m) => self.entry(m),
            Target::Code(c) => c,
        };
        let c = self.b.ins().call_indirect(sig, code, args);
        self.check(pc);
        self.b.inst_results(c).first().copied()
    }

    /// Puts the callee's code in place of a call of `m`, or calls it without
    /// looking for it, if it is known what usually runs.
    fn shortcut(&mut self, op: u8, cp: u16, m: M, args: &[Value], pc: usize) -> bool {
        let at = &self.body.code[pc] as *const u8;
        let Some((m, guard)) = inline::target(op, m, self.body.k, at) else { return false };
        let depth = self.outer.len() + 1;
        let recursive = m == self.body.m || self.outer.iter().any(|b| b.m == m);
        let builtin = inline::builtin(m);
        let inline = builtin.is_some() || !recursive && self.scopes.len() + 1 < MAX_SCOPES && inline::is_worth(m, depth, self.inlined);
        if !inline && matches!(guard, Guard::Nothing) {
            return false;
        }
        if op != 0xb8 {
            self.null_check(args[0], pc);
        }
        if inline {
            let stats = &mut vm().jit.stats;
            stats.inlined += 1;
            stats.guarded += !matches!(guard, Guard::Nothing) as usize;
            if builtin.is_none() {
                self.inlined += m.code.len();
            }
        }
        let r = match guard {
            Guard::Nothing => self.instead(builtin, m, args, pc),
            _ if inline => self.guarded(guard, m, cp, args, pc, |s| s.instead(builtin, m, args, pc)),
            _ => self.guarded(guard, m, cp, args, pc, |s| s.call_only(Target::Known(m), &arg_types(m), m.ret, args, pc)),
        };
        if let Some(r) = r {
            if m.ret == Kind::Ref { self.push_ref(r) } else { self.push(Ty::of(m.ret), r) }
        }
        true
    }
    /// Does `usual` if `guard` holds, so that the call runs `m`, and makes
    /// the call otherwise.
    fn guarded(&mut self, guard: Guard, m: M, cp: u16, args: &[Value], pc: usize, usual: impl FnOnce(&mut Self) -> Option<Value>) -> Option<Value> {
        let (fast, slow, done) = (self.b.create_block(), self.cold_block(), self.b.create_block());
        let r = (m.ret != Kind::Void).then(|| self.b.append_block_param(done, Ty::of(m.ret).ir()));
        let target = match guard {
            Guard::Nothing => unreachable!("nothing to test"),
            Guard::Note(a) => {
                let overridden = self.note(a);
                self.b.ins().brif(overridden, slow, &NO_ARGS, fast, &NO_ARGS);
                self.enter(slow);
                self.vtable_entry(args[0], m.vtable_index)
            }
            Guard::Vtable(k, i) => {
                // Another class can have the same method. Few receivers
                // make it necessary to look at the class itself.
                let rk = self.klass_of(args[0]);
                let same = self.b.ins().icmp_imm_s(IntCC::Equal, rk, k.0 as i32 as i64);
                let other = self.cold_block();
                self.b.ins().brif(same, fast, &NO_ARGS, other, &NO_ARGS);
                self.enter(other);
                let got = self.fixed(rk, VTABLE + 4 * i as usize);
                let same = self.b.ins().icmp_imm_s(IntCC::Equal, got, m.0 as i32 as i64);
                self.b.ins().brif(same, fast, &NO_ARGS, slow, &NO_ARGS);
                self.enter(slow);
                Target::Method(got)
            }
            Guard::Class(k) => {
                let rk = self.klass_of(args[0]);
                let same = self.b.ins().icmp_imm_s(IntCC::Equal, rk, k.0 as i32 as i64);
                self.b.ins().brif(same, fast, &NO_ARGS, slow, &NO_ARGS);
                self.enter(slow);
                self.dispatch(cp, args[0], pc)
            }
        };
        let v = self.call_only(target, &arg_types(m), m.ret, args, pc).map(BlockArg::Value);
        self.b.ins().jump(done, v.as_slice());
        self.enter(fast);
        let known = self.known.clone();
        let v = usual(self).map(BlockArg::Value);
        self.known = known;
        self.b.ins().jump(done, v.as_slice());
        self.enter(done);
        r
    }
    /// What replaces a call of `m`. The value it returns, if any.
    fn instead(&mut self, what: Option<Builtin>, m: M, args: &[Value], pc: usize) -> Option<Value> {
        match what {
            Some(b) => self.builtin(b, m, args, pc),
            None => self.inline_body(m, args, pc),
        }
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
            self.refs.values.push(r);
        }
        self.body.done = Some(done);
        // What the caller knows holds in every block.
        self.body.known.clone_from(&self.known);
        self.body.flow = Flow::of(self.body.m, &self.body.leaders, 0);
        self.goto(0);
        self.blocks();
        for i in self.body.blocks.values().filter(|i| !i.sealed) {
            self.b.seal_block(i.block);
        }
        self.known = std::mem::take(&mut self.body.known);
        self.enter(done);
        r
    }

    /// The value of a call of `m`, which `what` stands for.
    fn builtin(&mut self, what: Builtin, m: M, args: &[Value], pc: usize) -> Option<Value> {
        let plain = MemFlagsData::new();
        let is_static = m.is_static();
        if !is_static {
            self.null_check(args[0], pc);
        }
        let i = self.b.ins();
        Some(match what {
            Builtin::Sqrt => i.sqrt(args[0]),
            Builtin::FAbs => i.fabs(args[0]),
            Builtin::Abs => i.iabs(args[0]),
            Builtin::Max => i.smax(args[0], args[1]),
            Builtin::Min => i.smin(args[0], args[1]),
            Builtin::Floor => i.floor(args[0]),
            Builtin::Ceil => i.ceil(args[0]),
            Builtin::Rint => i.nearest(args[0]),
            Builtin::Bits => i.bitcast(Ty::of(m.ret).ir(), plain, args[0]),
            Builtin::BitCount | Builtin::LeadingZeros | Builtin::TrailingZeros => {
                let v = match what {
                    Builtin::BitCount => i.popcnt(args[0]),
                    Builtin::LeadingZeros => i.clz(args[0]),
                    _ => i.ctz(args[0]),
                };
                if self.b.func.dfg.value_type(v) == ty::I64 { self.b.ins().ireduce(ty::I32, v) } else { v }
            }
            Builtin::ReverseBytes => i.bswap(args[0]),
            Builtin::CurrentThread => {
                let v = self.thread_address(offset_of!(Thread, java_thread));
                self.learn(Fact::NotNull(v));
                v
            }
            Builtin::GetClass => {
                let k = self.klass_of(args[0]);
                let v = self.b.ins().uload32(jit::java(), k, offset_of!(Klass, mirror) as i32);
                self.or_call(v, m, args, pc)
            }
            Builtin::StringHash => {
                let v = self.b.ins().load(ty::I32, jit::java(), args[0], vm().wk.string_hash as i32);
                self.or_call(v, m, args, pc)
            }
            Builtin::StringEquals => self.helper(H::StringEquals, args).unwrap(),
            Builtin::IdentityHash => self.helper(H::IdentityHash, args).unwrap(),
            Builtin::UnsafeGet(kind) | Builtin::UnsafePut(kind) | Builtin::UnsafeSwap(kind) => return self.unsafe_access(what, kind, args),
        })
    }
    /// `v`, or what the call of `m` returns if `v` is zero.
    fn or_call(&mut self, v: Value, m: M, args: &[Value], pc: usize) -> Value {
        let (slow, done) = (self.cold_block(), self.b.create_block());
        let r = self.b.append_block_param(done, Ty::of(m.ret).ir());
        self.b.ins().brif(v, done, &[BlockArg::Value(v)], slow, &NO_ARGS);
        self.enter(slow);
        if m.ret == Kind::Ref {
            self.refs.values.push(v);
        }
        self.call(Target::Known(m), &arg_types(m), m.ret, args, pc);
        let x = self.pop();
        self.b.ins().jump(done, &[BlockArg::Value(x)]);
        self.enter(done);
        r
    }
    /// `Unsafe`'s loads, stores and compare-and-swaps of fields and elements.
    /// The VM lock makes them all atomic and ordered.
    fn unsafe_access(&mut self, what: Builtin, kind: Kind, args: &[Value]) -> Option<Value> {
        // As in `natives::unsafe_addr`.
        let (obj, off) = (args[1], args[2]);
        let field = self.b.ins().iadd(obj, off);
        let addr = if self.consts.get(&off).is_some_and(|&o| o as u64 & STATIC_OFFSET == 0) {
            field
        } else {
            let is_static = self.b.ins().band_imm_u(off, STATIC_OFFSET as i64);
            let place = self.b.ins().bxor(off, is_static);
            let place = self.b.ins().select(obj, place, off);
            self.b.ins().select(is_static, place, field)
        };
        // It can be a field or an element: both kinds of memory change. No
        // earlier value is good enough for a load.
        let (java, elements) = (jit::java().with_volatile(true), jit::elements().with_volatile(true));
        let store = |s: &mut Self, v: Value| {
            s.store_field(kind, v, addr, 0, java);
            s.store_field(kind, v, addr, 0, elements);
            if kind == Kind::Ref {
                s.barrier(obj, v);
            }
        };
        if let Builtin::UnsafePut(_) = what {
            store(self, args[3]);
            return None;
        }
        let old = self.load_field(kind, addr, 0, java);
        if let Builtin::UnsafeGet(_) = what {
            return Some(old);
        }
        let same = self.b.ins().icmp(IntCC::Equal, old, args[3]);
        let (swap, done) = (self.b.create_block(), self.b.create_block());
        let result = self.b.ins().uextend(ty::I32, same);
        self.b.ins().brif(same, swap, &NO_ARGS, done, &NO_ARGS);
        self.enter(swap);
        store(self, args[4]);
        self.b.ins().jump(done, &NO_ARGS);
        self.enter(done);
        Some(result)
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
        let size = self.b.ins().iconst(ty::I64, size as i64);
        let r = self.allocate(kv, size, pc, None, |s| s.helper(H::New, &[kv]).unwrap());
        for ((v, &kind), off) in args.iter().zip(&kinds).zip(offsets) {
            self.store_field(kind, *v, r, off as i32, jit::java());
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
        let (block, entrance) = (info.block, info.entrance);
        let types = info.stack.clone().unwrap();
        let ways = self.body.flow.ways(start as u32);
        // Does everything that goes here come from code that is done, except
        // for what goes around the loop that starts here?
        let missing = ways.wrapping_sub(info.ways);
        info.sealed = ways != 0 && missing == 0;
        let sealed = info.sealed;
        let known = info.known.take();
        let whole = self.body.flow.loop_at(start as u32).is_some_and(|l| l.back == missing);
        if let Some(e) = entrance {
            self.enter(e);
            self.at(start);
            let mut kept = vec![];
            if whole {
                // Looking at a local here instead of in the loop shows that
                // it is the same in every round.
                for &(i, t) in &self.body.flow.loop_at(start as u32).unwrap().kept {
                    if let Some(&x) = self.body.locals.get(&(i, t)) {
                        kept.push((x, self.b.use_var(x)));
                    }
                }
            }
            self.b.ins().jump(block, &NO_ARGS);
            self.b.switch_to_block(block);
            for (x, v) in kept {
                self.b.def_var(x, v);
            }
        } else {
            self.b.switch_to_block(block);
        }
        if sealed {
            self.b.seal_block(block);
        }
        match known {
            Some(k) if sealed || whole => self.known = k,
            _ => self.known.clone_from(&self.body.known),
        }
        self.body.stack.clear();
        for (i, t) in types.into_iter().enumerate() {
            let v = if t == Ty::Ret {
                self.iconst(0)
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
            self.require(y, Trap::Arith, pc, None);
        }
        let v = if known.is_some_and(|c| c != 0 && c != -1) {
            if rem { self.b.ins().srem(x, y) } else { self.b.ins().sdiv(x, y) }
        } else {
            // MIN / -1 overflows in hardware; x / -1 = -x, x % -1 = 0.
            let c = self.b.ins().icmp_imm_s(IntCC::Equal, y, -1);
            let (neg, div, done) = (self.cold_block(), self.b.create_block(), self.b.create_block());
            let r = self.b.append_block_param(done, t.ir());
            self.b.ins().brif(c, neg, &NO_ARGS, div, &NO_ARGS);
            self.enter(neg);
            let v = if rem { self.b.ins().iconst(t.ir(), 0) } else { self.b.ins().ineg(x) };
            self.b.ins().jump(done, &[BlockArg::Value(v)]);
            self.enter(div);
            let v = if rem { self.b.ins().srem(x, y) } else { self.b.ins().sdiv(x, y) };
            self.b.ins().jump(done, &[BlockArg::Value(v)]);
            self.enter(done);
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
                self.refs.values.push(v);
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
                let v = self.lconst(k.cp.long(cp) as i64);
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
                    None => self.site_value(site(k, cp, 0), H::Ldc, pc),
                };
                let v = self.b.ins().uload32(jit::java(), a, 0);
                self.learn(Fact::NotNull(v));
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
                let v = self.lconst(0);
                self.push(L, v);
            }
            0x02..=0x08 => {
                let v = self.iconst(op as i64 - 3);
                self.push(I, v);
            }
            0x09 | 0x0a => {
                let v = self.lconst(op as i64 - 9);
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
                if let Some(&x) = self.consts.get(&x) {
                    self.goto(if holds(cc, x, 0) { to } else { next });
                    return true;
                }
                self.flush();
                // What is known if `x` is not zero.
                let facts = match self.tests.get(&x) {
                    _ if op >= 0xc6 => vec![Fact::NotNull(x)],
                    Some(&(v, k)) => vec![Fact::NotNull(v), Fact::Is(v, k)],
                    None => vec![],
                };
                let (yes, no): (&[Fact], &[Fact]) = match cc {
                    IntCC::NotEqual => (&facts, &[]),
                    IntCC::Equal => (&[], &facts),
                    _ => (&[], &[]),
                };
                let (a, b) = (self.target_if(to as u32, yes), self.target_if(next as u32, no));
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
                if let (Some(&x), Some(&y)) = (self.consts.get(&x), self.consts.get(&y)) {
                    self.goto(if holds(cc, x, y) { to } else { next });
                    return true;
                }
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
                let v = self.iconst(0);
                self.push(Ret, v);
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
                        let s = self.address(site(self.body.k, cp, 0).0);
                        let v = self.helper(H::NewSite, &[s]).unwrap();
                        self.check_nonzero(v, pc);
                        self.learn(Fact::NotNull(v));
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
                let v = self.length(r);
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
                    Some(k) => self.address(k.0),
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

pub const LOCAL_TYPES: [Ty; 5] = [Ty::I, Ty::J, Ty::F, Ty::D, Ty::L];

/// Conditions in the order of if<cond> opcodes.
fn holds(cc: IntCC, x: i64, y: i64) -> bool {
    match cc {
        IntCC::Equal => x == y,
        IntCC::NotEqual => x != y,
        IntCC::SignedLessThan => x < y,
        IntCC::SignedGreaterThanOrEqual => x >= y,
        IntCC::SignedGreaterThan => x > y,
        IntCC::SignedLessThanOrEqual => x <= y,
        _ => unreachable!("not a comparison of ints"),
    }
}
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

