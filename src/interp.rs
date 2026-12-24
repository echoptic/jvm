//! The interpreter: where every method starts.
//!
//! Most methods of a program run only a few times, and compiling those
//! costs far more than running them. So a method is interpreted until it
//! has been called, or its loops have gone round, often enough to pay for
//! compiling it. A loop that gets hot inside a single long call moves to
//! compiled code in the middle of it (on-stack replacement).
//!
//! A frame's locals and operand stack are 8-byte slots on a separate stack
//! per thread. As in the class file format, long and double take two slots,
//! of which the first holds the value. A callee's first locals are the
//! caller's operands, so passing arguments copies nothing.
//!
//! `Method::entry` of an interpreted method is a stub that gets here from
//! compiled code; `invoke` goes the other way.
use crate::classfile::{Handler, tag};
use crate::flow;
use crate::heap;
use crate::jit::{self, Ty, arg_types};
use crate::rt;
use crate::threads;
use crate::translate::i32_at;
use crate::types::*;
use crate::vm::*;
use std::ptr;
use std::sync::atomic::Ordering::Relaxed;

/// How calls to a method are carried out.
#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Tier {
    /// Not called yet.
    New,
    Interpreted,
    /// The same, but its code is being made.
    Queued,
    Compiled,
    Native,
    Poly,
    Abstract,
}

/// How a method's arguments are passed.
pub struct Passing {
    pub types: Box<[Ty]>,
    /// Some are long or double.
    wide: bool,
    /// They all fit integer registers.
    simple: bool,
}

/// An interpreted method's activation, or a native method's that the
/// interpreter called. It lives in the native frame of its `run`.
pub struct Frame {
    pub prev: *const Frame,
    pub m: M,
    /// The monitor of a synchronized method.
    pub lock: Ref,
    pub ip: *const u8,
    pub base: *mut u64,
    /// Slots from here on belong to a callee.
    pub top: *mut u64,
    pub holds: Holds,
}
/// What the slots of a `Frame` are.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Holds {
    /// Locals and operands, as `ip` tells.
    Code,
    /// Just the arguments.
    Args,
    /// The arguments, one slot each.
    PackedArgs,
    /// Nothing: compiled code has taken over.
    Nothing,
}

impl Frame {
    pub fn pc(&self) -> u32 {
        if self.holds == Holds::Code { (self.ip as usize - self.m.code.as_ptr() as usize) as u32 } else { 0 }
    }
    /// Every reference the frame holds.
    pub fn visit(&self, f: &mut dyn FnMut(*mut u32)) {
        if !self.lock.is_null() {
            f(&self.lock as *const Ref as *mut u32);
        }
        let mut slot = |i: usize| {
            let p = unsafe { self.base.add(i) };
            if p < self.top {
                f(p as *mut u32);
            }
        };
        match self.holds {
            Holds::Code => {
                let key = (self.m, self.pc() as u16);
                let refs = vm().slot_maps.entry(key).or_insert_with(|| {
                    let s = flow::state_at(self.m, key.1 as usize).0;
                    (0..s.len() as u32).filter(|&i| s[i as usize] == flow::REF).collect()
                });
                refs.iter().for_each(|&i| slot(i as usize));
            }
            Holds::Args | Holds::PackedArgs => {
                let mut i = 0;
                for t in arg_types(self.m) {
                    if t == Ty::L {
                        slot(i);
                    }
                    i += 1 + (t.wide() && self.holds == Holds::Args) as usize;
                }
            }
            Holds::Nothing => {}
        }
    }
}

/// A remembered result of `select`.
#[derive(Clone, Copy)]
#[repr(C)]
pub struct Dispatch {
    pub k: K,
    pub m: M,
    pub target: M,
}
pub const NO_DISPATCH: Dispatch = Dispatch { k: P::NULL, m: P::NULL, target: P::NULL };
pub const DISPATCHES: usize = 1024;

/// Slots kept free above `Thread::slots_end`, for arguments on their way.
pub const SLOT_RESERVE: usize = 1024;
const NO_TOP: *mut u64 = usize::MAX as *mut u64;

// ------------------------------------------------------------- calls

fn passing(mut m: M) -> &'static Passing {
    if m.passing.is_null() {
        let types = arg_types(m);
        let wide = types.iter().any(|t| t.wide());
        let simple = types.len() <= 6 && types.iter().all(|t| !matches!(t, Ty::F | Ty::D));
        // Few types are distinct, but the sharing costs more than it saves.
        m.passing = crate::arena::alloc(Passing { types: types.into(), wide, simple });
    }
    m.passing.get()
}

/// Moves the arguments to one slot each.
unsafe fn pack(m: M, args: *mut u64) {
    let s = passing(m);
    if s.wide {
        let mut from = 0;
        for (i, t) in s.types.iter().enumerate() {
            unsafe { *args.add(i) = *args.add(from) };
            from += 1 + t.wide() as usize;
        }
    }
}

/// A return value as a raw slot.
fn raw(r: jit::Ret, kind: Kind) -> u64 {
    match kind {
        Kind::Void => 0,
        Kind::Long => r.int,
        Kind::Double => r.float.to_bits(),
        Kind::Float => r.float.to_bits() as u32 as u64,
        _ => r.int as u32 as u64,
    }
}

unsafe fn call_compiled(t: T, m: M, args: *mut u64) -> u64 {
    let s = passing(m);
    unsafe {
        pack(m, args);
        if s.simple {
            return raw(jit::jvm_call(m.entry, args, t.0 as usize, ptr::null(), ptr::null(), 0), m.ret);
        }
        let (mut ints, mut floats, mut stack) = ([0u64; 6], [0u64; 8], [0u64; 256]);
        let (mut ni, mut nf, mut ns) = (0, 0, 0);
        for (i, t) in s.types.iter().enumerate() {
            let v = *args.add(i);
            let (regs, n): (&mut [u64], _) = if matches!(t, Ty::F | Ty::D) { (&mut floats, &mut nf) } else { (&mut ints, &mut ni) };
            if *n < regs.len() {
                regs[*n] = v;
                *n += 1;
            } else {
                stack[ns] = v;
                ns += 1;
            }
        }
        raw(jit::jvm_call(m.entry, ints.as_ptr(), t.0 as usize, floats.as_ptr(), stack.as_ptr(), ns), m.ret)
    }
}

/// Runs `f` with a frame that holds the arguments of `m`.
unsafe fn with_args<X>(mut t: T, m: M, args: *mut u64, holds: Holds, f: impl FnOnce() -> X) -> X {
    let fr = Frame { prev: t.frames, m, lock: Ref::NULL, ip: ptr::null(), base: args, top: NO_TOP, holds };
    let saved = t.slots;
    t.frames = &fr;
    t.slots = t.slots.max(unsafe { args.add(m.arg_slots as usize + 1) });
    let r = f();
    t.slots = saved;
    t.frames = fr.prev;
    r
}

/// Calls `m`; an exception is left pending. The result is a raw slot.
#[inline(always)]
unsafe fn invoke(t: T, mut m: M, args: *mut u64) -> u64 {
    if m.tier == Tier::Interpreted {
        m.heat += 1;
        if m.heat < vm().jit.call_limit {
            return unsafe { run(t, m, args) };
        }
    }
    unsafe { invoke_other(t, m, args) }
}

#[inline(never)]
unsafe fn invoke_other(t: T, mut m: M, args: *mut u64) -> u64 {
    unsafe {
        loop {
            match m.tier {
                Tier::Compiled => return call_compiled(t, m, args),
                Tier::Native => {
                    pack(m, args);
                    return with_args(t, m, args, Holds::PackedArgs, || rt::native(m, args));
                }
                Tier::New => {
                    m.tier = if m.poly != Poly::None {
                        Tier::Poly
                    } else if m.native.is_some() || m.flags.is_native() {
                        Tier::Native
                    } else if m.flags.is_abstract() {
                        Tier::Abstract
                    } else {
                        // Subroutines (jsr) make slot types depend on the
                        // caller; the compiler deals with that.
                        if vm().jit.call_limit == 0 || flow::has_subroutines(&m.code) {
                            jit::compile(m);
                        }
                        if m.tier == Tier::New { Tier::Interpreted } else { m.tier }
                    }
                }
                Tier::Interpreted => {
                    m.heat += 1;
                    if m.heat < vm().jit.call_limit {
                        return run(t, m, args);
                    }
                    jit::request(m);
                    if m.tier == Tier::Interpreted {
                        return run(t, m, args);
                    }
                }
                Tier::Queued => {
                    jit::install_finished();
                    if m.tier == Tier::Queued {
                        return run(t, m, args);
                    }
                }
                Tier::Abstract => {
                    rt::abstract_(m);
                    return 0;
                }
                Tier::Poly => {
                    let Some(target) = poly_target(t, m, args) else { return 0 };
                    m = target;
                }
            }
        }
    }
}

/// The real target of a signature-polymorphic call, whose arguments are
/// adjusted to it. See `jit::poly_body`.
unsafe fn poly_target(t: T, m: M, args: *mut u64) -> Option<M> {
    unsafe {
        let n = m.arg_slots as usize;
        match m.poly {
            Poly::Linked => {
                let link = crate::invoke::poly_link(m);
                if let Some(cell) = link.appendix {
                    *args.add(n) = cell.get().v();
                }
                Some(link.target)
            }
            Poly::InvokeBasic => {
                let mh = Ref(*args as u32);
                if mh.is_null() {
                    npe();
                    return None;
                }
                let o = &vm().jli;
                let mn = mh.get_ref(o.mh_form).get_ref(o.lf_vmentry);
                Some(P::from_raw(mn.get(vm().wk.mn_vmtarget)))
            }
            _ => {
                let mn = Ref(*args.add(n - 1) as u32);
                let recv = if m.poly == Poly::LinkStatic { Ref::NULL } else { Ref(*args as u32) };
                let target = with_args(t, m, args, Holds::Args, || rt::link_to(m.poly as u32, recv, mn));
                M::from_raw(target as u32).opt()
            }
        }
    }
}

/// Runs `m` with raw arguments, one slot each.
pub fn call_java(m: M, args: &[u64]) -> R<u64> {
    let t = cur();
    if (&t as *const _ as usize) < t.stack_limit || t.slots > t.slots_end {
        return Err(rt::stack_overflow());
    }
    debug_assert!(t.exception.is_null(), "calling {} with an exception pending", *m);
    let r = unsafe {
        let base = t.slots;
        let mut to = base;
        for (&v, ty) in args.iter().zip(&passing(m).types) {
            *to = v;
            to = to.add(1 + ty.wide() as usize);
        }
        invoke(t, m, base)
    };
    if t.exception.is_null() { Ok(r) } else { Err(Throw) }
}

/// Compiled code called `m`, which has no code. `regs`: the floating point
/// and then the integer argument registers.
pub unsafe extern "C" fn from_compiled(mut m: M, regs: *const u64, mut stack: *const u64) -> u64 {
    let t = cur();
    if !matches!(m.tier, Tier::Interpreted | Tier::Queued) {
        // Called this often, it is worth a direct way in.
        m.heat += 1;
        if m.heat >= vm().jit.call_limit && m.tier != Tier::New {
            jit::compile(m);
        }
    }
    let s = passing(m);
    unsafe {
        let base = t.slots;
        let mut to = base;
        let (mut floats, mut ints) = (regs, regs.add(8));
        let (floats_end, ints_end) = (ints, ints.add(6));
        for ty in &s.types {
            let (p, end) = if matches!(ty, Ty::F | Ty::D) { (&mut floats, floats_end) } else { (&mut ints, ints_end) };
            let from = if *p < end { p } else { &mut stack };
            *to = if ty.wide() { **from } else { **from as u32 as u64 };
            *from = from.add(1);
            to = to.add(1 + ty.wide() as usize);
        }
        invoke(t, m, base)
    }
}

// ------------------------------------------------------------- slow paths

#[cold]
#[inline(never)]
fn index_error(i: i32) {
    throw("java/lang/ArrayIndexOutOfBoundsException", &i.to_string());
}
#[cold]
#[inline(never)]
fn changed(what: &str, m: M) {
    throw("java/lang/IncompatibleClassChangeError", &format!("{what} {}", *m));
}
#[cold]
#[inline(never)]
fn cast_error(r: Ref, k: K) {
    throw("java/lang/ClassCastException", &format!("{} cannot be cast to {}", dotted(r.klass()), dotted(k)));
}
#[cold]
#[inline(never)]
fn field_slow(k: K, i: u16, is_static: bool) -> R<F> {
    let f = resolve_field(k, i)?;
    if f.is_static() != is_static {
        let want = if is_static { "static" } else { "non-static" };
        return Err(throw("java/lang/IncompatibleClassChangeError", &format!("Expected {want} field {}.{}", dotted(f.klass), f.name.show())));
    }
    init_if_static(f)?;
    Ok(f)
}
fn init_if_static(f: F) -> R<()> {
    if f.is_static() { init_class(f.klass) } else { Ok(()) }
}

/// The method that a virtual or interface call of `m` runs on `recv`.
#[inline]
pub fn dispatch(recv: Ref, m: M) -> Option<M> {
    let k = recv.klass();
    let d = &mut vm().dispatches[((k.0 >> 3) ^ (m.0 >> 3)) as usize % DISPATCHES];
    if d.k == k && d.m == m {
        return Some(d.target);
    }
    if m.klass.is_interface() && !k.all_interfaces.contains(&m.klass) {
        let text = format!("Class {} does not implement the requested interface {}", dotted(k), dotted(m.klass));
        throw("java/lang/IncompatibleClassChangeError", &text);
        return None;
    }
    let own = m.poly != Poly::None || m.flags.is_private() || (m.flags.is_final() && !m.klass.is_interface());
    let target = if own { m } else { select(k, m) };
    *d = Dispatch { k, m, target };
    Some(target)
}

fn constant(k: K, i: u16) -> R<Ref> {
    match k.cp.tag(i) {
        tag::OBJECT_R | tag::STRING => Ok(*resolve_string(k, i)?),
        tag::CLASS | tag::CLASS_R => mirror(resolve_class(k, i)?),
        _ => Ok(*crate::invoke::resolve_constant(k, i)?),
    }
}

#[inline(never)]
unsafe fn function_object(k: K, i: u16, sp: *mut u64) -> R<(Ref, usize)> {
    let l: K = if k.cp.tag(i) == tag::INDY_R { P::from_raw(k.cp.data(i)) } else { crate::indy::link(k, i)? };
    let r = Ref(rt::new_(l) as u32);
    if r.is_null() {
        return Err(Throw);
    }
    // The captured values, the last one on top.
    let mut n = 0;
    for f in l.fields.iter().rev() {
        n += 1 + (f.kind.bytes() == 8) as usize;
        unsafe { store(f.kind, (r.addr() + f.offset as usize) as *mut u8, *sp.sub(n)) };
    }
    Ok((r, n))
}

/// The handler for the pending exception, thrown at `pc`.
#[inline(never)]
fn find_handler(m: M, pc: usize) -> Option<&'static Handler> {
    let covers = |h: &&Handler| h.start as usize <= pc && pc < h.end as usize;
    m.get().handlers.iter().filter(covers).find(|h| rt::catches(m, h.catch_type))
}

/// Continues a loop of the frame `fr` in its compiled `code`, which returns
/// the method's result.
#[inline(never)]
unsafe fn replace(t: T, m: M, fr: *mut Frame, code: usize) -> u64 {
    unsafe {
        (*fr).holds = Holds::Nothing;
        let regs = [(*fr).base as u64, 0, 0, 0, 0, 0];
        raw(jit::jvm_call(code, regs.as_ptr(), t.0 as usize, ptr::null(), ptr::null(), 0), m.ret)
    }
}

// ------------------------------------------------------------- memory

#[inline(always)]
pub unsafe fn load(kind: Kind, p: *const u8) -> u64 {
    unsafe {
        match kind {
            Kind::Boolean => *p as u64,
            Kind::Byte => *(p as *const i8) as i32 as u32 as u64,
            Kind::Char => *(p as *const u16) as u64,
            Kind::Short => *(p as *const i16) as i32 as u32 as u64,
            Kind::Long | Kind::Double => (p as *const u64).read_unaligned(),
            _ => *(p as *const u32) as u64,
        }
    }
}
#[inline(always)]
pub unsafe fn store(kind: Kind, p: *mut u8, v: u64) {
    unsafe {
        match kind {
            Kind::Boolean => *p = v as u8 & 1,
            Kind::Byte => *p = v as u8,
            Kind::Char | Kind::Short => *(p as *mut u16) = v as u16,
            Kind::Long | Kind::Double => (p as *mut u64).write_unaligned(v),
            _ => *(p as *mut u32) = v as u32,
        }
    }
}

// ------------------------------------------------------------- the loop

/// Runs `m`, whose first locals, at `base`, are its arguments.
#[inline(never)]
unsafe fn run(mut t: T, mut m: M, base: *mut u64) -> u64 {
    unsafe {
        let code = m.code.as_ptr();
        let k = m.klass;
        let (tags, data) = (k.cp.tags, k.cp.data);
        let bottom = base.add(m.max_locals as usize);
        // One more slot, for a method handle call's appendix.
        let end = bottom.add(m.max_stack as usize + 1);
        let mut frame = Frame { prev: t.frames, m, lock: Ref::NULL, ip: code, base, top: NO_TOP, holds: Holds::Code };
        let fr = &raw mut frame;
        if (fr as usize) < t.stack_limit || end > t.slots_end {
            rt::stack_overflow();
            return 0;
        }
        let saved = t.slots;
        t.slots = end;
        t.frames = fr;
        if m.flags.is_synchronized() {
            (*fr).lock = if m.is_static() { mirror(k).unwrap_or(Ref::NULL) } else { Ref(*base as u32) };
            if threads::enter((*fr).lock).is_err() {
                t.slots = saved;
                t.frames = (*fr).prev;
                return 0;
            }
        }
        let mut ip = code;
        let mut sp = bottom;

        let result = 'run: loop {
            'throw: {
                macro_rules! u8at { ($i:expr) => { *ip.add($i) as usize }; }
                macro_rules! u16at { ($i:expr) => { u16::from_be_bytes([*ip.add($i), *ip.add($i + 1)]) }; }
                macro_rules! next { ($n:expr) => {{ ip = ip.add($n); continue; }}; }
                macro_rules! push { ($v:expr) => {{ *sp = $v; sp = sp.add(1); }}; }
                macro_rules! int { ($i:expr) => { *sp.sub($i) as i32 }; }
                macro_rules! long { ($i:expr) => { *sp.sub($i) as i64 }; }
                macro_rules! float { ($i:expr) => { f32::from_bits(*sp.sub($i) as u32) }; }
                macro_rules! double { ($i:expr) => { f64::from_bits(*sp.sub($i)) }; }
                macro_rules! reference { ($i:expr) => { Ref(*sp.sub($i) as u32) }; }
                // Replace the top `n` slots with a value.
                macro_rules! put { ($n:expr, $v:expr, $len:expr) => {{ let v = $v.v(); sp = sp.sub($n); *sp = v; sp = sp.add(1); next!($len); }}; }
                macro_rules! put2 { ($n:expr, $v:expr, $len:expr) => {{ let v = $v.v(); sp = sp.sub($n); *sp = v; sp = sp.add(2); next!($len); }}; }
                macro_rules! npe { () => {{ (*fr).ip = ip; npe(); break 'throw; }}; }
                macro_rules! ok { ($e:expr) => { match $e { Ok(v) => v, Err(_) => break 'throw } }; }
                macro_rules! jump {
                    ($off:expr) => {{
                        let off = $off as isize;
                        if off <= 0 {
                            m.heat += 1;
                            if t.pending.load(Relaxed) != 0 {
                                (*fr).ip = ip;
                                safepoint(t);
                            }
                            if m.heat >= vm().jit.loop_limit {
                                ip = ip.offset(off);
                                (*fr).ip = ip;
                                if let Some(c) = jit::loop_code(m, ip.offset_from(code) as usize) {
                                    break 'run replace(t, m, fr, c);
                                }
                                continue;
                            }
                        }
                        ip = ip.offset(off);
                        continue;
                    }};
                }
                macro_rules! branch { ($n:expr, $c:expr) => {{ let c = $c; sp = sp.sub($n); if c { jump!(u16at!(1) as i16) } next!(3) }}; }
                macro_rules! element {
                    ($i:expr, $kind:expr) => {{
                        let (a, i) = (reference!($i + 1), int!($i));
                        if a.is_null() {
                            npe!();
                        }
                        if i as u32 as usize >= a.len() {
                            (*fr).ip = ip;
                            index_error(i);
                            break 'throw;
                        }
                        a.data_ptr().add(i as usize * $kind.bytes() as usize)
                    }};
                }
                macro_rules! aload { ($kind:expr) => {{ let v = load($kind, element!(1, $kind)); put!(2, v, 1) }}; }
                macro_rules! astore {
                    ($n:expr, $kind:expr) => {{
                        let p = element!($n + 1, $kind);
                        store($kind, p, *sp.sub($n));
                        sp = sp.sub(2 + $n);
                        next!(1)
                    }};
                }
                macro_rules! call {
                    ($m:expr, $len:expr) => {{
                        let m: M = $m;
                        let args = sp.sub(m.arg_slots as usize);
                        (*fr).ip = ip;
                        (*fr).top = args;
                        let r = invoke(t, m, args);
                        if !t.exception.is_null() {
                            break 'throw;
                        }
                        (*fr).top = NO_TOP;
                        *args = r;
                        sp = args.add(m.ret_slots as usize);
                        next!($len)
                    }};
                }

                loop {
                    match *ip {
                        0x00 => next!(1),
                        0x01 => { push!(0); next!(1) }
                        op @ 0x02..=0x08 => { push!((op as i32 - 3).v()); next!(1) }
                        op @ (0x09 | 0x0a) => put2!(0, (op as u64 - 9), 1),
                        op @ 0x0b..=0x0d => { push!(((op - 0x0b) as f32).v()); next!(1) }
                        op @ (0x0e | 0x0f) => put2!(0, ((op - 0x0e) as f64), 1),
                        0x10 => { push!((u8at!(1) as i8 as i32).v()); next!(2) }
                        0x11 => { push!((u16at!(1) as i16 as i32).v()); next!(3) }
                        op @ (0x12 | 0x13) => {
                            let (i, len) = if op == 0x12 { (u8at!(1) as u16, 2) } else { (u16at!(1), 3) };
                            let v = match *tags.add(i as usize) {
                                tag::INTEGER | tag::FLOAT => *data.add(i as usize) as u64,
                                tag::OBJECT_R => (*P::<Ref>::from_raw(*data.add(i as usize)).ptr()).v(),
                                _ => {
                                    (*fr).ip = ip;
                                    ok!(constant(k, i)).v()
                                }
                            };
                            push!(v);
                            next!(len)
                        }
                        0x14 => put2!(0, k.cp.long(u16at!(1)), 3),
                        0x15 | 0x17 | 0x19 => { push!(*base.add(u8at!(1))); next!(2) }
                        0x16 | 0x18 => put2!(0, *base.add(u8at!(1)), 2),
                        op @ (0x1a..=0x1d | 0x22..=0x25 | 0x2a..=0x2d) => { push!(*base.add((op as usize - 0x1a) % 4)); next!(1) }
                        op @ (0x1e..=0x21 | 0x26..=0x29) => put2!(0, *base.add((op as usize - 0x1a) % 4), 1),
                        0x2e | 0x30 | 0x32 => aload!(Kind::Int),
                        0x2f | 0x31 => { let v = load(Kind::Long, element!(1, Kind::Long)); put2!(2, v, 1) }
                        0x33 => aload!(Kind::Byte),
                        0x34 => aload!(Kind::Char),
                        0x35 => aload!(Kind::Short),
                        0x36 | 0x38 | 0x3a => { sp = sp.sub(1); *base.add(u8at!(1)) = *sp; next!(2) }
                        0x37 | 0x39 => { sp = sp.sub(2); *base.add(u8at!(1)) = *sp; next!(2) }
                        op @ (0x3b..=0x3e | 0x43..=0x46 | 0x4b..=0x4e) => { sp = sp.sub(1); *base.add((op as usize - 0x3b) % 4) = *sp; next!(1) }
                        op @ (0x3f..=0x42 | 0x47..=0x4a) => { sp = sp.sub(2); *base.add((op as usize - 0x3b) % 4) = *sp; next!(1) }
                        0x4f | 0x51 => astore!(1, Kind::Int),
                        0x50 | 0x52 => astore!(2, Kind::Long),
                        0x53 => {
                            let p = element!(2, Kind::Ref);
                            let (a, v) = (reference!(3), reference!(1));
                            if !v.is_null() && v.klass() != a.klass().component && !is_assignable(v.klass(), a.klass().component) {
                                (*fr).ip = ip;
                                throw("java/lang/ArrayStoreException", &dotted(v.klass()));
                                break 'throw;
                            }
                            *(p as *mut Ref) = v;
                            heap::barrier(a, v);
                            sp = sp.sub(3);
                            next!(1)
                        }
                        0x54 => astore!(1, Kind::Byte),
                        0x55 | 0x56 => astore!(1, Kind::Char),
                        0x57 => { sp = sp.sub(1); next!(1) }
                        0x58 => { sp = sp.sub(2); next!(1) }
                        0x59 => { push!(*sp.sub(1)); next!(1) }
                        0x5a => {
                            let (a, b) = (*sp.sub(2), *sp.sub(1));
                            ptr::copy_nonoverlapping([b, a, b].as_ptr(), sp.sub(2), 3);
                            sp = sp.add(1);
                            next!(1)
                        }
                        0x5b => {
                            let (a, b, c) = (*sp.sub(3), *sp.sub(2), *sp.sub(1));
                            ptr::copy_nonoverlapping([c, a, b, c].as_ptr(), sp.sub(3), 4);
                            sp = sp.add(1);
                            next!(1)
                        }
                        0x5c => { ptr::copy_nonoverlapping(sp.sub(2), sp, 2); sp = sp.add(2); next!(1) }
                        0x5d => {
                            let (a, b, c) = (*sp.sub(3), *sp.sub(2), *sp.sub(1));
                            ptr::copy_nonoverlapping([b, c, a, b, c].as_ptr(), sp.sub(3), 5);
                            sp = sp.add(2);
                            next!(1)
                        }
                        0x5e => {
                            let (a, b, c, d) = (*sp.sub(4), *sp.sub(3), *sp.sub(2), *sp.sub(1));
                            ptr::copy_nonoverlapping([c, d, a, b, c, d].as_ptr(), sp.sub(4), 6);
                            sp = sp.add(2);
                            next!(1)
                        }
                        0x5f => { ptr::swap(sp.sub(1), sp.sub(2)); next!(1) }
                        0x60 => put!(2, int!(2).wrapping_add(int!(1)), 1),
                        0x61 => put2!(4, long!(4).wrapping_add(long!(2)), 1),
                        0x62 => put!(2, float!(2) + float!(1), 1),
                        0x63 => put2!(4, double!(4) + double!(2), 1),
                        0x64 => put!(2, int!(2).wrapping_sub(int!(1)), 1),
                        0x65 => put2!(4, long!(4).wrapping_sub(long!(2)), 1),
                        0x66 => put!(2, float!(2) - float!(1), 1),
                        0x67 => put2!(4, double!(4) - double!(2), 1),
                        0x68 => put!(2, int!(2).wrapping_mul(int!(1)), 1),
                        0x69 => put2!(4, long!(4).wrapping_mul(long!(2)), 1),
                        0x6a => put!(2, float!(2) * float!(1), 1),
                        0x6b => put2!(4, double!(4) * double!(2), 1),
                        op @ (0x6c | 0x70) => {
                            let (x, y) = (int!(2), int!(1));
                            if y == 0 {
                                (*fr).ip = ip;
                                throw("java/lang/ArithmeticException", "/ by zero");
                                break 'throw;
                            }
                            put!(2, if op == 0x6c { x.wrapping_div(y) } else { x.wrapping_rem(y) }, 1)
                        }
                        op @ (0x6d | 0x71) => {
                            let (x, y) = (long!(4), long!(2));
                            if y == 0 {
                                (*fr).ip = ip;
                                throw("java/lang/ArithmeticException", "/ by zero");
                                break 'throw;
                            }
                            put2!(4, if op == 0x6d { x.wrapping_div(y) } else { x.wrapping_rem(y) }, 1)
                        }
                        0x6e => put!(2, float!(2) / float!(1), 1),
                        0x6f => put2!(4, double!(4) / double!(2), 1),
                        0x72 => put!(2, float!(2) % float!(1), 1),
                        0x73 => put2!(4, double!(4) % double!(2), 1),
                        0x74 => put!(1, int!(1).wrapping_neg(), 1),
                        0x75 => put2!(2, long!(2).wrapping_neg(), 1),
                        0x76 => put!(1, -float!(1), 1),
                        0x77 => put2!(2, -double!(2), 1),
                        0x78 => put!(2, int!(2).wrapping_shl(int!(1) as u32), 1),
                        0x79 => put2!(3, long!(3).wrapping_shl(int!(1) as u32), 1),
                        0x7a => put!(2, int!(2).wrapping_shr(int!(1) as u32), 1),
                        0x7b => put2!(3, long!(3).wrapping_shr(int!(1) as u32), 1),
                        0x7c => put!(2, ((int!(2) as u32).wrapping_shr(int!(1) as u32) as i32), 1),
                        0x7d => put2!(3, ((long!(3) as u64).wrapping_shr(int!(1) as u32)), 1),
                        0x7e => put!(2, int!(2) & int!(1), 1),
                        0x7f => put2!(4, long!(4) & long!(2), 1),
                        0x80 => put!(2, int!(2) | int!(1), 1),
                        0x81 => put2!(4, long!(4) | long!(2), 1),
                        0x82 => put!(2, int!(2) ^ int!(1), 1),
                        0x83 => put2!(4, long!(4) ^ long!(2), 1),
                        0x84 => {
                            let l = base.add(u8at!(1));
                            *l = (*l as i32).wrapping_add(u8at!(2) as i8 as i32).v();
                            next!(3)
                        }
                        0x85 => put2!(1, int!(1) as i64, 1),
                        0x86 => put!(1, int!(1) as f32, 1),
                        0x87 => put2!(1, int!(1) as f64, 1),
                        0x88 => put!(2, long!(2) as i32, 1),
                        0x89 => put!(2, long!(2) as f32, 1),
                        0x8a => put2!(2, long!(2) as f64, 1),
                        0x8b => put!(1, float!(1) as i32, 1),
                        0x8c => put2!(1, float!(1) as i64, 1),
                        0x8d => put2!(1, float!(1) as f64, 1),
                        0x8e => put!(2, double!(2) as i32, 1),
                        0x8f => put2!(2, double!(2) as i64, 1),
                        0x90 => put!(2, double!(2) as f32, 1),
                        0x91 => put!(1, int!(1) as i8 as i32, 1),
                        0x92 => put!(1, int!(1) as u16 as i32, 1),
                        0x93 => put!(1, int!(1) as i16 as i32, 1),
                        0x94 => put!(4, long!(4).cmp(&long!(2)) as i32, 1),
                        // NaN compares as -1 (…l) or 1 (…g).
                        op @ (0x95 | 0x96) => put!(2, float!(2).partial_cmp(&float!(1)).map_or(if op == 0x95 { -1 } else { 1 }, |o| o as i32), 1),
                        op @ (0x97 | 0x98) => put!(4, double!(4).partial_cmp(&double!(2)).map_or(if op == 0x97 { -1 } else { 1 }, |o| o as i32), 1),
                        0x99 | 0xc6 => branch!(1, int!(1) == 0),
                        0x9a | 0xc7 => branch!(1, int!(1) != 0),
                        0x9b => branch!(1, int!(1) < 0),
                        0x9c => branch!(1, int!(1) >= 0),
                        0x9d => branch!(1, int!(1) > 0),
                        0x9e => branch!(1, int!(1) <= 0),
                        0x9f | 0xa5 => branch!(2, int!(2) == int!(1)),
                        0xa0 | 0xa6 => branch!(2, int!(2) != int!(1)),
                        0xa1 => branch!(2, int!(2) < int!(1)),
                        0xa2 => branch!(2, int!(2) >= int!(1)),
                        0xa3 => branch!(2, int!(2) > int!(1)),
                        0xa4 => branch!(2, int!(2) <= int!(1)),
                        0xa7 => jump!(u16at!(1) as i16),
                        0xc8 => jump!(i32::from_be((ip.add(1) as *const i32).read_unaligned())),
                        0xaa => {
                            let c = &m.get().code;
                            let pc = ip.offset_from(code) as usize;
                            let p = (pc + 4) & !3;
                            let (x, lo, hi) = (int!(1), i32_at(c, p + 4), i32_at(c, p + 8));
                            sp = sp.sub(1);
                            jump!(if x < lo || x > hi { i32_at(c, p) } else { i32_at(c, p + 12 + 4 * x.wrapping_sub(lo) as usize) })
                        }
                        0xab => {
                            let c = &m.get().code;
                            let pc = ip.offset_from(code) as usize;
                            let p = (pc + 4) & !3;
                            let x = int!(1);
                            sp = sp.sub(1);
                            let (mut lo, mut hi) = (0, i32_at(c, p + 4) as usize);
                            let mut off = i32_at(c, p);
                            while lo < hi {
                                let mid = (lo + hi) / 2;
                                let key = i32_at(c, p + 8 + 8 * mid);
                                if key == x {
                                    off = i32_at(c, p + 12 + 8 * mid);
                                    break;
                                }
                                if key < x { lo = mid + 1 } else { hi = mid }
                            }
                            jump!(off)
                        }
                        0xac | 0xae | 0xb0 => break 'run *sp.sub(1),
                        0xad | 0xaf => break 'run *sp.sub(2),
                        0xb1 => break 'run 0,
                        op @ (0xb2 | 0xb3) => {
                            let i = u16at!(1);
                            let mut f = F::from_raw(*data.add(i as usize));
                            if *tags.add(i as usize) != tag::FIELD_R || !f.is_static() || f.klass.state != State::Initialized {
                                (*fr).ip = ip;
                                f = ok!(field_slow(k, i, true));
                            }
                            let wide = f.kind.bytes() == 8;
                            if op == 0xb2 {
                                *sp = f.value();
                                sp = sp.add(1 + wide as usize);
                            } else {
                                sp = sp.sub(1 + wide as usize);
                                f.set_value(*sp);
                            }
                            next!(3)
                        }
                        op @ (0xb4 | 0xb5) => {
                            let i = u16at!(1);
                            let mut f = F::from_raw(*data.add(i as usize));
                            if *tags.add(i as usize) != tag::FIELD_R || f.is_static() {
                                (*fr).ip = ip;
                                f = ok!(field_slow(k, i, false));
                            }
                            let wide = f.kind.bytes() == 8;
                            if op == 0xb4 {
                                let r = reference!(1);
                                if r.is_null() {
                                    npe!();
                                }
                                *sp.sub(1) = load(f.kind, (r.addr() + f.offset as usize) as *const u8);
                                sp = sp.add(wide as usize);
                            } else {
                                let n = 1 + wide as usize;
                                let (r, v) = (reference!(n + 1), *sp.sub(n));
                                if r.is_null() {
                                    npe!();
                                }
                                store(f.kind, (r.addr() + f.offset as usize) as *mut u8, v);
                                if f.kind == Kind::Ref {
                                    heap::barrier(r, Ref(v as u32));
                                }
                                sp = sp.sub(n + 1);
                            }
                            next!(3)
                        }
                        op @ 0xb6..=0xb9 => {
                            let i = u16at!(1);
                            let tg = *tags.add(i as usize);
                            let mut c = M::from_raw(*data.add(i as usize));
                            if tg != tag::METHOD_R && tg != tag::IMETHOD_R {
                                (*fr).ip = ip;
                                c = ok!(resolve_method(k, i));
                            }
                            if c.is_static() != (op == 0xb8) {
                                (*fr).ip = ip;
                                changed(if op == 0xb8 { "Expected static method" } else { "Expecting non-static method" }, c);
                                break 'throw;
                            }
                            if op == 0xb8 {
                                if c.klass.state != State::Initialized {
                                    (*fr).ip = ip;
                                    ok!(init_class(c.klass));
                                }
                                call!(c, 3)
                            }
                            let r = reference!(c.arg_slots as usize);
                            if op == 0xb7 {
                                c = rt::special_target(k, c);
                            }
                            if r.is_null() {
                                npe!();
                            }
                            if op != 0xb7 {
                                if c.overridden || c.vtable_index == NO_VTABLE {
                                    crate::inline::record(ip, r.klass());
                                }
                                c = if c.vtable_index != NO_VTABLE {
                                    r.klass().vtable()[c.vtable_index as usize]
                                } else {
                                    (*fr).ip = ip;
                                    match dispatch(r, c) {
                                        Some(c) => c,
                                        None => break 'throw,
                                    }
                                };
                            }
                            call!(c, if op == 0xb9 { 5 } else { 3 })
                        }
                        0xba => {
                            (*fr).ip = ip;
                            let (r, n) = ok!(function_object(k, u16at!(1), sp));
                            put!(n, r, 5)
                        }
                        0xbb => {
                            let i = u16at!(1);
                            let c = K::from_raw(*data.add(i as usize));
                            if *tags.add(i as usize) == tag::CLASS_R && c.state == State::Initialized && c.flags.0 & 0x600 == 0 && c.object_bytes <= t.limit - t.top {
                                let r = Ref(t.top);
                                t.top += c.object_bytes;
                                *r.header() = c.0;
                                push!(r.v());
                                next!(3)
                            }
                            (*fr).ip = ip;
                            let r = ok!(rt::new_instance(k, i));
                            push!(r.v());
                            next!(3)
                        }
                        op @ (0xbc | 0xbd) => {
                            (*fr).ip = ip;
                            let c = if op == 0xbc { prim_array_class(Kind::from_atype(u8at!(1) as u8)) } else { array_class_of(ok!(resolve_class(k, u16at!(1)))) };
                            let r = rt::new_array_(c, int!(1));
                            if r == 0 {
                                break 'throw;
                            }
                            put!(1, Ref(r as u32), if op == 0xbc { 2 } else { 3 })
                        }
                        0xbe => {
                            let r = reference!(1);
                            if r.is_null() {
                                npe!();
                            }
                            put!(1, r.len() as i32, 1)
                        }
                        0xbf => {
                            let r = reference!(1);
                            if r.is_null() {
                                npe!();
                            }
                            (*fr).ip = ip;
                            t.exception = r;
                            break 'throw;
                        }
                        op @ (0xc0 | 0xc1) => {
                            if reference!(1).is_null() {
                                next!(3)
                            }
                            let i = u16at!(1);
                            let c = if *tags.add(i as usize) == tag::CLASS_R {
                                K::from_raw(*data.add(i as usize))
                            } else {
                                (*fr).ip = ip;
                                ok!(resolve_class(k, i))
                            };
                            let r = reference!(1);
                            let is = is_assignable(r.klass(), c);
                            if op == 0xc1 {
                                put!(1, is, 3)
                            }
                            if !is {
                                (*fr).ip = ip;
                                cast_error(r, c);
                                break 'throw;
                            }
                            next!(3)
                        }
                        op @ (0xc2 | 0xc3) => {
                            let r = reference!(1);
                            if r.is_null() {
                                npe!();
                            }
                            (*fr).ip = ip;
                            ok!(if op == 0xc2 { threads::enter(r) } else { threads::exit(r) });
                            sp = sp.sub(1);
                            next!(1)
                        }
                        0xc4 => {
                            let l = base.add(u16at!(2) as usize);
                            match *ip.add(1) {
                                0x15 | 0x17 | 0x19 => { push!(*l); next!(4) }
                                0x16 | 0x18 => put2!(0, *l, 4),
                                0x36 | 0x38 | 0x3a => { sp = sp.sub(1); *l = *sp; next!(4) }
                                0x37 | 0x39 => { sp = sp.sub(2); *l = *sp; next!(4) }
                                _ => { *l = (*l as i32).wrapping_add(u16at!(4) as i16 as i32).v(); next!(6) }
                            }
                        }
                        0xc5 => {
                            (*fr).ip = ip;
                            let c = ok!(resolve_class(k, u16at!(1)));
                            let n = u8at!(3);
                            let counts: Vec<i32> = (0..n).map(|i| *sp.sub(n - i) as i32).collect();
                            let r = rt::multi_new_array(c, n as u32, counts.as_ptr());
                            if r == 0 {
                                break 'throw;
                            }
                            put!(n, Ref(r as u32), 4)
                        }
                        _ => {
                            (*fr).ip = ip;
                            rt::verify_error(m);
                            break 'throw;
                        }
                    }
                }
            }
            // An exception is pending. The operands are gone; the locals
            // have to survive the search, which can load classes.
            (*fr).top = bottom;
            ip = (*fr).ip;
            match find_handler(m, ip.offset_from(code) as usize) {
                Some(h) => {
                    *bottom = t.exception.v();
                    t.exception = Ref::NULL;
                    sp = bottom.add(1);
                    ip = code.add(h.handler as usize);
                    (*fr).ip = ip;
                    (*fr).top = NO_TOP;
                }
                None => break 'run 0,
            }
        };

        let mut result = result;
        if !(*fr).lock.is_null() {
            (*fr).top = base;
            let h = (m.ret == Kind::Ref && t.exception.is_null()).then(|| handle(Ref(result as u32)));
            rt::unlock((*fr).lock);
            if let Some(h) = h {
                result = h.get().v();
            }
        }
        t.slots = saved;
        t.frames = (*fr).prev;
        result
    }
}
