//! The execution engine. There is no interpreter: a method is compiled by
//! Cranelift when it is first called.
//!
//! Every method has an `entry` address. It starts as a small stub that
//! compiles the method, updates `entry` and continues in the new code, so
//! callers never check whether a method is compiled.
//!
//! Compiled methods take and return Java values in the platform's C calling
//! convention (int, reference: 32 bits). One register always holds the
//! current `Thread`. After a call, a nonzero `Thread::exception` means the
//! callee threw.
use crate::arena;
use crate::rt;
use crate::stack::{Blob, Site};
use crate::types::*;
use crate::vm::*;
use cranelift_codegen::Context;
use cranelift_codegen::binemit::Reloc;
use cranelift_codegen::control::ControlPlane;
use cranelift_codegen::ir::{self, AbiParam, InstBuilder, MemFlagsData, SourceLoc, UserFuncName, types as ty};
use cranelift_codegen::isa::{CallConv, OwnedTargetIsa};
use cranelift_codegen::settings::{self, Configurable};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use rustc_hash::FxHashMap;
use std::time::Instant;

pub struct Jit {
    isa: OwnedTargetIsa,
    ctx: Option<Box<(Context, FunctionBuilderContext)>>,
    /// All compiled code, by address.
    pub blobs: Vec<Blob>,
    thunks: FxHashMap<Vec<u8>, usize>,
    /// Jumps to `jvm_compile`; near the stubs, which reach it directly.
    common_stub: usize,
    pub stats: Stats,
    pub log: bool,
    pub verbose: bool,
}

#[derive(Default)]
pub struct Stats {
    pub methods: usize,
    pub bytecodes: usize,
    pub code_bytes: usize,
    pub build_ns: u64,
    pub compile_ns: u64,
}

pub const MEM: MemFlagsData = MemFlagsData::new().with_notrap();

fn make_isa(opt: &str, regalloc: &str) -> OwnedTargetIsa {
    let mut b = settings::builder();
    let mut set = |k: &str, v: &str| b.set(k, v).unwrap();
    set("opt_level", opt);
    set("regalloc_algorithm", regalloc);
    set("enable_pinned_reg", "true");
    set("preserve_frame_pointers", "true");
    set("unwind_info", "false");
    set("is_pic", "false");
    set("enable_probestack", "false");
    set("enable_heap_access_spectre_mitigation", "false");
    set("enable_table_access_spectre_mitigation", "false");
    set("enable_verifier", if cfg!(debug_assertions) { "true" } else { "false" });
    cranelift_native::builder().expect("supported CPU").finish(settings::Flags::new(b)).unwrap()
}

impl Jit {
    pub fn new() -> Jit {
        let common = arena::alloc_code(16);
        // mov r11, jvm_compile; jmp r11
        let mut c = vec![0x49, 0xbb];
        c.extend_from_slice(&(jvm_compile as *const () as usize as u64).to_le_bytes());
        c.extend_from_slice(&[0x41, 0xff, 0xe3]);
        unsafe { std::ptr::copy_nonoverlapping(c.as_ptr(), common as *mut u8, c.len()) };
        let env = |k: &str, d: &str| std::env::var(k).unwrap_or(d.into());
        Jit {
            isa: make_isa(&env("JVM_OPT", "none"), &env("JVM_RA", "single_pass")),
            ctx: Some(Box::new((Context::new(), FunctionBuilderContext::new()))),
            blobs: vec![],
            thunks: FxHashMap::default(),
            common_stub: common,
            stats: Stats::default(),
            log: std::env::var_os("JVM_LOGJIT").is_some(),
            verbose: false,
        }
    }
}

// ------------------------------------------------------------- entry code

unsafe extern "C" {
    /// Calls `thunk(entry, args)` with the thread register set.
    fn jvm_enter(thunk: usize, entry: usize, args: *const u64, t: *mut Thread) -> u64;
    fn jvm_compile();
}

#[cfg(target_arch = "x86_64")]
std::arch::global_asm!(
    ".globl jvm_enter",
    "jvm_enter:",
    "push rbp",
    "mov rbp, rsp",
    "push r15",
    "push rbx",
    "mov r15, rcx",
    "mov rax, rdi",
    "mov rdi, rsi",
    "mov rsi, rdx",
    "call rax",
    "pop rbx",
    "pop r15",
    "pop rbp",
    "ret",
    // A method's stub put its Method in eax; the arguments are in place.
    ".globl jvm_compile",
    "jvm_compile:",
    "push rbp",
    "mov rbp, rsp",
    "push rdi",
    "push rsi",
    "push rdx",
    "push rcx",
    "push r8",
    "push r9",
    "sub rsp, 64",
    "movsd [rsp], xmm0",
    "movsd [rsp+8], xmm1",
    "movsd [rsp+16], xmm2",
    "movsd [rsp+24], xmm3",
    "movsd [rsp+32], xmm4",
    "movsd [rsp+40], xmm5",
    "movsd [rsp+48], xmm6",
    "movsd [rsp+56], xmm7",
    "mov edi, eax",
    "call {compile}",
    "movsd xmm0, [rsp]",
    "movsd xmm1, [rsp+8]",
    "movsd xmm2, [rsp+16]",
    "movsd xmm3, [rsp+24]",
    "movsd xmm4, [rsp+32]",
    "movsd xmm5, [rsp+40]",
    "movsd xmm6, [rsp+48]",
    "movsd xmm7, [rsp+56]",
    "add rsp, 64",
    "pop r9",
    "pop r8",
    "pop rcx",
    "pop rdx",
    "pop rsi",
    "pop rdi",
    "pop rbp",
    "jmp rax",
    compile = sym compile_entry,
);

/// Gives each new method a stub: `mov eax, method; jmp common_stub`.
pub fn make_stubs(ms: &mut [Method]) {
    const N: usize = 10;
    let base = arena::alloc_code(ms.len() * N);
    for (i, m) in ms.iter_mut().enumerate() {
        let a = base + i * N;
        let rel = (vm().jit.common_stub as i64 - (a + N) as i64) as i32;
        unsafe {
            let p = a as *mut u8;
            *p = 0xb8;
            (p.add(1) as *mut u32).write_unaligned(m as *const _ as usize as u32);
            *p.add(5) = 0xe9;
            (p.add(6) as *mut i32).write_unaligned(rel);
        }
        m.entry = a;
    }
}

extern "C" fn compile_entry(m: M) -> usize {
    if !m.compiled {
        compile(m);
    }
    m.entry
}

/// Runs `m` with raw argument slots.
pub fn call_java(mut m: M, args: &[u64]) -> R<u64> {
    let t = cur();
    let here = &t as *const _ as usize;
    if here < t.stack_limit {
        return Err(rt::stack_overflow());
    }
    debug_assert!(t.exception.is_null(), "calling {} with an exception pending", *m);
    if m.thunk == 0 {
        m.thunk = thunk_for(m);
    }
    let r = unsafe { jvm_enter(m.thunk, m.entry, args.as_ptr(), t.ptr()) };
    if t.exception.is_null() { Ok(r) } else { Err(Throw) }
}

// ------------------------------------------------------------- types

/// A value's type in compiled code.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Hash)]
#[repr(u8)]
pub enum Ty {
    I,
    J,
    F,
    D,
    L,
    /// A jsr return address; known at compile time, so it has no value.
    Ret,
}
impl Ty {
    pub fn of(k: Kind) -> Ty {
        match k {
            Kind::Long => Ty::J,
            Kind::Float => Ty::F,
            Kind::Double => Ty::D,
            Kind::Ref => Ty::L,
            _ => Ty::I,
        }
    }
    pub fn ir(self) -> ir::Type {
        match self {
            Ty::J => ty::I64,
            Ty::F => ty::F32,
            Ty::D => ty::F64,
            _ => ty::I32,
        }
    }
    pub fn wide(self) -> bool {
        matches!(self, Ty::J | Ty::D)
    }
}

/// Argument types of `m`, `this` included.
pub fn arg_types(m: M) -> Vec<Ty> {
    let mut v = Vec::with_capacity(m.argc as usize);
    if !m.is_static() {
        v.push(Ty::L);
    }
    v.extend(param_kinds(m.desc.get()).map(Ty::of));
    v
}

pub fn java_sig(args: &[Ty], ret: Kind) -> ir::Signature {
    let mut s = ir::Signature::new(CallConv::SystemV);
    s.params.extend(args.iter().map(|a| AbiParam::new(a.ir())));
    if ret != Kind::Void {
        s.returns.push(AbiParam::new(Ty::of(ret).ir()));
    }
    s
}

// ------------------------------------------------------------- compiling

/// Builds a function with `build` and installs its code.
fn generate(sig: ir::Signature, method: Option<M>, build: impl FnOnce(FunctionBuilder)) -> usize {
    let j = &mut vm().jit;
    let mut c = j.ctx.take().expect("compilation is not reentrant");
    let (ctx, fctx) = &mut *c;
    ctx.clear();
    ctx.func.name = UserFuncName::user(0, 0);
    ctx.func.signature = sig;
    let t0 = Instant::now();
    build(FunctionBuilder::new(&mut ctx.func, fctx));
    let t1 = Instant::now();
    if j.log && std::env::var("JVM_LOGJIT").is_ok_and(|v| method.is_some_and(|m| m.to_string().contains(&v)) && v.len() > 1) {
        eprintln!("{}\n{}", *method.unwrap(), ctx.func.display());
        ctx.set_disasm(true);
    } else {
        ctx.set_disasm(false);
    }
    if let Err(e) = ctx.compile(&*j.isa, &mut ControlPlane::default()) {
        let e = format!("{:?}", e.inner);
        eprintln!("{}", ctx.func.display());
        panic!("compiling {}: {e}", method.map_or("thunk".into(), |m| m.to_string()));
    }
    let cc = ctx.compiled_code().unwrap();
    if let Some(d) = &cc.vcode {
        eprintln!("{d}");
    }
    let buf = &cc.buffer;
    let code = buf.data();
    let at = arena::alloc_code(code.len());
    unsafe { std::ptr::copy_nonoverlapping(code.as_ptr(), at as *mut u8, code.len()) };
    for r in buf.relocs() {
        panic!("unexpected relocation {:?} in compiled code", r.kind as Reloc);
    }
    // One record per call instruction.
    let locs = buf.get_srclocs_sorted();
    let mut maps = buf.user_stack_maps().iter().peekable();
    let frame = buf.frame_layout().map_or(0, |l| l.frame_to_fp_offset);
    let mut slots = vec![];
    let mut li = 0;
    let sites: Vec<Site> = buf
        .call_sites()
        .map(|s| {
            let last = s.ret_addr - 1;
            while li < locs.len() && locs[li].end <= last {
                li += 1;
            }
            let pc = locs.get(li).filter(|l| l.start <= last).map_or(0, |l| l.loc.as_abs().bits().saturating_sub(1));
            let first = slots.len() as u32;
            while maps.peek().is_some_and(|m| m.0 < s.ret_addr) {
                maps.next();
            }
            if maps.peek().is_some_and(|m| m.0 == s.ret_addr) {
                slots.extend(maps.next().unwrap().2.entries().map(|(_, off)| off));
            }
            Site { ret: s.ret_addr, pc, first, count: slots.len() as u32 - first }
        })
        .collect();
    let len = code.len() as u32;
    j.blobs.push(Blob { start: at, len, frame, method, sites: sites.into(), slots: slots.into() });
    j.stats.methods += method.is_some() as usize;
    j.stats.code_bytes += code.len();
    j.stats.build_ns += (t1 - t0).as_nanos() as u64;
    j.stats.compile_ns += t1.elapsed().as_nanos() as u64;
    if j.log {
        if let Some(m) = method {
            eprintln!("[jit {} bytecodes -> {len} bytes, {} us: {}]", m.code.len(), t0.elapsed().as_micros(), *m);
        }
    }
    j.ctx = Some(c);
    at
}

/// The source location of bytecode index `pc`.
pub fn loc(pc: u32) -> SourceLoc {
    SourceLoc::new(pc + 1)
}

pub fn compile(mut m: M) {
    let args = arg_types(m);
    let sig = java_sig(&args, m.ret);
    vm().jit.stats.bytecodes += m.code.len();
    let at = if m.poly != Poly::None {
        generate(sig, Some(m), |b| poly_body(b, m, &args))
    } else if m.flags.is_abstract() {
        generate(sig, Some(m), |mut b| {
            let (t, _) = start(&mut b);
            let mv = b.ins().iconst(ty::I32, m.0 as i64);
            call_helper(&mut b, t, rt::H::Abstract, &[mv]);
            zero_return(&mut b, m.ret);
            b.seal_all_blocks();
            finalize(b);
        })
    } else if m.native.is_some() || m.flags.is_native() {
        generate(sig, Some(m), |b| native_body(b, m, &args))
    } else {
        generate(sig, Some(m), |b| crate::translate::translate(b, m, &args))
    };
    m.entry = at;
    m.compiled = true;
}

/// Calls runtime helper `h` through the thread's helper table.
pub fn call_helper(b: &mut FunctionBuilder, t: ir::Value, h: rt::H, args: &[ir::Value]) -> ir::Inst {
    let (params, ret) = h.sig();
    let mut s = ir::Signature::new(CallConv::SystemV);
    s.params.extend(params.iter().map(|&p| AbiParam::new(p)));
    s.returns.extend(ret.iter().map(|&p| AbiParam::new(p)));
    let sig = b.import_signature(s);
    let f = b.ins().load(ty::I64, MEM.with_can_move(true), t, (std::mem::offset_of!(Thread, helpers) + 8 * h as usize) as i32);
    b.ins().call_indirect(sig, f, args)
}

fn start(b: &mut FunctionBuilder) -> (ir::Value, Vec<ir::Value>) {
    let e = b.create_block();
    b.append_block_params_for_function_params(e);
    b.switch_to_block(e);
    b.set_srcloc(loc(0));
    let t = b.ins().get_pinned_reg(ty::I64);
    (t, b.block_params(e).to_vec())
}

/// A native method: its arguments go to an array on the stack, where they
/// are GC roots.
fn native_body(mut b: FunctionBuilder, m: M, args: &[Ty]) {
    let (t, vals) = start(&mut b);
    let slot = b.create_sized_stack_slot(ir::StackSlotData::new(ir::StackSlotKind::ExplicitSlot, 8 * args.len().max(1) as u32, 3));
    for (i, (&v, a)) in vals.iter().zip(args).enumerate() {
        let v = if a.ir() == ty::I32 { b.ins().uextend(ty::I64, v) } else { v };
        b.ins().stack_store(ty::I64, v, slot, 8 * i as i32);
    }
    let mv = b.ins().iconst(ty::I32, m.0 as i64);
    let p = b.ins().stack_addr(ty::I64, slot, 0);
    let call = call_helper(&mut b, t, rt::H::Native, &[mv, p]);
    for (i, a) in args.iter().enumerate() {
        if *a == Ty::L {
            b.func.dfg.append_user_stack_map_entry(call, ir::UserStackMapEntry { ty: ty::I32, slot, offset: 8 * i as u32 });
        }
    }
    let r = b.inst_results(call)[0];
    ret_raw(&mut b, r, m.ret);
    b.seal_all_blocks();
    let fc = vm().jit.isa.frontend_config();
    b.finalize(fc);
}

fn ret_raw(b: &mut FunctionBuilder, r: ir::Value, ret: Kind) {
    let v = match ret {
        Kind::Void => {
            b.ins().return_(&[]);
            return;
        }
        Kind::Long => r,
        Kind::Double => b.ins().bitcast(ty::F64, MemFlagsData::new(), r),
        Kind::Float => {
            let x = b.ins().ireduce(ty::I32, r);
            b.ins().bitcast(ty::F32, MemFlagsData::new(), x)
        }
        _ => b.ins().ireduce(ty::I32, r),
    };
    b.ins().return_(&[v]);
}

/// The signature-polymorphic methods: find the real target, then pass the
/// arguments on (see invoke.rs).
fn poly_body(mut b: FunctionBuilder, m: M, args: &[Ty]) {
    let (t, mut vals) = start(&mut b);
    for (&v, a) in vals.iter().zip(args) {
        if *a == Ty::L {
            b.declare_value_needs_stack_map(v);
        }
    }
    let mut args = args.to_vec();
    let field = |b: &mut FunctionBuilder, r: ir::Value, off: u32| {
        let a = b.ins().uextend(ty::I64, r);
        b.ins().load(ty::I32, MEM, a, off as i32)
    };
    let o = &vm().jli;
    let target = match m.poly {
        Poly::Linked => {
            // Target and appendix are fixed: the appendix goes last.
            let link = crate::invoke::poly_link(m);
            if let Some(cell) = link.appendix {
                let a = b.ins().iconst(ty::I64, cell.0 as i64);
                vals.push(b.ins().load(ty::I32, MEM, a, 0));
                args.push(Ty::L);
            }
            b.ins().iconst(ty::I32, link.target.0 as i64)
        }
        Poly::InvokeBasic => {
            let null = b.create_block();
            let ok = b.create_block();
            b.ins().brif(vals[0], ok, &[], null, &[]);
            b.switch_to_block(null);
            let pc = b.ins().iconst(ty::I32, 0);
            call_helper(&mut b, t, rt::H::ThrowNpe, &[pc]);
            zero_return(&mut b, m.ret);
            b.switch_to_block(ok);
            let form = field(&mut b, vals[0], o.mh_form);
            let mn = field(&mut b, form, o.lf_vmentry);
            field(&mut b, mn, vm().wk.mn_vmtarget)
        }
        _ => {
            // linkTo*: the MemberName is the last argument.
            let mn = vals.pop().unwrap();
            args.pop();
            let recv = if m.poly == Poly::LinkStatic { b.ins().iconst(ty::I32, 0) } else { vals[0] };
            let kind = b.ins().iconst(ty::I32, m.poly as i64);
            let c = call_helper(&mut b, t, rt::H::LinkTo, &[kind, recv, mn]);
            let target = b.inst_results(c)[0];
            let fail = b.create_block();
            let ok = b.create_block();
            b.ins().brif(target, ok, &[], fail, &[]);
            b.switch_to_block(fail);
            zero_return(&mut b, m.ret);
            b.switch_to_block(ok);
            target
        }
    };
    let sig = b.import_signature(java_sig(&args, m.ret));
    let a = b.ins().uextend(ty::I64, target);
    let entry = b.ins().load(ty::I64, MEM, a, 0);
    let c = b.ins().call_indirect(sig, entry, &vals);
    let r = b.inst_results(c).to_vec();
    b.ins().return_(&r);
    b.seal_all_blocks();
    let fc = vm().jit.isa.frontend_config();
    b.finalize(fc);
}

/// Returns some value, after a throw.
pub fn zero_return(b: &mut FunctionBuilder, ret: Kind) {
    let v = match Ty::of(ret) {
        _ if ret == Kind::Void => {
            b.ins().return_(&[]);
            return;
        }
        Ty::F => b.ins().f32const(0.0),
        Ty::D => b.ins().f64const(0.0),
        t => b.ins().iconst(t.ir(), 0),
    };
    b.ins().return_(&[v]);
}

pub fn finalize(b: FunctionBuilder) {
    b.finalize(vm().jit.isa.frontend_config());
}

/// The code that loads raw argument slots and calls a method of `m`'s
/// signature, shared by all methods with the same types.
fn thunk_for(m: M) -> usize {
    let args = arg_types(m);
    let mut key: Vec<u8> = args.iter().map(|a| a.ir().index() as u8).collect();
    key.push(if m.ret == Kind::Void { 0 } else { Ty::of(m.ret) as u8 + 1 });
    if let Some(&t) = vm().jit.thunks.get(&key) {
        return t;
    }
    let mut sig = ir::Signature::new(CallConv::SystemV);
    sig.params.extend([AbiParam::new(ty::I64); 2]);
    sig.returns.push(AbiParam::new(ty::I64));
    let at = generate(sig, None, |mut b| {
        let (_, p) = start(&mut b);
        let vals: Vec<_> = args.iter().enumerate().map(|(i, a)| b.ins().load(a.ir(), MEM, p[1], 8 * i as i32)).collect();
        let sig = b.import_signature(java_sig(&args, m.ret));
        let c = b.ins().call_indirect(sig, p[0], &vals);
        let r = b.inst_results(c).first().copied();
        let v = match (m.ret, r) {
            (Kind::Void, _) | (_, None) => b.ins().iconst(ty::I64, 0),
            (Kind::Long, Some(r)) => r,
            (Kind::Double, Some(r)) => b.ins().bitcast(ty::I64, MemFlagsData::new(), r),
            (Kind::Float, Some(r)) => {
                let x = b.ins().bitcast(ty::I32, MemFlagsData::new(), r);
                b.ins().uextend(ty::I64, x)
            }
            (_, Some(r)) => b.ins().uextend(ty::I64, r),
        };
        b.ins().return_(&[v]);
        b.seal_all_blocks();
        finalize(b);
    });
    vm().jit.thunks.insert(key, at);
    at
}
