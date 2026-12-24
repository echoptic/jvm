//! Compiling methods with Cranelift.
//!
//! Every method has an `entry` address, which compiled code calls without
//! knowing whether the method is compiled. It starts as a small stub that
//! enters the interpreter.
//!
//! Compiled methods take and return Java values in the platform's C calling
//! convention (int, reference: 32 bits). One register always holds the
//! current `Thread`. After a call, a nonzero `Thread::exception` means the
//! callee threw.
//!
//! Turning bytecode into Cranelift's IR reads the VM's data, so the thread
//! that wants a method compiled does it. The larger part of the work, from
//! IR to machine code, needs nothing of the VM and goes to a thread of its
//! own. Meanwhile the method stays interpreted; its next call after that
//! installs the code.
use crate::arena;
use crate::inline::{self, Builtin};
use crate::interp::Tier;
use crate::rt;
use crate::spill::{self, Refs};
use crate::stack::{Blob, Scope, Site};
use crate::types::*;
use crate::vm::*;
use cranelift_codegen::Context;
use cranelift_codegen::{MachReloc, RelocTarget};
use cranelift_codegen::binemit::Reloc;
use cranelift_codegen::control::ControlPlane;
use cranelift_codegen::ir::{self, AbiParam, ExternalName, InstBuilder, MemFlagsData, SourceLoc, UserFuncName, types as ty};
use cranelift_codegen::isa::{CallConv, OwnedTargetIsa};
use cranelift_codegen::settings::{self, Configurable};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use rustc_hash::FxHashMap;
use std::collections::VecDeque;
use std::mem::take;
use std::sync::mpsc::{Receiver, Sender, channel};
use std::time::Instant;

pub struct Jit {
    isa: OwnedTargetIsa,
    /// None while in use.
    builder: Option<Box<FunctionBuilderContext>>,
    /// Finished jobs, whose memory the next ones use.
    spare: Vec<Box<Job>>,
    compiler: Option<Compiler>,
    /// Compile in the background, if there is a processor for it.
    pub background: bool,
    /// All compiled code, by address.
    pub blobs: Vec<Blob>,
    /// Code of loops that were hot while interpreted; None: not ready.
    loops: FxHashMap<(M, usize), Option<usize>>,
    /// Calls, and calls and iterations, before a method or loop is compiled.
    pub call_limit: u32,
    pub loop_limit: u32,
    /// Jumps to `jvm_interpret`; near the stubs, which reach it directly.
    common_stub: usize,
    pub stats: Stats,
    pub log: bool,
    /// JVM_PERFMAP: /tmp/perf-<pid>.map, where `perf` looks up symbols.
    perf_map: Option<std::fs::File>,
    pub verbose: bool,
    /// See inline.rs.
    pub inlining: bool,
    /// The processor rounds floating point numbers itself.
    pub rounds: bool,
}

#[derive(Default)]
pub struct Stats {
    pub methods: usize,
    pub loops: usize,
    /// Calls that the callee's code replaced, and those of them that test
    /// for overriding.
    pub inlined: usize,
    pub guarded: usize,
    pub bytecodes: usize,
    pub code_bytes: usize,
    pub build_ns: u64,
    pub compile_ns: u64,
}

/// Memory that no other kind of access below is about: frames.
pub const MEM: MemFlagsData = MemFlagsData::new().with_notrap();
/// Compiled code uses memory for things that cannot be in the same place. A
/// store of one kind does not change what is known about the others.
const REGIONS: [&str; 4] = ["VM data", "fields", "elements", "fixed"];
fn region(i: u32) -> MemFlagsData {
    MEM.with_alias_region(Some(ir::AliasRegion::from_u32(i)))
}
pub fn vm_data() -> MemFlagsData {
    region(0)
}
pub fn java() -> MemFlagsData {
    region(1)
}
pub fn elements() -> MemFlagsData {
    region(2)
}
/// What never changes: an object's class and length, and most of a class.
/// The address must be good, so this does not go before a test for null.
pub fn fixed() -> MemFlagsData {
    region(3).with_readonly(true)
}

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
        // mov r11, jvm_interpret; jmp r11
        let mut c = vec![0x49, 0xbb];
        c.extend_from_slice(&(jvm_interpret as *const () as usize as u64).to_le_bytes());
        c.extend_from_slice(&[0x41, 0xff, 0xe3]);
        unsafe { std::ptr::copy_nonoverlapping(c.as_ptr(), common as *mut u8, c.len()) };
        let env = |k: &str, d: &str| std::env::var(k).unwrap_or(d.into());
        let isa = make_isa(&env("JVM_OPT", "none"), &env("JVM_RA", "backtracking"));
        let rounds = !cfg!(target_arch = "x86_64") || isa.isa_flags().iter().any(|f| f.name == "has_sse41" && f.as_bool() == Some(true));
        Jit {
            isa,
            rounds,
            builder: Some(Box::default()),
            spare: vec![],
            compiler: None,
            background: std::thread::available_parallelism().is_ok_and(|n| n.get() > 1),
            blobs: vec![],
            loops: FxHashMap::default(),
            call_limit: 1000,
            loop_limit: 10000,
            common_stub: common,
            stats: Stats::default(),
            log: std::env::var_os("JVM_LOGJIT").is_some(),
            perf_map: std::env::var_os("JVM_PERFMAP").and_then(|_| std::fs::File::create(format!("/tmp/perf-{}.map", std::process::id())).ok()),
            verbose: false,
            inlining: true,
        }
    }
}

// ------------------------------------------------------------- entry code

/// What compiled code returned, wherever its type puts it.
#[repr(C)]
pub struct Ret {
    pub int: u64,
    pub float: f64,
}

unsafe extern "C" {
    /// Calls compiled code: `ints` are 6 integer registers' values,
    /// `floats` 8 floating point registers' (null: none are needed), and
    /// `stack` the `n` further arguments.
    pub fn jvm_call(entry: usize, ints: *const u64, t: usize, floats: *const u64, stack: *const u64, n: usize) -> Ret;
    fn jvm_interpret();
}

#[cfg(target_arch = "x86_64")]
std::arch::global_asm!(
    ".globl jvm_call",
    "jvm_call:",
    "push rbp",
    "mov rbp, rsp",
    "push r15",
    "push rbx",
    "mov r15, rdx",
    "mov rax, rdi",
    "mov r10, rsi",
    "test rcx, rcx",
    "jz 3f",
    "movsd xmm0, [rcx]",
    "movsd xmm1, [rcx+8]",
    "movsd xmm2, [rcx+16]",
    "movsd xmm3, [rcx+24]",
    "movsd xmm4, [rcx+32]",
    "movsd xmm5, [rcx+40]",
    "movsd xmm6, [rcx+48]",
    "movsd xmm7, [rcx+56]",
    "test r9, r9",
    "jz 3f",
    "mov r11, r9",
    "and r11, 1",
    "shl r11, 3",
    "sub rsp, r11",
    "2:",
    "push qword ptr [r8+8*r9-8]",
    "dec r9",
    "jnz 2b",
    "3:",
    "mov rdi, [r10]",
    "mov rsi, [r10+8]",
    "mov rdx, [r10+16]",
    "mov rcx, [r10+24]",
    "mov r8, [r10+32]",
    "mov r9, [r10+40]",
    "call rax",
    "lea rsp, [rbp-16]",
    "pop rbx",
    "pop r15",
    "pop rbp",
    "ret",
    // A method's stub put its Method in eax; the arguments are in place.
    ".globl jvm_interpret",
    "jvm_interpret:",
    "push rbp",
    "mov rbp, rsp",
    "push r9",
    "push r8",
    "push rcx",
    "push rdx",
    "push rsi",
    "push rdi",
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
    "mov rsi, rsp",
    "lea rdx, [rbp+16]",
    "call {interpret}",
    "movq xmm0, rax",
    "mov rsp, rbp",
    "pop rbp",
    "ret",
    interpret = sym crate::interp::from_compiled,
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

/// Makes the stub of `m` go to its `code`, for calls that go to the stub.
fn redirect(stub: usize, m: M, code: usize) {
    if !DIRECT {
        return;
    }
    let p = stub as *mut u8;
    unsafe {
        if *p == 0xb8 && (p.add(1) as *const u32).read_unaligned() == m.0 {
            // jmp code
            *p = 0xe9;
            (p.add(1) as *mut i32).write_unaligned((code as i64 - (stub + 5) as i64) as i32);
        }
    }
}
/// Do calls of a known method go there directly? Elsewhere, code can be too
/// far away for that.
pub const DIRECT: bool = cfg!(target_arch = "x86_64");
/// The target of a direct call from a function to its own start.
pub const ITSELF: u32 = u32::MAX;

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
            // An address of 32 bits, extended with zeros.
            Ty::J | Ty::L => ty::I64,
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

/// A function on its way from IR to machine code. It has no pointers to the
/// VM's data, so that any thread can work on it.
struct Job {
    ctx: Context,
    refs: Refs,
    /// Print it.
    log: bool,
    sites: Vec<Site>,
    slots: Vec<u32>,
    /// Direct calls: where the distance goes, and the target's place in the
    /// code region.
    calls: Vec<(u32, u32)>,
    /// `Blob::frame`.
    frame: u32,
    compile_ns: u64,
}
/// What a job is for.
struct Purpose {
    method: M,
    /// Set if this is not all of `method`, but its loop here.
    at_loop: Option<usize>,
    scopes: Vec<Scope>,
    build_ns: u64,
}

/// The thread that compiles in the background.
struct Compiler {
    jobs: Sender<Box<Job>>,
    finished: Receiver<Box<Job>>,
    /// Of the jobs sent and not yet received back, which come in order.
    pending: VecDeque<Purpose>,
}
/// Jobs that may be pending: a full queue makes methods stay interpreted a
/// little longer, instead of using more memory.
const MAX_PENDING: usize = 8;
const MAX_SPARE: usize = 2;

impl Compiler {
    fn start(isa: OwnedTargetIsa) -> Option<Compiler> {
        let (jobs, todo) = channel::<Box<Job>>();
        let (done, finished) = channel();
        let work = move || {
            for mut job in todo {
                job.compile(&isa);
                if done.send(job).is_err() {
                    break;
                }
            }
        };
        std::thread::Builder::new().name("JIT compiler".into()).spawn(work).ok()?;
        Some(Compiler { jobs, finished, pending: VecDeque::new() })
    }
}

/// Builds a function's IR with `build`.
fn prepare(sig: ir::Signature, method: M, at_loop: Option<usize>, build: impl for<'a> FnOnce(FunctionBuilder<'a>, &'a mut Refs) -> Vec<Scope>) -> (Box<Job>, Purpose) {
    let t0 = Instant::now();
    let j = &mut vm().jit;
    let mut builder = j.builder.take().expect("compilation is not reentrant");
    let mut job = j.spare.pop().unwrap_or_else(|| Box::new(Job { ctx: Context::new(), refs: Refs::default(), log: false, sites: vec![], slots: vec![], calls: vec![], frame: 0, compile_ns: 0 }));
    job.ctx.clear();
    job.ctx.func.name = UserFuncName::testcase(method.to_string());
    job.ctx.func.signature = sig;
    for (i, name) in REGIONS.into_iter().enumerate() {
        job.ctx.func.dfg.alias_regions.insert(ir::AliasRegionData { user_id: i as u32, description: name.into() });
    }
    job.refs.values.clear();
    job.refs.leaves.clear();
    let scopes = build(FunctionBuilder::new(&mut job.ctx.func, &mut builder), &mut job.refs);
    let j = &mut vm().jit;
    j.builder = Some(builder);
    job.log = j.log && std::env::var("JVM_LOGJIT").is_ok_and(|v| v.len() > 1 && method.to_string().contains(&v));
    job.ctx.set_disasm(job.log);
    (job, Purpose { method, at_loop, scopes, build_ns: t0.elapsed().as_nanos() as u64 })
}

impl Job {
    /// Makes machine code of the IR. This does not touch the VM.
    fn compile(&mut self, isa: &OwnedTargetIsa) {
        let t0 = Instant::now();
        let ctx = &mut self.ctx;
        // What does not change in a loop should not be seen as new in every
        // round.
        ctx.compute_cfg();
        ctx.compute_domtree();
        ctx.eliminate_unreachable_code(&**isa).and_then(|()| ctx.remove_constant_phis(&**isa)).expect("valid IR");
        spill::run(&mut ctx.func, &self.refs);
        if self.log {
            eprintln!("{}", ctx.func.display());
        }
        if let Err(e) = ctx.compile(&**isa, &mut ControlPlane::default()) {
            let e = format!("{:?}", e.inner);
            eprintln!("{}", ctx.func.display());
            panic!("compiling {}: {e}", ctx.func.name);
        }
        let cc = ctx.compiled_code().unwrap();
        if let Some(d) = &cc.vcode {
            eprintln!("{d}");
        }
        let buf = &cc.buffer;
        let names = ctx.func.params.user_named_funcs();
        let call = |r: &MachReloc| match (r.kind, r.target.clone()) {
            (Reloc::X86CallPCRel4, RelocTarget::ExternalName(ExternalName::User(n))) => (r.offset, names[n].index),
            _ => panic!("unexpected relocation {:?} in compiled code", r.kind),
        };
        self.calls = buf.relocs().iter().map(call).collect();
        // One record per call instruction.
        let locs = buf.get_srclocs_sorted();
        let mut maps = buf.user_stack_maps().iter().peekable();
        self.frame = buf.frame_layout().map_or(0, |l| l.frame_to_fp_offset);
        let mut slots = vec![];
        let mut li = 0;
        self.sites = buf
            .call_sites()
            .map(|s| {
                let last = s.ret_addr - 1;
                while li < locs.len() && locs[li].end <= last {
                    li += 1;
                }
                let at = locs.get(li).filter(|l| l.start <= last).map_or(0, |l| l.loc.as_abs().bits().saturating_sub(1));
                let first = slots.len() as u32;
                while maps.peek().is_some_and(|m| m.0 < s.ret_addr) {
                    maps.next();
                }
                if maps.peek().is_some_and(|m| m.0 == s.ret_addr) {
                    slots.extend(maps.next().unwrap().2.entries().map(|(_, off)| off));
                }
                Site { ret: s.ret_addr, at, first, count: slots.len() as u32 - first }
            })
            .collect();
        self.slots = slots;
        self.compile_ns = t0.elapsed().as_nanos() as u64;
    }
}

/// Makes the code of a finished job runnable.
fn install(mut job: Box<Job>, of: Purpose) -> usize {
    let j = &mut vm().jit;
    let code = job.ctx.compiled_code().unwrap().buffer.data();
    let len = code.len() as u32;
    let start = arena::alloc_code(code.len());
    unsafe { std::ptr::copy_nonoverlapping(code.as_ptr(), start as *mut u8, code.len()) };
    for (at, to) in job.calls.drain(..) {
        let next = start + at as usize + 4;
        let to = if to == ITSELF { start } else { arena::code_at(to) };
        unsafe { ((next - 4) as *mut i32).write_unaligned((to as i64 - next as i64) as i32) };
    }
    let mut m = of.method;
    let (sites, slots) = (take(&mut job.sites).into(), take(&mut job.slots).into());
    j.blobs.push(Blob { start, len, frame: job.frame, method: m, scopes: of.scopes.into(), sites, slots });
    j.stats.methods += 1;
    j.stats.code_bytes += len as usize;
    j.stats.build_ns += of.build_ns;
    j.stats.compile_ns += job.compile_ns;
    if let Some(f) = &mut j.perf_map {
        use std::io::Write;
        let _ = writeln!(f, "{start:x} {len:x} {}", *m);
    }
    if j.log {
        eprintln!("[jit {} bytecodes -> {len} bytes, {} us: {}]", m.code.len(), (of.build_ns + job.compile_ns) / 1000, *m);
    }
    if let Some(pc) = of.at_loop {
        j.loops.insert((m, pc), Some(start));
    } else {
        redirect(m.entry, m, start);
        m.entry = start;
        if matches!(m.tier, Tier::New | Tier::Interpreted | Tier::Queued) {
            m.tier = Tier::Compiled;
        }
    }
    if j.spare.len() < MAX_SPARE {
        j.spare.push(job);
    }
    start
}

/// Compiles and installs a job right away.
fn finish((mut job, of): (Box<Job>, Purpose)) -> usize {
    job.compile(&vm().jit.isa);
    install(job, of)
}

/// Installs what the compiler thread has finished.
pub fn install_finished() {
    while let Some(c) = &mut vm().jit.compiler {
        let Ok(job) = c.finished.try_recv() else { return };
        let of = c.pending.pop_front().unwrap();
        install(job, of);
    }
}

/// Is there a compiler thread that can take a job? Starts it if needed.
fn has_room() -> bool {
    install_finished();
    let j = &mut vm().jit;
    if j.compiler.is_none() {
        j.compiler = Compiler::start(j.isa.clone());
        // Without a thread, everything is compiled right away.
        j.background = j.compiler.is_some();
    }
    j.compiler.as_ref().is_none_or(|c| c.pending.len() < MAX_PENDING)
}
/// Hands `job` to the compiler thread.
fn send((job, of): (Box<Job>, Purpose)) {
    match &mut vm().jit.compiler {
        Some(c) => {
            c.pending.push_back(of);
            c.jobs.send(job).expect("the compiler thread runs forever");
        }
        None => {
            finish((job, of));
        }
    }
}

/// Gets hot `m` compiled, now or in the background. If neither, it asks
/// again soon.
pub fn request(mut m: M) {
    let j = &vm().jit;
    if !j.background || j.call_limit == 0 {
        compile(m);
    } else if has_room() {
        let job = prepare_method(m);
        m.tier = Tier::Queued;
        send(job);
    } else {
        m.heat = j.call_limit - (j.call_limit / 8).max(1);
    }
}

/// The source location of `stack::position` `at`.
pub fn loc(at: u32) -> SourceLoc {
    SourceLoc::new(at + 1)
}

/// Compiles `m` right away.
pub fn compile(m: M) {
    finish(prepare_method(m));
}
fn prepare_method(m: M) -> (Box<Job>, Purpose) {
    let args = arg_types(m);
    let sig = java_sig(&args, m.ret);
    vm().jit.stats.bytecodes += m.code.len();
    prepare(sig, m, None, |mut b, refs| {
        if m.poly != Poly::None {
            poly_body(b, refs, m, &args);
        } else if m.flags.is_abstract() {
            start(&mut b);
            let mv = b.ins().iconst(ty::I32, m.0 as i64);
            call_helper(&mut b, rt::H::Abstract, &[mv]);
            zero_return(&mut b, m.ret);
            b.seal_all_blocks();
            finalize(b);
        } else if m.native.is_some() || m.flags.is_native() {
            native_body(b, refs, m, &args);
        } else {
            return crate::translate::translate(b, refs, m, &args, None);
        }
        vec![]
    })
}

/// Code that takes over an interpreted frame of `m`, given its address, at
/// the loop at `pc`. It returns what the method does. None: not yet, but it
/// is on its way, and `m` asks again soon.
pub fn loop_code(mut m: M, pc: usize) -> Option<usize> {
    install_finished();
    let known = vm().jit.loops.get(&(m, pc)).copied();
    if let Some(Some(code)) = known {
        return Some(code);
    }
    let j = &vm().jit;
    let now = !j.background || j.loop_limit == 0;
    if known.is_none() && (now || has_room()) {
        let from = (pc, crate::flow::state_at(m, pc));
        let mut sig = java_sig(&[], m.ret);
        sig.params.push(AbiParam::new(ty::I64));
        let j = &mut vm().jit;
        j.stats.bytecodes += m.code.len();
        j.stats.loops += 1;
        let job = prepare(sig, m, Some(pc), |b, refs| crate::translate::translate(b, refs, m, &[], Some(from)));
        if now {
            return Some(finish(job));
        }
        vm().jit.loops.insert((m, pc), None);
        send(job);
    }
    let limit = vm().jit.loop_limit;
    m.heat = limit - (limit / 16).max(1);
    None
}

/// Calls runtime helper `h` through the thread's helper table.
pub fn call_helper(b: &mut FunctionBuilder, h: rt::H, args: &[ir::Value]) -> ir::Inst {
    let t = b.ins().get_pinned_reg(ty::I64);
    let (params, ret) = h.sig();
    let mut s = ir::Signature::new(CallConv::SystemV);
    s.params.extend(params.iter().map(|&p| AbiParam::new(p)));
    s.returns.extend(ret.iter().map(|&p| AbiParam::new(p)));
    let sig = b.import_signature(s);
    let f = b.ins().load(ty::I64, fixed().with_can_move(true), t, (std::mem::offset_of!(Thread, helpers) + 8 * h as usize) as i32);
    b.ins().call_indirect(sig, f, args)
}

fn start(b: &mut FunctionBuilder) -> Vec<ir::Value> {
    let e = b.create_block();
    b.append_block_params_for_function_params(e);
    b.switch_to_block(e);
    b.set_srcloc(loc(0));
    b.block_params(e).to_vec()
}

/// A native method: its arguments go to an array on the stack, where they
/// are GC roots.
fn native_body(mut b: FunctionBuilder, refs: &mut Refs, m: M, args: &[Ty]) {
    let vals = start(&mut b);
    // Maps call these for keys of any kind, where the compiler cannot put
    // something better in place of the call.
    match inline::builtin(m) {
        Some(Builtin::StringHash) => {
            let hash = b.ins().load(ty::I32, java(), vals[0], vm().wk.string_hash as i32);
            let (known, unknown) = (b.create_block(), b.create_block());
            b.set_cold_block(unknown);
            b.ins().brif(hash, known, &[], unknown, &[]);
            b.switch_to_block(known);
            b.ins().return_(&[hash]);
            b.switch_to_block(unknown);
        }
        Some(Builtin::StringEquals) => {
            let call = call_helper(&mut b, rt::H::StringEquals, &vals);
            refs.leaves.push(call);
            let same = b.inst_results(call)[0];
            b.ins().return_(&[same]);
            b.seal_all_blocks();
            finalize(b);
            return;
        }
        _ => {}
    }
    let slot = b.create_sized_stack_slot(ir::StackSlotData::new(ir::StackSlotKind::ExplicitSlot, 8 * args.len().max(1) as u32, 3));
    for (i, (&v, a)) in vals.iter().zip(args).enumerate() {
        let v = if a.ir() == ty::I32 { b.ins().uextend(ty::I64, v) } else { v };
        b.ins().stack_store(ty::I64, v, slot, 8 * i as i32);
    }
    let mv = b.ins().iconst(ty::I32, m.0 as i64);
    let p = b.ins().stack_addr(ty::I64, slot, 0);
    let call = call_helper(&mut b, rt::H::Native, &[mv, p]);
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
        Kind::Long | Kind::Ref => r,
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
fn poly_body(mut b: FunctionBuilder, refs: &mut Refs, m: M, args: &[Ty]) {
    let mut vals = start(&mut b);
    for (&v, a) in vals.iter().zip(args) {
        if *a == Ty::L {
            refs.values.push(v);
        }
    }
    let mut args = args.to_vec();
    let field = |b: &mut FunctionBuilder, r: ir::Value, off: u32| b.ins().uload32(MEM, r, off as i32);
    let o = &vm().jli;
    let target = match m.poly {
        Poly::Linked => {
            // Target and appendix are fixed: the appendix goes last.
            let link = crate::invoke::poly_link(m);
            if let Some(cell) = link.appendix {
                let a = b.ins().iconst(ty::I64, cell.0 as i64);
                vals.push(b.ins().uload32(MEM, a, 0));
                args.push(Ty::L);
            }
            b.ins().iconst(ty::I64, link.target.0 as i64)
        }
        Poly::InvokeBasic => {
            let null = b.create_block();
            let ok = b.create_block();
            b.ins().brif(vals[0], ok, &[], null, &[]);
            b.switch_to_block(null);
            let pc = b.ins().iconst(ty::I32, 0);
            call_helper(&mut b, rt::H::ThrowNpe, &[pc]);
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
            let recv = if m.poly == Poly::LinkStatic { b.ins().iconst(ty::I64, 0) } else { vals[0] };
            let kind = b.ins().iconst(ty::I32, m.poly as i64);
            let c = call_helper(&mut b, rt::H::LinkTo, &[kind, recv, mn]);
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
    let entry = b.ins().load(ty::I64, MEM, target, 0);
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

