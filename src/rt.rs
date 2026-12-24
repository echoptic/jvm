//! The runtime functions compiled code calls.
//!
//! They may throw (leaving `Thread::exception` set; the return value is
//! then meaningless) and may collect garbage: every call from compiled code
//! is a safepoint.
use crate::arena;
use crate::classfile::tag;
use crate::heap::{self, KLASS_MASK};
use crate::threads;
use crate::types::*;
use crate::vm::*;
use cranelift_codegen::ir::types::{F32, F64, I32, I64};

/// What an instruction needs that was not resolved when it was compiled.
/// `a` is zero until the slow path has run.
#[repr(C)]
pub struct Site {
    /// For a call by the receiver's class: that class, and the code that the
    /// call runs then.
    pub a: u32,
    pub code: usize,
    pub klass: K,
    pub cp: u16,
    pub flags: u16,
}
pub type S = P<Site>;
/// `Site::flags`: an invokespecial.
pub const SPECIAL: u16 = 1;
/// A static field access.
pub const STATIC: u16 = 2;
/// A class reference: the class of its arrays is wanted.
pub const ARRAY_OF: u16 = 4;

pub fn site(klass: K, cp: u16, flags: u16) -> S {
    arena::alloc(Site { a: 0, code: 0, klass, cp, flags })
}

macro_rules! helpers {
    ($($name:ident $f:ident ( $($p:ident),* ) $($r:ident)?;)*) => {
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
        #[repr(usize)]
        pub enum H { $($name),*, Count }
        pub const H_COUNT: usize = H::Count as usize;
        impl H {
            pub fn sig(self) -> (&'static [cranelift_codegen::ir::Type], &'static [cranelift_codegen::ir::Type]) {
                match self { $(H::$name => (&[$($p),*], &[$($r)?]),)* H::Count => (&[], &[]) }
            }
        }
        pub fn table() -> [usize; H_COUNT] { [$($f as *const () as usize),*] }
    };
}
/// The address of an object or of metadata, in 64 bits.
const A: cranelift_codegen::ir::Type = I64;
helpers! {
    New new_(A) A;
    NewArray new_array_(A, I32) A;
    MultiNewArray multi_new_array(A, I32, I64) A;
    NewSite new_site(A) A;
    ClassOf class_site(A) A;
    StaticAddr static_addr(A) A;
    FieldOffset field_offset_(A) A;
    Ldc ldc(A) A;
    InvokeStatic invoke_static(A) A;
    InvokeVirtual invoke_virtual(A, A) A;
    Indy indy(A) A;
    CheckCast check_cast(A, A);
    InstanceOf instance_of(A, A) I32;
    StoreCheck store_check(A, A);
    Remember remember_(A);
    ThrowNpe throw_npe(I32);
    ThrowIndex throw_index(I32, I32);
    ThrowArith throw_arith(I32);
    Throw throw_(A);
    FindHandler find_handler(I32, I32, I32) I32;
    MonitorEnter monitor_enter(A);
    MonitorExit monitor_exit(A);
    Unlock unlock(A);
    Safepoint safepoint_();
    StackOverflow stack_overflow_();
    Native native(I32, I64) I64;
    Abstract abstract_(I32);
    LinkTo link_to(I32, A, A) A;
    VerifyError verify_error(I32);
    Fmod fmod_(F64, F64) F64;
    Fmodf fmodf_(F32, F32) F32;
    StringEquals string_equals(A, A) I32;
    IdentityHash identity_hash(A) I32;
}

/// The value, or 0 with the exception pending.
trait OrZero {
    fn z(self) -> u64;
}
impl OrZero for R<Ref> {
    fn z(self) -> u64 {
        self.map_or(0, |r| r.0 as u64)
    }
}
impl<T> OrZero for R<P<T>> {
    fn z(self) -> u64 {
        self.map_or(0, |r| r.0 as u64)
    }
}

// ------------------------------------------------------------- allocation

/// Makes room for `bytes`: collects if it is time to, and again fully if
/// that was not enough.
fn make_room(bytes: u64) {
    if bytes > u32::MAX as u64 {
        return;
    }
    if heap::wants_gc(bytes as u32) {
        heap::collect();
        if cur().top as u64 + bytes > vm().heap.end as u64 {
            vm().heap.full_requested = true;
            heap::collect();
        }
        if cur().top as u64 + bytes > vm().heap.end as u64 {
            vm().heap.full_requested = true;
            vm().heap.clear_soft = true;
            heap::collect();
        }
    }
}

pub extern "C" fn new_(k: K) -> u64 {
    make_room(k.object_bytes as u64);
    new_object(k).z()
}
pub extern "C" fn new_array_(k: K, len: i32) -> u64 {
    if len >= 0 {
        make_room(array_bytes(k, len));
    }
    new_array(k, len).z()
}
/// The class of a `new` instruction, ready for use.
fn instantiable(k: K, cp: u16) -> R<K> {
    let k = resolve_class(k, cp)?;
    if k.flags.0 & 0x600 != 0 {
        return Err(throw("java/lang/InstantiationError", &k.name.show().to_string()));
    }
    init_class(k)?;
    Ok(k)
}
pub fn new_instance(k: K, cp: u16) -> R<Ref> {
    let k = instantiable(k, cp)?;
    make_room(k.object_bytes as u64);
    new_object(k)
}
extern "C" fn new_site(mut s: S) -> u64 {
    if s.a == 0 {
        let Ok(k) = instantiable(s.klass, s.cp) else { return 0 };
        if k.state != State::Initialized {
            return new_(k);
        }
        s.a = k.0;
    }
    new_(P::from_raw(s.a))
}
pub extern "C" fn multi_new_array(k: K, n: u32, counts: *const i32) -> u64 {
    let counts = unsafe { std::slice::from_raw_parts(counts, n as usize) };
    if let Some(c) = counts.iter().find(|&&c| c < 0) {
        throw("java/lang/NegativeArraySizeException", &c.to_string());
        return 0;
    }
    multi_array(k, counts).z()
}
/// Nested arrays; the counts are not negative.
pub fn multi_array(k: K, counts: &[i32]) -> R<Ref> {
    make_room(array_bytes(k, counts[0]));
    let r = new_array(k, counts[0])?;
    if counts.len() > 1 && counts[0] > 0 {
        let h = handle(r);
        for i in 0..counts[0] as usize {
            let e = multi_array(k.component, &counts[1..])?;
            h.get().set_elem(i, e);
        }
        return Ok(h.get());
    }
    Ok(r)
}

// ------------------------------------------------------------- resolution

extern "C" fn class_site(mut s: S) -> u64 {
    if s.a == 0 {
        let r = resolve_class(s.klass, s.cp);
        s.a = if s.flags & ARRAY_OF != 0 { r.map(array_class_of) } else { r }.z() as u32;
    }
    s.a as u64
}
/// Address of a static field; its class is initialized.
extern "C" fn static_addr(mut s: S) -> u64 {
    let Ok(f) = resolve_field(s.klass, s.cp) else { return 0 };
    if !f.is_static() {
        throw("java/lang/IncompatibleClassChangeError", &format!("Expected static field {}.{}", dotted(f.klass), f.name.show()));
        return 0;
    }
    if init_class(f.klass).is_err() {
        return 0;
    }
    if f.klass.state == State::Initialized {
        s.a = f.offset;
    }
    f.offset as u64
}
extern "C" fn field_offset_(mut s: S) -> u64 {
    let Ok(f) = resolve_field(s.klass, s.cp) else { return 0 };
    if f.is_static() {
        throw("java/lang/IncompatibleClassChangeError", &format!("Expected non-static field {}.{}", dotted(f.klass), f.name.show()));
        return 0;
    }
    s.a = f.offset;
    f.offset as u64
}
/// The root cell of an object constant.
extern "C" fn ldc(mut s: S) -> u64 {
    let k = s.klass;
    s.a = match k.cp.tag(s.cp) {
        tag::STRING | tag::OBJECT_R => resolve_string(k, s.cp).z() as u32,
        tag::CLASS | tag::CLASS_R => match resolve_class(k, s.cp).and_then(mirror_cell) {
            Ok(c) => c,
            Err(_) => 0,
        },
        _ => crate::invoke::resolve_constant(k, s.cp).z() as u32,
    };
    s.a as u64
}
/// The address of the (created) mirror reference of `k`, itself a root.
pub fn mirror_cell(k: K) -> R<u32> {
    mirror(k)?;
    Ok(&k.get().mirror as *const Ref as usize as u32)
}

/// The method an invokespecial of `m` in class `k` calls: for a superclass
/// method, the nearest one above `k` (ACC_SUPER semantics).
pub fn special_target(k: K, m: M) -> M {
    if m.name == vm().n.init || m.flags.is_private() || m.klass == k || m.klass == k.super_ || k.super_.is_null() || m.klass.is_interface() {
        return m;
    }
    if is_subclass(k, m.klass) { find_method(k.super_, m.name, m.desc).unwrap_or(m) } else { m }
}

/// The target of an invokestatic or invokespecial.
extern "C" fn invoke_static(mut s: S) -> u64 {
    let Ok(m) = resolve_method(s.klass, s.cp) else { return 0 };
    if s.flags & SPECIAL != 0 {
        if m.is_static() {
            throw("java/lang/IncompatibleClassChangeError", &format!("Expecting non-static method {}", *m));
            return 0;
        }
        s.a = special_target(s.klass, m).0;
        return s.a as u64;
    }
    if !m.is_static() {
        throw("java/lang/IncompatibleClassChangeError", &format!("Expected static method {}", *m));
        return 0;
    }
    if init_class(m.klass).is_err() {
        return 0;
    }
    if m.klass.state == State::Initialized {
        s.a = m.0;
    }
    m.0 as u64
}

/// An inline cache miss: finds the target for `recv`, which becomes the
/// site's cached class.
extern "C" fn invoke_virtual(mut s: S, recv: Ref) -> u64 {
    let resolved = matches!(s.klass.cp.tag(s.cp), tag::METHOD_R | tag::IMETHOD_R);
    let (m, recv) = if resolved {
        (M::from_raw(s.klass.cp.data(s.cp)), recv)
    } else {
        let h = handle(recv);
        let Ok(m) = resolve_method(s.klass, s.cp) else { return 0 };
        (m, h.get())
    };
    if m.is_static() {
        throw("java/lang/IncompatibleClassChangeError", &format!("Expecting non-static method {}", *m));
        return 0;
    }
    let Some(target) = crate::interp::dispatch(recv, m) else { return 0 };
    s.a = recv.klass().0;
    s.code = target.entry;
    target.0 as u64
}

/// Links an invokedynamic: the class of the function object it makes.
extern "C" fn indy(mut s: S) -> u64 {
    s.a = crate::indy::link(s.klass, s.cp).z() as u32;
    s.a as u64
}

pub extern "C" fn link_to(kind: u32, recv: Ref, mn: Ref) -> u64 {
    if mn.is_null() || (kind != Poly::LinkStatic as u32 && recv.is_null()) {
        npe();
        return 0;
    }
    let m: M = P::from_raw(mn.get(vm().wk.mn_vmtarget));
    if m.is_null() {
        throw("java/lang/InternalError", "not a resolved method MemberName");
        return 0;
    }
    if kind == Poly::LinkStatic as u32 {
        if init_class(m.klass).is_err() {
            return 0;
        }
        return m.0 as u64;
    }
    if kind == Poly::LinkSpecial as u32 { m.0 as u64 } else { select(recv.klass(), m).0 as u64 }
}


// ------------------------------------------------------------- types

extern "C" fn check_cast(r: Ref, k: K) {
    if !is_assignable(r.klass(), k) {
        throw("java/lang/ClassCastException", &format!("{} cannot be cast to {}", dotted(r.klass()), dotted(k)));
    }
}
extern "C" fn instance_of(r: Ref, k: K) -> u32 {
    is_assignable(r.klass(), k) as u32
}
extern "C" fn store_check(a: Ref, v: Ref) {
    if !is_assignable(v.klass(), a.klass().component) {
        throw("java/lang/ArrayStoreException", &dotted(v.klass()));
    }
}
extern "C" fn remember_(r: Ref) {
    heap::remember(r);
}

// ------------------------------------------------------------- exceptions

extern "C" fn throw_npe(pc: u32) {
    cur().throw_pc = pc;
    npe();
}
extern "C" fn throw_index(pc: u32, i: i32) {
    cur().throw_pc = pc;
    throw("java/lang/ArrayIndexOutOfBoundsException", &i.to_string());
}
extern "C" fn throw_arith(pc: u32) {
    cur().throw_pc = pc;
    throw("java/lang/ArithmeticException", "/ by zero");
}
extern "C" fn throw_(r: Ref) {
    if r.is_null() {
        npe();
    } else {
        cur().exception = r;
    }
}
/// Which of the `n` handlers of `m` listed at `list` catches the pending
/// exception; `n` if none does.
extern "C" fn find_handler(m: M, list: u32, n: u32) -> u32 {
    let list = unsafe { std::slice::from_raw_parts(list as usize as *const u16, n as usize) };
    list.iter().position(|&h| catches(m, m.handlers[h as usize].catch_type)).map_or(n, |i| i as u32)
}
/// Does a handler of `m` with catch type `c` take the pending exception?
pub fn catches(m: M, c: u16) -> bool {
    let mut t = cur();
    if c == 0 {
        return true;
    }
    let k = if m.klass.cp.tag(c) == tag::CLASS_R {
            P::from_raw(m.klass.cp.data(c))
        } else {
            // Loading the class can run Java code.
            let e = handle(t.exception);
            t.exception = Ref::NULL;
            match resolve_class(m.klass, c) {
                Ok(k) => {
                    t.exception = e.get();
                    k
                }
                Err(_) => return false, // the loading error replaces it
            }
        };
    is_assignable(t.exception.klass(), k)
}

extern "C" fn stack_overflow_() {
    stack_overflow();
}
#[cold]
pub fn stack_overflow() -> Throw {
    let mut t = cur();
    if t.in_overflow {
        eprintln!("jvm8: native stack exhausted");
        std::process::abort();
    }
    // The error's construction gets part of the reserve.
    t.in_overflow = true;
    t.stack_limit -= threads::NATIVE_RESERVE / 2;
    t.slots_end = t.slots_end.wrapping_add(threads::OVERFLOW_SLOTS);
    let e = throw_new("java/lang/StackOverflowError");
    t.stack_limit += threads::NATIVE_RESERVE / 2;
    t.slots_end = t.slots_end.wrapping_sub(threads::OVERFLOW_SLOTS);
    t.in_overflow = false;
    e
}
pub extern "C" fn abstract_(m: M) {
    if m.flags.is_native() {
        throw("java/lang/UnsatisfiedLinkError", &m.to_string());
    } else {
        throw("java/lang/AbstractMethodError", &m.to_string());
    }
}
pub extern "C" fn verify_error(m: M) {
    throw("java/lang/VerifyError", &m.to_string());
}

// ------------------------------------------------------------- the rest

pub extern "C" fn native(m: M, args: *mut u64) -> u64 {
    if heap::wants_gc(0) {
        heap::collect();
    }
    let Some(f) = m.native else {
        abstract_(m);
        return 0;
    };
    let t = cur();
    if m.flags.is_synchronized() {
        let Ok(lock) = (if m.is_static() { mirror(m.klass) } else { Ok(Args(args).r(0)) }) else { return 0 };
        let lock = handle(lock);
        if threads::enter(lock.get()).is_err() {
            return 0;
        }
        let r = f(t, Args(args)).unwrap_or(0);
        unlock(lock.get());
        return r;
    }
    match f(t, Args(args)) {
        Ok(v) => v,
        Err(Throw) => {
            debug_assert!(!t.exception.is_null());
            0
        }
    }
}

extern "C" fn monitor_enter(r: Ref) {
    let _ = threads::enter(r);
}
extern "C" fn monitor_exit(r: Ref) {
    let _ = threads::exit(r);
}
/// A synchronized method's exit, possibly with an exception pending.
pub extern "C" fn unlock(r: Ref) {
    let mut t = cur();
    if t.exception.is_null() {
        let _ = threads::exit(r);
        return;
    }
    let r = handle(r);
    let e = handle(t.exception);
    t.exception = Ref::NULL;
    let _ = threads::exit(r.get());
    if t.exception.is_null() {
        t.exception = e.get();
    }
}
extern "C" fn safepoint_() {
    safepoint(cur());
}

extern "C" fn string_equals(a: Ref, b: Ref) -> u32 {
    crate::natives::string_equals(a, b) as u32
}
extern "C" fn identity_hash(r: Ref) -> i32 {
    if r.is_null() { 0 } else { heap::identity_hash(r) }
}

extern "C" fn fmod_(a: f64, b: f64) -> f64 {
    a % b
}
extern "C" fn fmodf_(a: f32, b: f32) -> f32 {
    a % b
}

/// The class pointer in an object's header word.
pub const HEADER_KLASS: i64 = KLASS_MASK as i32 as i64;
