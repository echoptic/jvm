//! The virtual machine's state: classes, methods, fields and their linking,
//! resolution and initialization, strings, exceptions, and calls into Java.
//!
//! All of it is guarded by the VM lock (see threads.rs): a thread touches
//! it only while it holds the lock. `vm()` hands out the one instance.
//! Everything here is free functions rather than methods taking `&mut
//! Vm`, because almost any of them can end up running Java code, which
//! reaches the same state again.
use crate::interp::{DISPATCHES, Dispatch, NO_DISPATCH, Passing, Tier};
use crate::arena::{self, MetaBox};
use crate::classfile::{self, BootstrapMethod, ClassFile, ConstantPool, Extra, FieldInfo, Handler, MethodInfo, Nesting, ParseError, tag};
use crate::classpath::ClassPath;
use crate::heap::{self, Heap};
use crate::strings::{Str, StringPool};
use crate::threads::{self, Gil, Monitor};
use crate::types::*;
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::atomic::{AtomicU32, AtomicUsize, Ordering::*};

pub type K = P<Klass>;
pub type M = P<Method>;
pub type F = P<Field>;
pub type T = P<Thread>;

/// A Java exception is pending in the current thread.
#[derive(Debug)]
pub struct Throw;
pub type R<X> = Result<X, Throw>;

pub const KLASS_MAGIC: u16 = 0x4b4c;

#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum State {
    Linked,
    Initializing,
    Initialized,
    Failed,
}
#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Shape {
    Instance,
    Array,
    Primitive,
}

pub const DISPLAY: usize = 8;

/// A class. Its vtable (`P<Method>` each) follows directly.
#[repr(C, align(8))]
pub struct Klass {
    /// What the collector needs, on one cache line: see heap.rs.
    pub gc_info: u32,
    /// Instance size, header included; a multiple of 4.
    pub object_bytes: u32,
    pub ref_offsets: &'static [u16],
    pub state: State,
    pub shape: Shape,
    /// Array: element kind. Primitive: its kind.
    pub elem: Kind,
    /// Number of superclasses.
    pub depth: u8,
    pub magic: u16,
    pub vtable_len: u16,
    /// Array: component class.
    pub component: K,
    /// The last interface (or array class) an instance was found to
    /// implement: a one-entry cache for casts.
    pub last_cast: K,
    /// The superclass chain from Object down to this class, so that a cast
    /// to a class is one load and compare.
    pub display: [K; DISPLAY],
    pub mirror: Ref,
    pub super_: K,
    pub name: Str,
    pub flags: Flags,
    /// Defining loader id (0: boot). Arrays take their element's.
    pub loader: u32,
    pub protection_domain: Ref,
    pub cp: ConstantPool,
    pub interfaces: &'static [K],
    /// Every interface implemented, inherited ones included.
    pub all_interfaces: &'static [K],
    pub fields: &'static mut [Field],
    pub methods: &'static mut [Method],
    /// Addresses of static reference fields.
    pub init_thread: T,
    pub source_file: Str,
    pub bootstrap_methods: Vec<BootstrapMethod>,
    pub nesting: Option<MetaBox<Nesting>>,
    pub extra: Option<MetaBox<Extra>>,
    /// Unsafe.defineAnonymousClass: the host class.
    pub host: K,
    pub super_index: u16,
}

pub const VTABLE: usize = size_of::<Klass>();

impl Klass {
    pub fn is_interface(&self) -> bool {
        self.flags.is_interface()
    }
    #[inline(always)]
    pub fn vtable(&self) -> &'static mut [M] {
        unsafe { std::slice::from_raw_parts_mut((self as *const _ as usize + VTABLE) as *mut M, self.vtable_len as usize) }
    }
}

pub struct Field {
    pub name: Str,
    pub desc: Str,
    pub klass: K,
    /// Instance: byte offset in the object. Static: address of its 8-byte slot.
    pub offset: u32,
    pub flags: Flags,
    pub kind: Kind,
    pub constant_value: u16,
    pub extra: Option<MetaBox<Extra>>,
}
impl Field {
    pub fn is_static(&self) -> bool {
        self.flags.is_static()
    }
    /// A static field's value, as a raw 8-byte slot.
    pub fn value(&self) -> u64 {
        unsafe { crate::interp::load(self.kind, self.offset as usize as *const u8) }
    }
    pub fn set_value(&self, v: u64) {
        unsafe { crate::interp::store(self.kind, self.offset as usize as *mut u8, v) }
    }
}

/// Arguments of a native method, one 8-byte slot each (`this` first).
/// Reference slots are GC roots: read them again after anything that can
/// run Java code.
#[derive(Clone, Copy)]
pub struct Args(pub *mut u64);
impl Args {
    #[inline(always)]
    pub fn raw(self, i: usize) -> u64 {
        unsafe { *self.0.add(i) }
    }
    #[inline(always)]
    pub fn r(self, i: usize) -> Ref {
        Ref(self.raw(i) as u32)
    }
    #[inline(always)]
    pub fn i(self, i: usize) -> i32 {
        self.raw(i) as i32
    }
    #[inline(always)]
    pub fn l(self, i: usize) -> i64 {
        self.raw(i) as i64
    }
    pub fn z(self, i: usize) -> bool {
        self.raw(i) as u32 != 0
    }
    pub fn d(self, i: usize) -> f64 {
        f64::from_bits(self.raw(i))
    }
}
pub type NativeFn = fn(T, Args) -> R<u64>;

/// Values as raw 8-byte slots.
pub trait Slot {
    fn v(self) -> u64;
}
impl Slot for Ref {
    #[inline(always)]
    fn v(self) -> u64 {
        self.0 as u64
    }
}
impl Slot for i32 {
    fn v(self) -> u64 {
        self as u32 as u64
    }
}
impl Slot for u64 {
    fn v(self) -> u64 {
        self
    }
}
impl Slot for i64 {
    fn v(self) -> u64 {
        self as u64
    }
}
impl Slot for bool {
    fn v(self) -> u64 {
        self as u64
    }
}
impl Slot for f32 {
    fn v(self) -> u64 {
        self.to_bits() as u64
    }
}
impl Slot for f64 {
    fn v(self) -> u64 {
        self.to_bits()
    }
}

/// Signature-polymorphic MethodHandle methods (see invoke.rs).
#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Poly {
    None,
    InvokeBasic,
    LinkStatic,
    LinkSpecial,
    LinkVirtual,
    LinkInterface,
    /// A call site linked through MethodHandleNatives.linkMethod.
    Linked,
}

pub const NO_VTABLE: u16 = u16::MAX;

#[repr(C)]
pub struct Method {
    /// Compiled code, or a stub that compiles the method first.
    pub entry: usize,
    /// How its arguments are passed; null until it is called.
    pub passing: P<Passing>,
    /// Calls and loop iterations so far, while they count.
    pub heat: u32,
    pub native: Option<NativeFn>,
    pub name: Str,
    pub desc: Str,
    pub klass: K,
    pub flags: Flags,
    pub vtable_index: u16,
    pub ret: Kind,
    /// Argument count, `this` included.
    pub argc: u8,
    /// Slots of the arguments and the return value in interpreted frames,
    /// where long and double take two.
    pub arg_slots: u16,
    pub ret_slots: u8,
    pub tier: Tier,
    pub poly: Poly,
    /// @LambdaForm$Hidden: left out of stack traces and caller lookups.
    pub hidden: bool,
    /// Some loaded subclass has its own version.
    pub overridden: bool,
    pub max_stack: u16,
    pub max_locals: u16,
    pub code: MetaBox<[u8]>,
    pub handlers: MetaBox<[Handler]>,
    pub lines: MetaBox<[(u16, u16)]>,
    pub extra: Option<MetaBox<Extra>>,
}
impl Method {
    pub fn is_static(&self) -> bool {
        self.flags.is_static()
    }
    /// The source line of bytecode index `pc`, or -1.
    pub fn line(&self, pc: u32) -> i32 {
        let mut best = (0, -1);
        for &(p, l) in self.lines.iter() {
            if p as u32 <= pc && p >= best.0 {
                best = (p, l as i32);
            }
        }
        best.1
    }
}
impl std::fmt::Display for Method {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}.{}{}", self.klass.name.show(), self.name.show(), self.desc.show())
    }
}

/// Per-thread state. The first fields are what compiled code uses, through
/// the register that always holds the thread's address.
#[repr(C)]
pub struct Thread {
    pub exception: Ref,
    /// Nonzero: call the safepoint handler at the next loop back-edge.
    pub pending: AtomicU32,
    /// The allocation window; valid while the thread holds the VM lock.
    pub top: u32,
    pub limit: u32,
    pub young_start: u32,
    /// Bytecode index of the instruction being thrown from, for helpers
    /// called from a block shared by many instructions.
    /// The `stack::position` of an implicit exception.
    pub throw_pc: u32,
    /// Native stack address below which a Java call overflows.
    pub stack_limit: usize,
    /// Runtime functions, indexed by `rt::H`.
    pub helpers: [usize; crate::rt::H_COUNT],
    // ---- not used by compiled code
    pub stack_base: usize,
    pub java_thread: Ref,
    /// The innermost Java frame while the thread is off the VM lock:
    /// (frame pointer, return address into compiled code).
    pub anchor: (usize, usize),
    /// The innermost interpreted frame.
    pub frames: *const crate::interp::Frame,
    /// The stack of the interpreter's slots: its free part, where frames
    /// have to end, and the mapping.
    pub slots: *mut u64,
    pub slots_end: *mut u64,
    pub slot_map: (usize, usize),
    pub handles: Vec<Ref>,
    pub wake: AtomicU32,
    pub interrupted: bool,
    pub park_permit: bool,
    pub daemon: bool,
    pub in_overflow: bool,
}

#[derive(Default)]
pub struct WellKnown {
    pub object: Option<K>,
    pub string: Option<K>,
    pub class: Option<K>,
    pub char_array: Option<K>,
    pub string_value: u32,
    pub string_hash: u32,
    /// Hidden int field of java.lang.Class: the class it mirrors.
    pub class_vm: u32,
    pub class_loader: u32,
    /// Hidden int field of java.lang.ClassLoader: its id.
    pub loader_vm: u32,
    pub throwable_backtrace: u32,
    /// Hidden fields of java.lang.invoke.MemberName: the method or field it
    /// resolved to, and the vtable index or field offset.
    pub mn_vmtarget: u32,
    pub mn_vmindex: u32,
    pub thread_status: u32,
    pub thread_eetop: u32,
    /// Fields of java.lang.ref.Reference and SoftReference.
    pub ref_referent: u32,
    pub ref_next: u32,
    pub ref_discovered: u32,
    pub ref_pending: Option<F>,
    pub ref_lock: Option<F>,
    pub soft_timestamp: u32,
    pub soft_clock: Option<F>,
}

pub struct Vm {
    pub started: std::time::Instant,
    pub strings: StringPool,
    pub class_path: ClassPath,
    pub heap: Heap,
    pub classes: Vec<K>,
    /// (loader id, name) -> class, for defining and initiating loaders.
    pub class_map: FxHashMap<(u32, Str), K>,
    /// Classes whose superclasses are being loaded.
    loading: FxHashSet<(u32, Str)>,
    /// Packages of the classes the boot loader defined.
    pub boot_packages: FxHashSet<Str>,
    /// ClassLoader objects by id; 0 is the boot loader.
    pub loaders: Vec<Ref>,
    pub method_count: usize,
    /// Fixed cells holding references the VM or compiled code keeps.
    pub cells: Cells,
    /// Classes that got a mirror or protection domain since the last
    /// collection.
    pub new_mirrors: Vec<K>,
    pub intern_map: FxHashMap<Str, P<Ref>>,
    pub dispatch_cache: FxHashMap<(K, M), M>,
    /// The interpreter's direct-mapped front of `dispatch_cache`.
    pub dispatches: Box<[Dispatch; DISPATCHES]>,
    pub receivers: crate::inline::Receivers,
    pub notes: crate::inline::Notes,
    /// Which slots of an interpreted frame are references, by method and
    /// bytecode index.
    pub slot_maps: FxHashMap<(M, u16), Box<[u32]>>,
    pub lambda_counter: u32,
    pub anon_counter: u32,
    pub jli: crate::invoke::Jli,
    pub main_thread: T,
    pub threads: Vec<T>,
    free_threads: Vec<T>,
    pub gil: Gil,
    pub pending: AtomicU32,
    pub monitors: FxHashMap<u32, Box<Monitor>>,
    pub ticker: bool,
    pub main_waiter: T,
    pub n: Names,
    pub wk: WellKnown,
    pub oom_error: Ref,
    pub system_group: Ref,
    pub main_group: Ref,
    pub exit_status: Option<i32>,
    pub main_class_path: String,
    pub boot_class_path: String,
    pub ext_dirs: String,
    pub java_home: String,
    pub user_props: Vec<(String, String)>,
    pub signal_bits: AtomicU32,
    pub signal_kinds: [u8; 32],
    pub signal_thread: T,
    pub start_ms: i64,
    pub verbose_class: bool,
    pub thread_stack: usize,
    pub jit: crate::jit::Jit,
}

/// GC root cells at fixed addresses, static fields among them, allocated in
/// chunks: every collection looks at them all.
#[derive(Default)]
pub struct Cells {
    chunks: Vec<P<[Ref; CELLS]>>,
    used: usize,
}
const CELLS: usize = 256;
/// A permanent root cell holding `r`.
pub fn new_cell(r: Ref) -> P<Ref> {
    let c = &mut vm().cells;
    if c.chunks.is_empty() || c.used == CELLS {
        c.chunks.push(arena::alloc([Ref::NULL; CELLS]));
        c.used = 0;
    }
    let mut chunk = *c.chunks.last().unwrap();
    chunk[c.used] = r;
    c.used += 1;
    P::from_ptr(&chunk[c.used - 1])
}

macro_rules! names {
    ($($f:ident = $s:expr;)*) => {
        pub struct Names { $(pub $f: Str),* }
        impl Names { fn new(sp: &mut StringPool) -> Names { Names { $($f: sp.intern($s)),* } } }
    };
}
names! {
    init = b"<init>"; clinit = b"<clinit>"; object = b"java/lang/Object"; string = b"java/lang/String";
    class = b"java/lang/Class"; throwable = b"java/lang/Throwable"; cloneable = b"java/lang/Cloneable";
    serializable = b"java/io/Serializable";
    void_desc = b"()V"; string_ctor = b"(Ljava/lang/String;)V"; value = b"value"; hash = b"hash";
    char_array = b"[C"; hidden = b"Ljava/lang/invoke/LambdaForm$Hidden;";
    int = b"I";
}

static mut VM: *mut Vm = std::ptr::null_mut();
static mut CUR: T = P::NULL;
/// `CUR` for the ticker thread and signal handlers.
static CUR_SHARED: AtomicUsize = AtomicUsize::new(0);

#[inline(always)]
pub fn vm() -> &'static mut Vm {
    unsafe { &mut *VM }
}
/// The thread that holds the VM lock.
#[inline(always)]
pub fn cur() -> T {
    unsafe { CUR }
}
pub fn set_cur(t: T) {
    unsafe { CUR = t };
    CUR_SHARED.store(t.0 as usize, SeqCst);
}
pub fn is_created() -> bool {
    unsafe { !VM.is_null() }
}

// ------------------------------------------------------------- lifecycle

pub struct Options {
    pub max_heap: usize,
    pub initial_heap: usize,
    pub nursery: Option<usize>,
    pub thread_stack: usize,
}

pub fn create(o: &Options) {
    arena::init();
    let mut strings = StringPool::new();
    let n = Names::new(&mut strings);
    let v = Box::new(Vm {
        started: std::time::Instant::now(),
        strings,
        class_path: ClassPath::default(),
        heap: Heap::new(o.max_heap, o.initial_heap, o.nursery),
        classes: vec![],
        class_map: FxHashMap::default(),
        loading: FxHashSet::default(),
        boot_packages: FxHashSet::default(),
        loaders: vec![Ref::NULL],
        method_count: 0,
        cells: Cells::default(),
        new_mirrors: vec![],
        intern_map: FxHashMap::default(),
        dispatch_cache: FxHashMap::default(),
        dispatches: Box::new([NO_DISPATCH; DISPATCHES]),
        receivers: Default::default(),
        notes: Default::default(),
        slot_maps: FxHashMap::default(),
        lambda_counter: 0,
        anon_counter: 0,
        jli: Default::default(),
        main_thread: P::NULL,
        threads: vec![],
        free_threads: vec![],
        gil: Gil::new(),
        pending: AtomicU32::new(0),
        monitors: FxHashMap::default(),
        ticker: false,
        main_waiter: P::NULL,
        n,
        wk: WellKnown::default(),
        oom_error: Ref::NULL,
        system_group: Ref::NULL,
        main_group: Ref::NULL,
        exit_status: None,
        main_class_path: String::new(),
        boot_class_path: String::new(),
        ext_dirs: String::new(),
        java_home: "/".into(),
        user_props: vec![],
        signal_bits: AtomicU32::new(0),
        signal_kinds: [0; 32],
        signal_thread: P::NULL,
        start_ms: 0,
        verbose_class: false,
        thread_stack: o.thread_stack,
        jit: crate::jit::Jit::new(),
    });
    unsafe { VM = Box::into_raw(v) };
    let t = new_thread();
    vm().main_thread = t;
    vm().threads.push(t);
    threads::acquire(t);
}

pub fn new_thread() -> T {
    let t = Thread {
        exception: Ref::NULL,
        pending: AtomicU32::new(0),
        top: 0,
        limit: 0,
        young_start: 0,
        throw_pc: 0,
        stack_limit: 0,
        helpers: crate::rt::table(),
        stack_base: 0,
        java_thread: Ref::NULL,
        anchor: (0, 0),
        frames: std::ptr::null(),
        slots: std::ptr::null_mut(),
        slots_end: std::ptr::null_mut(),
        slot_map: (0, 0),
        handles: vec![],
        wake: AtomicU32::new(0),
        interrupted: false,
        park_permit: false,
        daemon: false,
        in_overflow: false,
    };
    match vm().free_threads.pop() {
        Some(p) => {
            unsafe { p.ptr().write(t) };
            p
        }
        None => arena::alloc(t),
    }
}
pub fn free_thread(mut t: T) {
    t.handles = vec![];
    threads::free_slots(t);
    vm().free_threads.push(t);
}

/// Bits of `Vm::pending`.
pub const YIELD: u32 = 1;
/// Ask the running thread to stop at its next safepoint. Any thread.
pub fn request_safepoint(bits: u32) {
    vm().pending.fetch_or(bits, SeqCst);
    let t: T = P::from_raw(CUR_SHARED.load(SeqCst) as u32);
    if !t.is_null() {
        t.pending.store(1, SeqCst);
    }
}
pub fn safepoint(t: T) {
    t.pending.store(0, SeqCst);
    let p = vm().pending.swap(0, SeqCst);
    if heap::wants_gc(0) {
        heap::collect();
    }
    if p & YIELD != 0 {
        threads::yield_vm(t);
    }
}

pub fn intern(s: &[u8]) -> Str {
    vm().strings.intern(s)
}

// ------------------------------------------------------------- loading

#[derive(Debug)]
pub enum LoadErr {
    NotFound,
    Format,
    Circular,
    Throw,
}
impl From<Throw> for LoadErr {
    fn from(_: Throw) -> LoadErr {
        LoadErr::Throw
    }
}

/// The class `name` as seen by `loader` (defined or initiated by it).
pub fn find_loaded(loader: u32, name: Str) -> Option<K> {
    vm().class_map.get(&(loader, name)).copied()
}

/// Load (but do not initialize) a class with the boot loader. This runs no
/// Java code.
pub fn load_class(name: Str) -> Result<K, LoadErr> {
    if let Some(k) = find_loaded(0, name) {
        return Ok(k);
    }
    let text = name.get();
    if text.first() == Some(&b'[') && text.len() > 1 {
        let comp = match text[1] {
            b'L' => load_class(intern(&text[2..text.len() - 1]))?,
            b'[' => load_class(intern(&text[1..]))?,
            c => primitive_class(Kind::from_desc(c)),
        };
        return Ok(array_class_for(name, comp));
    }
    let bytes = vm().class_path.read(text).map_err(|_| LoadErr::Format)?.ok_or(LoadErr::NotFound)?;
    let cf = classfile::parse(&mut vm().strings, &bytes).map_err(|_| LoadErr::Format)?;
    if vm().verbose_class {
        eprintln!("[Loaded {} from boot]", name.show());
    }
    define_class(cf, 0)
}

/// A class of the runtime itself, by name.
pub fn boot_class(name: &[u8]) -> R<K> {
    load_or_throw(intern(name))
}

pub fn load_or_throw(name: Str) -> R<K> {
    load_class(name).map_err(|e| load_error(e, name))
}

fn load_error(e: LoadErr, name: Str) -> Throw {
    match e {
        LoadErr::NotFound => throw("java/lang/NoClassDefFoundError", &name.show().to_string()),
        LoadErr::Format => throw("java/lang/ClassFormatError", &name.show().to_string()),
        LoadErr::Circular => throw("java/lang/ClassCircularityError", &name.show().to_string()),
        LoadErr::Throw => Throw,
    }
}

/// Load `name` through class loader `loader`, as constant pool resolution,
/// Class.forName and superclass loading do: the boot loader directly, any
/// other by calling its `loadClass(String)`. With `no_class_def`, a
/// ClassNotFoundException becomes NoClassDefFoundError (resolution);
/// otherwise it propagates (Class.forName).
pub fn load_class_from(loader: u32, name: Str, no_class_def: bool) -> R<K> {
    if let Some(k) = find_loaded(loader, name) {
        return Ok(k);
    }
    if loader == 0 {
        return load_or_throw(name);
    }
    let text = name.get();
    if text.first() == Some(&b'[') && text.len() > 1 {
        let comp = match text[1] {
            b'L' => load_class_from(loader, intern(&text[2..text.len() - 1]), no_class_def)?,
            b'[' => load_class_from(loader, intern(&text[1..]), no_class_def)?,
            c => primitive_class(Kind::from_desc(c)),
        };
        let k = array_class_for(name, comp);
        vm().class_map.insert((loader, name), k);
        return Ok(k);
    }
    let dotted: Vec<u8> = text.iter().map(|&c| if c == b'/' { b'.' } else { c }).collect();
    let jname = new_string(&dotted)?;
    let l = vm().loaders[loader as usize];
    let res = call_virtual(l, b"loadClass", b"(Ljava/lang/String;)Ljava/lang/Class;", &[l.v(), jname.v()]);
    let mirror = match res {
        Ok(v) => Ref(v as u32),
        Err(e) => {
            let mut t = cur();
            if no_class_def && t.exception.klass().name.is(b"java/lang/ClassNotFoundException") {
                let cause = handle(t.exception);
                t.exception = Ref::NULL;
                let e = throw("java/lang/NoClassDefFoundError", &name.show().to_string());
                let err = handle(t.exception);
                if err.get().klass().name.is(b"java/lang/NoClassDefFoundError") {
                    t.exception = Ref::NULL;
                    let _ = call_virtual(err.get(), b"initCause", b"(Ljava/lang/Throwable;)Ljava/lang/Throwable;", &[err.get().v(), cause.get().v()]);
                    t.exception = err.get();
                }
                return Err(e);
            }
            return Err(e);
        }
    };
    if mirror.is_null() {
        return Err(throw("java/lang/NoClassDefFoundError", &name.show().to_string()));
    }
    let k = klass_of_mirror(mirror);
    if k.name != name {
        return Err(throw("java/lang/NoClassDefFoundError", &format!("{} (wrong name: {})", name.show(), k.name.show())));
    }
    vm().class_map.insert((loader, name), k);
    Ok(k)
}

/// The id of a ClassLoader object (null: the boot loader), assigned on
/// first use.
pub fn loader_id(loader: Ref) -> u32 {
    if loader.is_null() {
        return 0;
    }
    let off = vm().wk.loader_vm;
    let id: u32 = loader.get(off);
    if id != 0 {
        return id;
    }
    vm().loaders.push(loader);
    let id = vm().loaders.len() as u32 - 1;
    loader.set(off, id);
    id
}

fn register_class(k: K) {
    vm().classes.push(k);
    vm().class_map.insert((k.loader, k.name), k);
    if k.loader == 0 && k.shape == Shape::Instance {
        let name = k.name.get();
        if let Some(i) = name.iter().rposition(|&c| c == b'/') {
            let p = intern(&name[..i]);
            vm().boot_packages.insert(p);
        }
    }
}

fn blank_klass(name: Str, shape: Shape) -> Klass {
    Klass {
        gc_info: 0,
        object_bytes: 4,
        ref_offsets: &[],
        state: State::Initialized,
        shape,
        elem: Kind::Ref,
        depth: 0,
        magic: KLASS_MAGIC,
        vtable_len: 0,
        component: P::NULL,
        last_cast: P::NULL,
        display: [P::NULL; DISPLAY],
        mirror: Ref::NULL,
        super_: P::NULL,
        name,
        flags: Flags(0x411),
        loader: 0,
        protection_domain: Ref::NULL,
        cp: ConstantPool::EMPTY,
        interfaces: &[],
        all_interfaces: &[],
        fields: &mut [],
        methods: &mut [],
        init_thread: P::NULL,
        source_file: Str::NONE,
        bootstrap_methods: vec![],
        nesting: None,
        extra: None,
        host: P::NULL,
        super_index: 0,
    }
}

/// Moves `k` to permanent memory with room for `vtable` behind it.
fn place_klass(mut k: Klass, vtable: &[M]) -> K {
    k.vtable_len = vtable.len() as u16;
    if !k.super_.is_null() {
        k.depth = k.super_.depth.saturating_add(1);
        k.display = k.super_.display;
    }
    let p: K = P::from_raw(arena::alloc_bytes(VTABLE + 4 * vtable.len(), 8) as u32);
    if (k.depth as usize) < DISPLAY && k.shape != Shape::Primitive {
        k.display[k.depth as usize] = p;
    }
    k.fields.iter_mut().for_each(|f| f.klass = p);
    k.methods.iter_mut().for_each(|m| m.klass = p);
    unsafe { p.ptr().write(k) };
    p.vtable().copy_from_slice(vtable);
    p
}

/// Every interface implemented, given the superclass and direct interfaces.
fn all_interfaces(super_: K, direct: &[K]) -> &'static [K] {
    let inherited: &'static [K] = if super_.is_null() { &[] } else { super_.all_interfaces };
    let mut all = inherited.to_vec();
    for i in direct {
        for j in std::iter::once(i).chain(i.all_interfaces) {
            if !all.contains(j) {
                all.push(*j);
            }
        }
    }
    if all.len() == inherited.len() { inherited } else { arena::alloc_slice(all) }
}

/// ClassLoader.defineClass: parse `bytes` and define the class in `loader`.
pub fn define_class_from(loader: u32, bytes: &[u8], expected: Option<&[u8]>, pd: Ref) -> R<K> {
    let what = expected.map_or("class".to_string(), |e| Show(e).to_string());
    let cf = match classfile::parse(&mut vm().strings, bytes) {
        Ok(cf) => cf,
        Err(ParseError::UnsupportedVersion) => return Err(throw("java/lang/UnsupportedClassVersionError", &format!("{what}: Unsupported major.minor version"))),
        Err(_) => return Err(throw("java/lang/ClassFormatError", &what)),
    };
    let name = cf.cp.utf8(cf.this_class);
    if expected.is_some_and(|e| !name.is(e)) {
        return Err(throw("java/lang/NoClassDefFoundError", &format!("{what} (wrong name: {})", name.show())));
    }
    if find_loaded(loader, name).is_some_and(|k| k.loader == loader) {
        let l = if loader == 0 { "bootstrap".into() } else { vm().loaders[loader as usize].klass().name.show().to_string() };
        return Err(throw("java/lang/LinkageError", &format!("loader (instance of {l}): attempted duplicate class definition for name: \"{}\"", name.show())));
    }
    if vm().verbose_class {
        eprintln!("[Loaded {} from loader {loader}]", name.show());
    }
    define_parsed(cf, loader, pd)
}

/// Define an already parsed (and possibly patched) class in `loader`.
pub fn define_parsed(cf: ClassFile, loader: u32, pd: Ref) -> R<K> {
    let name = cf.cp.utf8(cf.this_class);
    // Loading superclasses runs Java code, which can move `pd`.
    let pd = handle(pd);
    let mut k = define_class(cf, loader).map_err(|e| load_error(e, name))?;
    k.protection_domain = pd.get();
    vm().new_mirrors.push(k);
    Ok(k)
}

fn define_class(cf: ClassFile, loader: u32) -> Result<K, LoadErr> {
    let name = cf.cp.utf8(cf.this_class);
    if !vm().loading.insert((loader, name)) {
        return Err(LoadErr::Circular);
    }
    let r = define_inner(cf, loader, name);
    vm().loading.remove(&(loader, name));
    r
}

fn load_super(loader: u32, name: Str) -> Result<K, LoadErr> {
    if loader == 0 { load_class(name) } else { Ok(load_class_from(loader, name, true)?) }
}

fn define_inner(cf: ClassFile, loader: u32, name: Str) -> Result<K, LoadErr> {
    let mut super_: K = P::NULL;
    if cf.super_class != 0 {
        super_ = load_super(loader, cf.cp.utf8(cf.super_class))?;
        if super_.is_interface() || super_.flags.is_final() {
            return Err(LoadErr::Format);
        }
    }
    let mut ifaces = vec![];
    for &i in &cf.interfaces {
        ifaces.push(load_super(loader, cf.cp.utf8(i))?);
    }
    // Loading them may have run Java code that defined this class.
    if let Some(k) = find_loaded(loader, name) {
        if k.loader == loader {
            return Ok(k);
        }
    }
    let mut k = blank_klass(name, Shape::Instance);
    k.state = State::Linked;
    k.flags = cf.flags;
    k.super_ = super_;
    k.loader = loader;
    k.cp = cf.cp;
    k.all_interfaces = all_interfaces(super_, &ifaces);
    k.interfaces = arena::alloc_slice(ifaces);
    k.source_file = cf.source_file;
    k.bootstrap_methods = cf.bootstrap_methods;
    k.nesting = cf.nesting;
    k.extra = cf.extra;
    k.super_index = cf.super_class;
    layout_fields(&mut k, cf.fields);
    let methods = create_methods(&k, cf.methods);

    let mut vt: Vec<M> = if super_.is_null() { vec![] } else { super_.vtable().to_vec() };
    let inherited = vt.len();
    if !k.flags.is_interface() {
        for m in methods.iter_mut() {
            if m.flags.is_static() || m.flags.is_private() || m.name == vm().n.init || m.name == vm().n.clinit {
                continue;
            }
            let p = P::from_ptr(m as *const Method);
            let i = match vt.iter().position(|o| o.name == m.name && o.desc == m.desc) {
                Some(i) => i,
                None => {
                    vt.push(p);
                    vt.len() - 1
                }
            };
            if i < inherited {
                crate::inline::set_overridden(vt[i]);
            }
            vt[i] = p;
            m.vtable_index = i as u16;
        }
    }
    k.methods = methods;
    let p = place_klass(k, &vt);
    register_class(p);

    if loader == 0 {
        let wk = &mut vm().wk;
        let n = &vm().n;
        if name == n.object {
            wk.object = Some(p);
        } else if name == n.string {
            wk.string_value = find_field(p, n.value, n.char_array).unwrap().offset;
            wk.string_hash = find_field(p, n.hash, n.int).unwrap().offset;
            wk.string = Some(p);
        } else if name == n.class {
            wk.class = Some(p);
        } else if name == n.throwable {
            wk.throwable_backtrace = field_offset(p, b"backtrace", b"Ljava/lang/Object;");
        } else if name.is(b"java/lang/Thread") {
            wk.thread_status = field_offset(p, b"threadStatus", b"I");
            wk.thread_eetop = field_offset(p, b"eetop", b"J");
        } else if name.is(b"java/lang/ref/Reference") {
            wk.ref_referent = field_offset(p, b"referent", b"Ljava/lang/Object;");
            wk.ref_next = field_offset(p, b"next", b"Ljava/lang/ref/Reference;");
            wk.ref_discovered = field_offset(p, b"discovered", b"Ljava/lang/ref/Reference;");
            wk.ref_pending = find_field(p, intern(b"pending"), intern(b"Ljava/lang/ref/Reference;"));
            wk.ref_lock = find_field(p, intern(b"lock"), intern(b"Ljava/lang/ref/Reference$Lock;"));
        } else if name.is(b"java/lang/ref/SoftReference") {
            wk.soft_timestamp = field_offset(p, b"timestamp", b"J");
            wk.soft_clock = find_field(p, intern(b"clock"), intern(b"J"));
        }
    }
    Ok(p)
}

fn layout_fields(k: &mut Klass, infos: Vec<FieldInfo>) {
    let mut fields: Vec<Field> = infos
        .into_iter()
        .map(|i| Field {
            name: i.name,
            desc: i.desc,
            klass: P::NULL,
            offset: 0,
            flags: i.flags,
            kind: Kind::from_desc(i.desc.get()[0]),
            constant_value: i.constant_value,
            extra: i.extra,
        })
        .collect();
    let (mut offset, mut refs) = if k.super_.is_null() { (4, vec![]) } else { (k.super_.object_bytes, k.super_.ref_offsets.to_vec()) };
    // Largest first, so nothing but the tail of each class needs padding.
    // Longs and doubles are only 4-byte aligned.
    for size in [8, 4, 2, 1] {
        for f in fields.iter_mut().filter(|f| !f.is_static() && f.kind.bytes() == size) {
            let align = size.min(4);
            offset = (offset + align - 1) & !(align - 1);
            f.offset = offset;
            if f.kind == Kind::Ref {
                refs.push(offset as u16);
            }
            offset += size;
        }
    }
    offset = (offset + 3) & !3;
    if k.loader == 0 {
        let wk = &mut vm().wk;
        match k.name.get() {
            b"java/lang/Class" => {
                wk.class_vm = offset;
                offset += 4;
                wk.class_loader = fields.iter().find(|f| f.name.is(b"classLoader")).unwrap().offset;
            }
            b"java/lang/invoke/MemberName" => {
                wk.mn_vmtarget = offset;
                wk.mn_vmindex = offset + 4;
                offset += 8;
            }
            b"java/lang/ClassLoader" => {
                wk.loader_vm = offset;
                offset += 4;
            }
            _ => {}
        }
    }
    k.object_bytes = offset;
    let reference = match k.name.get() {
        b"java/lang/ref/SoftReference" if k.loader == 0 => heap::GC_SOFT,
        b"java/lang/ref/WeakReference" | b"java/lang/ref/PhantomReference" if k.loader == 0 => heap::GC_WEAK,
        _ if k.super_.is_null() => 0,
        _ => k.super_.gc_info & (heap::GC_SOFT | heap::GC_WEAK),
    };
    k.gc_info = reference | refs.len() as u32;
    k.ref_offsets = if !k.super_.is_null() && refs.len() == k.super_.ref_offsets.len() { k.super_.ref_offsets } else { arena::alloc_slice(refs) };

    for f in fields.iter_mut().filter(|f| f.is_static()) {
        if f.kind == Kind::Ref {
            f.offset = new_cell(Ref::NULL).0;
            continue;
        }
        f.offset = arena::alloc_bytes(8, 8) as u32;
        if f.constant_value != 0 {
            // String constants are set at initialization.
            let v = match f.kind {
                Kind::Long | Kind::Double => k.cp.long(f.constant_value),
                _ => k.cp.data(f.constant_value) as u64,
            };
            f.set_value(v);
        }
    }
    k.fields = arena::alloc_slice(fields);
}

pub fn argc(desc: &[u8], is_static: bool) -> usize {
    params(desc).count() + !is_static as usize
}

pub fn blank_method(name: Str, desc: Str, flags: Flags) -> Method {
    Method {
        entry: 0,
        passing: P::NULL,
        heat: 0,
        native: None,
        name,
        desc,
        klass: P::NULL,
        flags,
        vtable_index: NO_VTABLE,
        ret: ret_kind(desc.get()),
        argc: argc(desc.get(), flags.is_static()) as u8,
        arg_slots: (crate::flow::slots(desc.get()) + !flags.is_static() as usize) as u16,
        ret_slots: match ret_kind(desc.get()) {
            Kind::Void => 0,
            Kind::Long | Kind::Double => 2,
            _ => 1,
        },
        tier: Tier::New,
        poly: Poly::None,
        hidden: false,
        overridden: false,
        max_stack: 0,
        max_locals: 0,
        code: arena::copy(&[]),
        handlers: arena::copy(&[]),
        lines: arena::copy(&[]),
        extra: None,
    }
}

/// Moves methods to permanent memory and gives each a compile stub.
pub fn place_methods(v: Vec<Method>) -> &'static mut [Method] {
    vm().method_count += v.len();
    let ms = arena::alloc_slice(v);
    crate::jit::make_stubs(ms);
    ms
}

fn create_methods(k: &Klass, infos: Vec<MethodInfo>) -> &'static mut [Method] {
    // Of the JDK's classes with native methods, only these aren't loaded by the boot loader.
    let from_jdk = k.loader == 0 || k.name.get().starts_with(b"sun/security/ec/");
    let has_natives = from_jdk && crate::natives::class_has_natives(k.name.get());
    let mut v = Vec::with_capacity(infos.len());
    for i in infos {
        let mut m = blank_method(i.name, i.desc, i.flags);
        if let Some(c) = i.code {
            m.max_stack = c.max_stack;
            m.max_locals = c.max_locals;
            m.code = c.bytecode;
            m.handlers = c.handlers;
            m.lines = c.lines;
        }
        if let Some(e) = &i.extra {
            m.hidden = !e.annotations.is_empty() && crate::invoke::has_annotation(&k.cp, &e.annotations, vm().n.hidden);
        }
        m.extra = i.extra;
        if has_natives {
            m.native = crate::natives::lookup(k.name.get(), m.name.get(), m.desc.get());
        }
        if m.native.is_none() && m.flags.is_native() && matches!(m.name.get(), b"registerNatives" | b"initIDs") {
            m.native = Some(|_, _| Ok(0));
        }
        v.push(m);
    }
    place_methods(v)
}

/// The array class `name` with components of class `component`; it belongs
/// to the component's defining loader.
fn array_class_for(name: Str, component: K) -> K {
    if let Some(k) = find_loaded(component.loader, name) {
        return k;
    }
    let object = load_class(vm().n.object).ok().expect("java.lang.Object");
    let ifaces = vec![load_class(vm().n.cloneable).ok().unwrap(), load_class(vm().n.serializable).ok().unwrap()];
    let mut k = blank_klass(name, Shape::Array);
    k.super_ = object;
    k.elem = if component.shape == Shape::Primitive { component.elem } else { Kind::Ref };
    k.component = component;
    k.loader = component.loader;
    // Public like the innermost component.
    k.flags = Flags(0x410 | component.flags.0 & 7);
    k.gc_info = heap::GC_ARRAY | k.elem.bytes() | if k.elem == Kind::Ref { heap::GC_REF_ARRAY } else { 0 };
    k.all_interfaces = all_interfaces(object, &ifaces);
    k.interfaces = arena::alloc_slice(ifaces);
    let p = place_klass(k, object.vtable());
    register_class(p);
    if name == vm().n.char_array {
        vm().wk.char_array = Some(p);
    }
    p
}

pub fn primitive_class(kind: Kind) -> K {
    let name = intern(kind.primitive_name());
    if let Some(k) = find_loaded(0, name) {
        return k;
    }
    let mut k = blank_klass(name, Shape::Primitive);
    k.elem = kind;
    let p = place_klass(k, &[]);
    register_class(p);
    p
}

/// The class of arrays of `component`.
pub fn array_class_of(component: K) -> K {
    let mut name = vec![b'['];
    match component.shape {
        Shape::Array => name.extend_from_slice(component.name.get()),
        Shape::Primitive => name.push(component.elem.desc_char()),
        Shape::Instance => {
            name.push(b'L');
            name.extend_from_slice(component.name.get());
            name.push(b';');
        }
    }
    array_class_for(intern(&name), component)
}
pub fn prim_array_class(kind: Kind) -> K {
    load_class(intern(kind.array_name())).ok().unwrap()
}

// ------------------------------------------------------------- lookup

pub fn find_field(k: K, name: Str, desc: Str) -> Option<F> {
    let mut c = k;
    while !c.is_null() {
        if let Some(f) = c.fields.iter().find(|f| f.name == name && f.desc == desc) {
            return Some(P::from_ptr(f));
        }
        for i in c.interfaces {
            if let Some(f) = find_field(*i, name, desc) {
                return Some(f);
            }
        }
        c = c.super_;
    }
    None
}

pub fn find_declared(k: K, name: Str, desc: Str) -> Option<M> {
    k.methods.iter().find(|m| m.name == name && m.desc == desc).map(|m| P::from_ptr(m))
}
pub fn declared(k: K, name: &[u8], desc: &[u8]) -> R<M> {
    find_declared(k, intern(name), intern(desc))
        .ok_or_else(|| throw("java/lang/NoSuchMethodError", &format!("{}.{}{}", k.name.show(), Show(name), Show(desc))))
}

/// JVMS §5.4.3.3/5.4.3.4 method resolution (simplified).
pub fn find_method(k: K, name: Str, desc: Str) -> Option<M> {
    let mut c = k;
    while !c.is_null() {
        if let Some(m) = find_declared(c, name, desc) {
            return Some(m);
        }
        c = c.super_;
    }
    find_interface_method(k, name, desc, false)
}

fn find_interface_method(k: K, name: Str, desc: Str, concrete_only: bool) -> Option<M> {
    let mut c = k;
    let mut fallback = None;
    while !c.is_null() {
        for &i in c.interfaces {
            if let Some(m) = find_declared(i, name, desc) {
                if !m.flags.is_abstract() && !m.is_static() {
                    return Some(m);
                }
                if !concrete_only && fallback.is_none() {
                    fallback = Some(m);
                }
            }
            if let Some(m) = find_interface_method(i, name, desc, concrete_only) {
                if !m.flags.is_abstract() {
                    return Some(m);
                }
                fallback = fallback.or(Some(m));
            }
        }
        c = c.super_;
    }
    fallback
}

/// The implementation of `m` for a receiver of class `recv`.
pub fn select(recv: K, m: M) -> M {
    if m.vtable_index != NO_VTABLE && m.vtable_index < recv.vtable_len {
        return recv.vtable()[m.vtable_index as usize];
    }
    if let Some(&s) = vm().dispatch_cache.get(&(recv, m)) {
        return s;
    }
    let mut c = recv;
    let mut found = None;
    if m.flags.is_private() {
        found = Some(m);
        c = P::NULL;
    }
    while !c.is_null() {
        if let Some(x) = find_declared(c, m.name, m.desc) {
            if !x.is_static() && !x.flags.is_abstract() {
                found = Some(x);
                break;
            }
        }
        c = c.super_;
    }
    let s = found.or_else(|| find_interface_method(recv, m.name, m.desc, true)).unwrap_or(m);
    vm().dispatch_cache.insert((recv, m), s);
    s
}

pub fn is_subclass(sub: K, sup: K) -> bool {
    let d = sup.depth as usize;
    if d < DISPLAY {
        return sub.display[d] == sup;
    }
    let mut c = sub;
    while !c.is_null() {
        if c == sup {
            return true;
        }
        c = c.super_;
    }
    false
}

/// Is a value of class `s` assignable to type `t`? (checkcast/instanceof)
pub fn is_assignable(mut s: K, t: K) -> bool {
    if s == t || s.last_cast == t {
        return true;
    }
    let ok = if s.shape == Shape::Primitive || t.shape == Shape::Primitive {
        false
    } else if t.is_interface() {
        s.all_interfaces.contains(&t)
    } else if s.shape == Shape::Array && t.shape == Shape::Array {
        is_assignable(s.component, t.component)
    } else {
        t.shape != Shape::Array && is_subclass(s, t)
    };
    if ok {
        s.last_cast = t;
    }
    ok
}

// ------------------------------------------------------------- resolution

pub fn resolve_class(k: K, i: u16) -> R<K> {
    if k.cp.tag(i) == tag::CLASS_R {
        return Ok(P::from_raw(k.cp.data(i)));
    }
    let c = load_class_from(k.loader, k.cp.utf8(i), true)?;
    k.cp.set(i, tag::CLASS_R, c.0);
    Ok(c)
}

/// The class at `i` if resolving it needs no loading.
pub fn peek_class(k: K, i: u16) -> Option<K> {
    if k.cp.tag(i) == tag::CLASS_R {
        return Some(P::from_raw(k.cp.data(i)));
    }
    let c = find_loaded(k.loader, k.cp.utf8(i))?;
    k.cp.set(i, tag::CLASS_R, c.0);
    Some(c)
}

pub fn resolve_field(k: K, i: u16) -> R<F> {
    if k.cp.tag(i) == tag::FIELD_R {
        return Ok(P::from_raw(k.cp.data(i)));
    }
    let mr = k.cp.member(i);
    let owner = resolve_class(k, mr.class_index)?;
    let f = find_field(owner, mr.name, mr.desc).ok_or_else(|| throw("java/lang/NoSuchFieldError", &mr.name.show().to_string()))?;
    k.cp.set(i, tag::FIELD_R, f.0);
    Ok(f)
}
pub fn peek_field(k: K, i: u16) -> Option<F> {
    if k.cp.tag(i) != tag::FIELD_R {
        let mr = k.cp.member(i);
        let f = find_field(peek_class(k, mr.class_index)?, mr.name, mr.desc)?;
        k.cp.set(i, tag::FIELD_R, f.0);
    }
    Some(P::from_raw(k.cp.data(i)))
}

pub fn resolve_method(k: K, i: u16) -> R<M> {
    let t = k.cp.tag(i);
    if t == tag::METHOD_R || t == tag::IMETHOD_R {
        return Ok(P::from_raw(k.cp.data(i)));
    }
    let mr = k.cp.member(i);
    let owner = resolve_class(k, mr.class_index)?;
    let found = find_method(owner, mr.name, mr.desc);
    let m = match found {
        Some(m) if !(m.flags.is_native() && m.flags.is_varargs()) => m,
        // Signature-polymorphic methods take any descriptor.
        _ => match crate::invoke::poly_method(k, owner, mr.name, mr.desc)?.or(found) {
            Some(m) => m,
            None => return Err(throw("java/lang/NoSuchMethodError", &format!("{}.{}{}", owner.name.show(), mr.name.show(), mr.desc.show()))),
        },
    };
    k.cp.set(i, if t == tag::IMETHOD { tag::IMETHOD_R } else { tag::METHOD_R }, m.0);
    Ok(m)
}
pub fn peek_method(k: K, i: u16) -> Option<M> {
    let t = k.cp.tag(i);
    if t != tag::METHOD_R && t != tag::IMETHOD_R {
        let mr = k.cp.member(i);
        let m = find_method(peek_class(k, mr.class_index)?, mr.name, mr.desc)?;
        if m.flags.is_native() && m.flags.is_varargs() {
            return None;
        }
        k.cp.set(i, if t == tag::IMETHOD { tag::IMETHOD_R } else { tag::METHOD_R }, m.0);
    }
    Some(P::from_raw(k.cp.data(i)))
}

/// The root cell of the String constant at `i`.
pub fn resolve_string(k: K, i: u16) -> R<P<Ref>> {
    if k.cp.tag(i) != tag::OBJECT_R {
        let c = intern_cell(k.cp.utf8(i))?;
        k.cp.set(i, tag::OBJECT_R, c.0);
    }
    Ok(P::from_raw(k.cp.data(i)))
}

/// (owner, name, descriptor) of a field or method reference, also after
/// resolution (the owner is then the declaring class).
pub fn member_info(k: K, i: u16) -> (Str, Str, Str) {
    match k.cp.tag(i) {
        tag::METHOD_R | tag::IMETHOD_R => {
            let m: M = P::from_raw(k.cp.data(i));
            (m.klass.name, m.name, m.desc)
        }
        tag::FIELD_R => {
            let f: F = P::from_raw(k.cp.data(i));
            (f.klass.name, f.name, f.desc)
        }
        _ => {
            let mr = k.cp.member(i);
            let ci = mr.class_index;
            let owner = if k.cp.tag(ci) == tag::CLASS_R { K::from_raw(k.cp.data(ci)).name } else { k.cp.utf8(ci) };
            (owner, mr.name, mr.desc)
        }
    }
}

// ------------------------------------------------------------- init

#[inline]
pub fn init_class(k: K) -> R<()> {
    if k.state != State::Initialized { init_slow(k) } else { Ok(()) }
}

fn init_slow(mut k: K) -> R<()> {
    let t = cur();
    while k.state == State::Initializing && k.init_thread != t {
        // Another thread runs <clinit>: wait for it (JVMS 5.5 step 2).
        t.wake.store(0, Relaxed);
        threads::block(t, Some(std::time::Duration::from_millis(1)));
    }
    match k.state {
        State::Initialized | State::Initializing => return Ok(()),
        State::Failed => return Err(throw("java/lang/NoClassDefFoundError", &format!("Could not initialize class {}", dotted(k)))),
        State::Linked => {}
    }
    k.state = State::Initializing;
    k.init_thread = t;
    let r = init_body(k);
    k.init_thread = P::NULL;
    k.state = if r.is_ok() { State::Initialized } else { State::Failed };
    if r.is_err() {
        let mut t = cur();
        let error = boot_class(b"java/lang/Error")?;
        if !is_subclass(t.exception.klass(), error) {
            let e = handle(t.exception);
            t.exception = Ref::NULL;
            let c = boot_class(b"java/lang/ExceptionInInitializerError")?;
            init_class(c)?;
            let x = handle(new_object(c)?);
            call(declared(c, b"<init>", b"(Ljava/lang/Throwable;)V")?, &[x.get().v(), e.get().v()])?;
            t.exception = x.get();
        }
    }
    r
}

fn init_body(k: K) -> R<()> {
    if !k.super_.is_null() && !k.is_interface() {
        init_class(k.super_)?;
    }
    for f in k.fields.iter() {
        if f.is_static() && f.constant_value != 0 && f.kind == Kind::Ref {
            let c = resolve_string(k, f.constant_value)?;
            f.set_value(c.v());
        }
    }
    if let Some(m) = find_declared(k, vm().n.clinit, vm().n.void_desc) {
        call(m, &[])?;
    }
    Ok(())
}

// ------------------------------------------------------------- objects

#[cold]
pub fn out_of_memory() -> Throw {
    let mut t = cur();
    if vm().oom_error.is_null() {
        eprintln!("jvm8: out of memory during startup");
        std::process::exit(1);
    }
    t.exception = vm().oom_error;
    Throw
}

/// See `heap::alloc`: never collects.
#[inline]
pub fn new_object(k: K) -> R<Ref> {
    let r = heap::alloc(k.object_bytes).ok_or_else(out_of_memory)?;
    unsafe { *r.header() = k.0 };
    Ok(r)
}

pub fn array_bytes(k: K, len: i32) -> u64 {
    8 + ((len as u64 * k.elem.bytes() as u64 + 3) & !3)
}

pub fn new_array(k: K, len: i32) -> R<Ref> {
    if len < 0 {
        return Err(throw("java/lang/NegativeArraySizeException", &len.to_string()));
    }
    let n = array_bytes(k, len);
    if n > u32::MAX as u64 {
        return Err(out_of_memory());
    }
    let r = heap::alloc(n as u32).ok_or_else(out_of_memory)?;
    unsafe { *r.header() = k.0 };
    r.set(heap::LENGTH, len);
    Ok(r)
}
pub fn new_prim_array(kind: Kind, len: usize) -> R<Ref> {
    new_array(prim_array_class(kind), len as i32)
}
pub fn new_byte_array(b: &[u8]) -> R<Ref> {
    let r = new_prim_array(Kind::Byte, b.len())?;
    r.data::<u8>().copy_from_slice(b);
    Ok(r)
}

pub fn clone_object(src: Ref) -> R<Ref> {
    let k = src.klass();
    let n = if k.shape == Shape::Array { array_bytes(k, src.len() as i32) as u32 } else { k.object_bytes };
    let r = heap::alloc(n).ok_or_else(out_of_memory)?;
    unsafe {
        std::ptr::copy_nonoverlapping(src.addr() as *const u32, r.addr() as *mut u32, n as usize / 4);
        *r.header() = k.0;
    }
    Ok(r)
}

/// The java.lang.Class object of `k`, created on first use.
pub fn mirror(mut k: K) -> R<Ref> {
    if k.mirror.is_null() {
        let r = new_object(load_or_throw(vm().n.class)?)?;
        r.set(vm().wk.class_vm, k.0);
        r.set_ref(vm().wk.class_loader, vm().loaders[k.loader as usize]);
        k.mirror = r;
        vm().new_mirrors.push(k);
    }
    Ok(k.mirror)
}
pub fn klass_of_mirror(r: Ref) -> K {
    P::from_raw(r.get(vm().wk.class_vm))
}

// ------------------------------------------------------------- strings

pub fn new_string_utf16(units: &[u16]) -> R<Ref> {
    let sk = match vm().wk.string {
        Some(k) => k,
        None => load_or_throw(vm().n.string)?,
    };
    let ck = match vm().wk.char_array {
        Some(k) => k,
        None => load_or_throw(vm().n.char_array)?,
    };
    let a = new_array(ck, units.len() as i32)?;
    a.data::<u16>().copy_from_slice(units);
    let s = new_object(sk)?;
    s.set_ref(vm().wk.string_value, a);
    Ok(s)
}

/// From (modified or standard) UTF-8.
pub fn new_string(b: &[u8]) -> R<Ref> {
    let mut out: Vec<u16> = Vec::with_capacity(b.len());
    let at = |i: usize| b[i] as u32 & 0x3f;
    let mut i = 0;
    while i < b.len() {
        let b0 = b[i] as u32;
        if b0 < 0x80 {
            out.push(b0 as u16);
            i += 1;
        } else if b0 & 0xe0 == 0xc0 && i + 1 < b.len() {
            out.push(((b0 & 0x1f) << 6 | at(i + 1)) as u16);
            i += 2;
        } else if b0 & 0xf0 == 0xe0 && i + 2 < b.len() {
            out.push(((b0 & 0xf) << 12 | at(i + 1) << 6 | at(i + 2)) as u16);
            i += 3;
        } else if b0 & 0xf8 == 0xf0 && i + 3 < b.len() {
            let c = ((b0 & 7) << 18 | at(i + 1) << 12 | at(i + 2) << 6 | at(i + 3)).wrapping_sub(0x10000);
            out.push(0xd800 + (c >> 10) as u16);
            out.push(0xdc00 + (c & 0x3ff) as u16);
            i += 4;
        } else {
            out.push(0xfffd);
            i += 1;
        }
    }
    new_string_utf16(&out)
}

/// A string's characters. Valid until the next safepoint.
pub fn string_chars(s: Ref) -> &'static [u16] {
    let a = s.get_ref(vm().wk.string_value);
    if a.is_null() { &[] } else { a.data::<u16>() }
}

/// `modified`: JVM modified UTF-8, which strings are interned in; otherwise
/// standard UTF-8 with surrogate pairs combined.
pub fn utf8(s: Ref, modified: bool) -> Vec<u8> {
    utf16_to_utf8(string_chars(s), modified)
}
pub fn utf16_to_utf8(chars: &[u16], modified: bool) -> Vec<u8> {
    let mut out = Vec::with_capacity(chars.len());
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i] as u32;
        if c < 0x80 && (c != 0 || !modified) {
            out.push(c as u8);
        } else if c < 0x800 {
            out.extend_from_slice(&[0xc0 | (c >> 6) as u8, 0x80 | (c & 0x3f) as u8]);
        } else if !modified && (0xd800..0xdc00).contains(&c) && chars.get(i + 1).is_some_and(|d| (0xdc00..0xe000).contains(d)) {
            let cp = 0x10000 + ((c - 0xd800) << 10) + (chars[i + 1] as u32 - 0xdc00);
            out.extend_from_slice(char::from_u32(cp).unwrap().encode_utf8(&mut [0; 4]).as_bytes());
            i += 1;
        } else {
            out.extend_from_slice(&[0xe0 | (c >> 12) as u8, 0x80 | (c >> 6 & 0x3f) as u8, 0x80 | (c & 0x3f) as u8]);
        }
        i += 1;
    }
    out
}
/// A Java string as Rust text (for paths, properties, messages).
pub fn text(s: Ref) -> String {
    String::from_utf8_lossy(&utf8(s, false)).into_owned()
}

fn intern_cell(s: Str) -> R<P<Ref>> {
    if let Some(&c) = vm().intern_map.get(&s) {
        return Ok(c);
    }
    let c = new_cell(new_string(s.get())?);
    vm().intern_map.insert(s, c);
    Ok(c)
}
/// String.intern()
pub fn intern_string(s: Ref) -> Ref {
    let key = intern(&utf8(s, true));
    *vm().intern_map.entry(key).or_insert_with(|| new_cell(s)).get()
}
pub fn interned(s: &[u8]) -> R<Ref> {
    Ok(*intern_cell(intern(s))?)
}

// ------------------------------------------------------------- exceptions

/// Create and throw `class(msg)`; use as `Err(throw(...))`.
#[cold]
pub fn throw(class: &str, msg: &str) -> Throw {
    throw_opt(class, Some(msg))
}
#[cold]
pub fn throw_new(class: &str) -> Throw {
    throw_opt(class, None)
}
pub fn throw_opt(class: &str, msg: Option<&str>) -> Throw {
    let Err(e) = try_throw(class, msg);
    e
}
fn try_throw(class: &str, msg: Option<&str>) -> R<std::convert::Infallible> {
    let k = boot_class(class.as_bytes())?;
    init_class(k)?;
    let x = handle(new_object(k)?);
    let msg = match msg {
        Some(m) => new_string(m.as_bytes())?,
        None => Ref::NULL,
    };
    if let Some(m) = find_declared(k, vm().n.init, vm().n.string_ctor) {
        call(m, &[x.get().v(), msg.v()])?;
    } else if let Some(m) = find_declared(k, vm().n.init, intern(b"(Ljava/lang/Object;)V")) {
        call(m, &[x.get().v(), msg.v()])?; // AssertionError
    } else {
        call(declared(k, b"<init>", b"()V")?, &[x.get().v()])?;
    }
    cur().exception = x.get();
    Err(Throw)
}
#[cold]
pub fn npe() -> Throw {
    throw_new("java/lang/NullPointerException")
}

/// A class's name with dots, as Java shows it.
pub fn dotted(k: K) -> String {
    k.name.show().to_string().replace('/', ".")
}

// ------------------------------------------------------------- handles

/// Keeps a reference alive and up to date across anything that can run Java
/// code (and so the GC). Handles are popped in reverse order of creation,
/// which Rust's drop order gives for local variables.
pub struct Handle {
    t: T,
    i: usize,
}
pub fn handle(r: Ref) -> Handle {
    let mut t = cur();
    t.handles.push(r);
    Handle { t, i: t.handles.len() - 1 }
}
impl Handle {
    #[inline]
    pub fn get(&self) -> Ref {
        self.t.handles[self.i]
    }
}
impl Drop for Handle {
    fn drop(&mut self) {
        self.t.handles.truncate(self.i);
    }
}

// ------------------------------------------------------------- GC roots

/// Calls `f` on every root that may refer to an object at `lo` or above:
/// where the young generation starts, or all of the heap. Never twice on
/// the same one.
pub fn visit_roots(lo: u32, full: bool, mut f: impl FnMut(*mut u32)) {
    let v = vm();
    for t in v.threads.iter_mut() {
        f(&raw mut t.exception.0);
        f(&raw mut t.java_thread.0);
        for r in t.handles.iter_mut() {
            f(&raw mut r.0);
        }
        crate::stack::visit(*t, &mut f);
    }
    for r in v.loaders.iter_mut() {
        f(&raw mut r.0);
    }
    v.new_mirrors.sort_unstable_by_key(|k| k.0);
    v.new_mirrors.dedup();
    let classes: &mut [K] = if full { &mut v.classes } else { &mut v.new_mirrors };
    classes.iter_mut().for_each(|k| {
        f(&raw mut k.mirror.0);
        f(&raw mut k.protection_domain.0);
    });
    let n = v.cells.chunks.len();
    for (i, c) in v.cells.chunks.iter_mut().enumerate() {
        let used = if i + 1 == n { v.cells.used } else { CELLS };
        for some in c[..used].chunks_mut(16) {
            // Few are young: this skips the others many at a time.
            if some.iter().fold(false, |any, r| any | (r.0 >= lo)) {
                some.iter_mut().for_each(|r| f(&raw mut r.0));
            }
        }
    }
    f(&raw mut v.oom_error.0);
    f(&raw mut v.system_group.0);
    f(&raw mut v.main_group.0);
}

// ------------------------------------------------------------- calls

/// Call a method; `args` holds one raw slot per argument, `this` first.
pub fn call(m: M, args: &[u64]) -> R<u64> {
    debug_assert_eq!(args.len(), m.argc as usize, "{}", *m);
    crate::interp::call_java(m, args)
}

/// Call the method `recv`'s class has for `name` and `desc`.
pub fn call_virtual(recv: Ref, name: &[u8], desc: &[u8], args: &[u64]) -> R<u64> {
    if recv.is_null() {
        return Err(npe());
    }
    let k = recv.klass();
    let m = find_method(k, intern(name), intern(desc)).ok_or_else(|| throw("java/lang/NoSuchMethodError", &Show(name).to_string()))?;
    call(select(k, m), args)
}

pub fn call_static(class: &[u8], name: &[u8], desc: &[u8], args: &[u64]) -> R<u64> {
    let k = boot_class(class)?;
    let m = find_method(k, intern(name), intern(desc))
        .ok_or_else(|| throw("java/lang/NoSuchMethodError", &format!("{}.{}{}", Show(class), Show(name), Show(desc))))?;
    if k.state == State::Initialized {
        return call(m, args);
    }
    // The class initializer can move the arguments.
    let refs = args.iter().zip(param_kinds(desc)).enumerate().filter(|(_, (_, k))| *k == Kind::Ref);
    let refs: Vec<_> = refs.map(|(i, (&v, _))| (i, handle(Ref(v as u32)))).collect();
    init_class(k)?;
    let mut args = args.to_vec();
    for (i, r) in &refs {
        args[*i] = r.get().v();
    }
    call(m, &args)
}

pub fn get_static(class: &[u8], name: &[u8], desc: &[u8]) -> R<u64> {
    let k = boot_class(class)?;
    init_class(k)?;
    let f = find_field(k, intern(name), intern(desc)).ok_or_else(|| throw("java/lang/NoSuchFieldError", &Show(name).to_string()))?;
    Ok(f.value())
}

/// The class of a field descriptor as seen from a class of `loader`.
pub fn class_for_desc(loader: u32, desc: &[u8]) -> R<K> {
    match desc[0] {
        b'L' => load_class_from(loader, intern(&desc[1..desc.len() - 1]), true),
        b'[' => load_class_from(loader, intern(desc), true),
        c => Ok(primitive_class(Kind::from_desc(c))),
    }
}

/// Offset of a field the VM knows to exist.
pub fn field_offset(k: K, name: &[u8], desc: &[u8]) -> u32 {
    match find_field(k, intern(name), intern(desc)) {
        Some(f) => f.offset,
        None => panic!("no field {}.{}", k.name.show(), Show(name)),
    }
}
/// The same for a boot class, looked up once per use site.
#[macro_export]
macro_rules! offset {
    ($class:expr, $name:expr, $desc:expr) => {{
        static OFF: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
        let mut o = OFF.load(std::sync::atomic::Ordering::Relaxed);
        if o == 0 {
            o = $crate::vm::field_offset($crate::vm::boot_class($class)?, $name, $desc);
            OFF.store(o, std::sync::atomic::Ordering::Relaxed);
        }
        o
    }};
}

/// A class the VM makes up (for a lambda), a subclass of Object seen as if
/// next to `near`.
#[allow(clippy::too_many_arguments)]
pub fn make_class(name: Str, near: K, ifaces: Vec<K>, fields: &'static mut [Field], refs: Vec<u16>, size: u32, methods: &'static mut [Method], cp: ConstantPool) -> K {
    let object = vm().wk.object.unwrap();
    let mut k = blank_klass(name, Shape::Instance);
    k.flags = Flags(0x1031);
    k.super_ = object;
    k.loader = near.loader;
    k.protection_domain = near.protection_domain;
    k.all_interfaces = all_interfaces(object, &ifaces);
    k.interfaces = arena::alloc_slice(ifaces);
    k.fields = fields;
    k.gc_info = refs.len() as u32;
    k.ref_offsets = arena::alloc_slice(refs);
    k.object_bytes = size;
    k.methods = methods;
    k.cp = cp;
    let p = place_klass(k, object.vtable());
    vm().new_mirrors.push(p);
    register_class(p);
    p
}
