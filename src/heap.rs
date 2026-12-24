//! The Java heap and its mark-compact garbage collector.
//!
//! One contiguous, lazily committed region at a fixed low address. A `Ref`
//! is an object's address.
//!
//!   instance: [header][fields, packed by size, 4-byte aligned at most ...]
//!   array:    [header][length][elements at their natural size ...]
//!   (+1 trailing word with the identity hash, only if the object was
//!    hashed and later moved)
//!
//! The header is one u32: the class's address, whose low 3 bits hold the
//! mark bit and the identity hash state.
//!
//! GC: stop-the-world, sliding mark-compact, generational by "sticky mark
//! bits": everything allocated since the last collection, [young_start,
//! top), is the young generation. A minor collection marks only young
//! objects (from the roots plus the remembered old objects) and slides the
//! survivors down onto the old generation's end. That makes them old, except
//! for those from the last quarter: they were just made, and most of them
//! are about to die, so they stay young until the next collection.
//! The write barrier remembers an old object the first time a reference to
//! a young one is stored in it; outside a collection an old object's mark
//! bit means "remembered". A full collection is the same code over the
//! whole heap, once the old generation outgrows its limit.
//!
//! Forwarding addresses are computed from a side table built during the
//! collection: per 64-word block, the new address of the block's start and
//! a bitmap of live words. It costs 12 bytes per 256 bytes of collected heap.
//!
//! A collection with much to do shares each phase among threads: marking
//! takes work from a common pool, the table and the references are updated
//! in chunks of the heap, and a chunk slides once the ones that its objects
//! move over have moved.
//!
//! Allocation bumps `Thread::top` up to `Thread::limit`; the memory between
//! them is already zero. Compiled code does this inline. The window moves on
//! in 64 KB steps, so an object's memory is zeroed shortly before its use.
use crate::arena;
use crate::types::*;
use crate::vm::{K, Klass, cur, vm};
use rustc_hash::FxHashMap;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicUsize, Ordering::*};
use std::sync::{Condvar, Mutex};

pub const MARK: u32 = 1;
const HASH_MASK: u32 = 6;
const HASHED: u32 = 2;
const HASH_MOVED: u32 = 4;
pub const KLASS_MASK: u32 = !7;

pub const LENGTH: u32 = 4;
pub const DATA: u32 = 8;

const WINDOW: u32 = 64 << 10;

/// Set in `Klass::gc_info` for arrays, and for arrays of references. The
/// rest is the element size, or the number of reference fields.
pub const GC_ARRAY: u32 = 1 << 31;
pub const GC_REF_ARRAY: u32 = 1 << 30;
/// Set for java.lang.ref.SoftReference, or WeakReference and
/// PhantomReference, and their subclasses.
pub const GC_SOFT: u32 = 1 << 29;
pub const GC_WEAK: u32 = 1 << 28;

impl Ref {
    #[inline(always)]
    pub fn addr(self) -> usize {
        self.0 as usize
    }
    #[inline(always)]
    pub fn header(self) -> *mut u32 {
        debug_assert!(self.0 != 0);
        self.addr() as *mut u32
    }
    #[inline(always)]
    pub fn klass(self) -> K {
        unsafe { P::from_raw(*self.header() & KLASS_MASK) }
    }
    #[inline(always)]
    pub fn get<T: Copy>(self, off: u32) -> T {
        debug_assert!(self.0 != 0);
        unsafe { ((self.addr() + off as usize) as *const T).read_unaligned() }
    }
    /// Store a primitive (references: `set_ref`).
    #[inline(always)]
    pub fn set<T: Copy>(self, off: u32, v: T) {
        debug_assert!(self.0 != 0);
        unsafe { ((self.addr() + off as usize) as *mut T).write_unaligned(v) }
    }
    pub fn get_ref(self, off: u32) -> Ref {
        self.get(off)
    }
    pub fn set_ref(self, off: u32, v: Ref) {
        self.set(off, v);
        barrier(self, v);
    }
    #[inline(always)]
    pub fn len(self) -> usize {
        self.get::<u32>(LENGTH) as usize
    }
    /// The elements of an array. Valid until the next safepoint. Objects are
    /// only 4-byte aligned: see `wide` for long[] and double[].
    pub fn data<T>(self) -> &'static mut [T] {
        const { assert!(align_of::<T>() <= 4) }
        unsafe { std::slice::from_raw_parts_mut((self.addr() + DATA as usize) as *mut T, self.len()) }
    }
    /// Element `i` of a long[] or double[].
    pub fn wide(self, i: usize) -> u64 {
        assert!(i < self.len());
        unsafe { (self.data_ptr() as *const u64).add(i).read_unaligned() }
    }
    pub fn set_wide(self, i: usize, v: u64) {
        assert!(i < self.len());
        unsafe { (self.data_ptr() as *mut u64).add(i).write_unaligned(v) }
    }
    /// Raw pointer to element data, which is only 4-byte aligned.
    pub fn data_ptr(self) -> *mut u8 {
        (self.addr() + DATA as usize) as *mut u8
    }
    pub fn elem(self, i: usize) -> Ref {
        self.data::<Ref>()[i]
    }
    pub fn set_elem(self, i: usize, v: Ref) {
        self.data::<Ref>()[i] = v;
        barrier(self, v);
    }
}

/// Call after storing `v` into a reference field or element of `obj`.
#[inline(always)]
pub fn barrier(obj: Ref, v: Ref) {
    let young = cur().young_start;
    if obj.0 < young && v.0 >= young {
        remember(obj);
    }
}
/// Barrier for a store of possibly many references into `obj`.
pub fn barrier_all(obj: Ref) {
    if obj.0 < cur().young_start {
        remember(obj);
    }
}
#[cold]
pub fn remember(obj: Ref) {
    remember_old(&mut vm().heap.remembered, obj);
}
fn remember_old(list: &mut Vec<Ref>, obj: Ref) {
    let h = obj.header();
    unsafe {
        if *h & MARK == 0 {
            *h |= MARK;
            list.push(obj);
        }
    }
}

pub struct Heap {
    pub end: u32,
    /// A full collection follows a minor one when the old generation has
    /// grown past this.
    soft_limit: u32,
    min_soft: u32,
    /// Young generation size that triggers a minor collection (0: not
    /// generational). Follows the old generation up to `nursery_max`.
    nursery: u32,
    nursery_max: u32,
    /// First address of the young generation; 0 turns the barrier off.
    pub young_start: u32,
    pub top: u32,
    pub limit: u32,
    remembered: Vec<Ref>,
    /// The side table of minor collections, all zero between them.
    table: Vec<Block>,
    /// What the last minor collection found alive, in bytes.
    survived: u32,
    /// How many threads collect more than `parallel` bytes.
    pub threads: usize,
    pub parallel: u32,
    /// Kept free at the end of the heap for VM code.
    reserve: u32,
    pub full_requested: bool,
    /// The next full collection clears all soft references.
    pub clear_soft: bool,
    /// What the last full collection left below the limit.
    spare: u32,
    pub minor_count: u32,
    pub full_count: u32,
    pub minor_ns: u64,
    pub full_ns: u64,
    pub verbose: bool,
    pub verify: bool,
}

const NURSERY_MIN: u32 = 2 << 20;

impl Heap {
    pub fn new(max: usize, initial: usize, nursery: Option<usize>) -> Heap {
        let max = (max.min(arena::HEAP_END - arena::HEAP_START) & !0xffff).max(1 << 20);
        let start = arena::map_heap(max) as u32;
        // Default young generation: an eighth of the heap, 256 KB to 32 MB.
        let nursery_max = nursery.unwrap_or((max / 8).clamp(256 << 10, 32 << 20)).min(max / 2) as u32;
        let soft = start + initial.min(max) as u32;
        Heap {
            end: start + max as u32,
            soft_limit: soft,
            min_soft: initial.min(max) as u32,
            nursery: nursery_max.min(NURSERY_MIN),
            nursery_max,
            young_start: if nursery_max != 0 { start } else { 0 },
            top: start,
            limit: start,
            remembered: vec![],
            table: vec![],
            threads: std::thread::available_parallelism().map_or(1, |n| n.get().min(4)),
            survived: 0,
            parallel: 24 << 20,
            reserve: 0,
            full_requested: false,
            clear_soft: false,
            spare: u32::MAX,
            minor_count: 0,
            full_count: 0,
            minor_ns: 0,
            full_ns: 0,
            verbose: false,
            verify: false,
        }
    }
    pub fn max_bytes(&self) -> usize {
        self.end as usize - arena::HEAP_START
    }
    pub fn used(&self) -> usize {
        cur().top as usize - arena::HEAP_START
    }
    /// What the heap may grow to before a full collection.
    pub fn committed(&self) -> usize {
        (self.soft_limit as usize).max(cur().top as usize) - arena::HEAP_START
    }
    /// Where allocation should stop for a collection.
    fn trigger(&self) -> u32 {
        let t = if self.nursery != 0 { self.young_start.saturating_add(self.nursery) } else { self.soft_limit };
        t.min(self.end - self.reserve)
    }
    /// Room that VM code needs, as it cannot collect when it allocates.
    fn wanted_reserve(&self) -> u32 {
        (self.max_bytes() as u32 / 64).clamp(64 << 10, 4 << 20)
    }
}

/// Would allocating `bytes` more call for a collection first?
#[inline]
pub fn wants_gc(bytes: u32) -> bool {
    let h = &vm().heap;
    h.full_requested || cur().top as u64 + bytes as u64 > h.trigger() as u64
}

/// Allocate `bytes` (a multiple of 4) of zeroed memory. Never collects:
/// only calls into Java code and compiled code's own allocations do, so VM
/// code may hold plain `Ref`s between those. None: the heap is full.
#[inline]
pub fn alloc(bytes: u32) -> Option<Ref> {
    let mut t = cur();
    let start = t.top;
    if bytes <= t.limit - start {
        t.top = start + bytes;
        return Some(Ref(start));
    }
    alloc_slow(bytes)
}

#[cold]
fn alloc_slow(bytes: u32) -> Option<Ref> {
    let mut t = cur();
    let h = &mut vm().heap;
    let start = t.top;
    let end = start as u64 + bytes as u64;
    if end > h.end as u64 {
        h.full_requested = true;
        return None;
    }
    let end = end as u32;
    let next = end.saturating_add(WINDOW).min(h.trigger()).max(end);
    unsafe { std::ptr::write_bytes(t.limit as usize as *mut u8, 0, (next - t.limit) as usize) };
    t.limit = next;
    t.top = end;
    Some(Ref(start))
}

#[inline(always)]
fn size_of_object(a: u32, hd: u32) -> u32 {
    let k: P<Klass> = P::from_raw(hd & KLASS_MASK);
    let info = k.gc_info;
    let base = if info & GC_ARRAY != 0 {
        let len = Ref(a).get::<u32>(LENGTH) as u64;
        8 + ((len * (info & 0xf) as u64 + 3) & !3) as u32
    } else {
        k.object_bytes
    };
    base + ((hd & HASH_MASK) & HASH_MOVED)
}

fn address_hash(a: u32) -> i32 {
    let x = (a >> 2).wrapping_mul(0x9E3779B1);
    ((x ^ (x >> 15)) & 0x7fff_ffff) as i32
}

pub fn identity_hash(r: Ref) -> i32 {
    let h = r.header();
    let hd = unsafe { *h };
    if hd & HASH_MOVED != 0 {
        return r.get(size_of_object(r.0, hd) - 4);
    }
    unsafe { *h = hd | HASHED };
    address_hash(r.0)
}

// ---------------------------------------------------------------- GC

const BLOCK: u32 = 256;

/// 64 words of the collected part of the heap.
#[derive(Default)]
#[repr(C)]
struct Block {
    /// Where its live words go. Bit 0: some objects here grow (see
    /// `Collector::grew`).
    base: AtomicU32,
    /// A bitmap of the live words.
    live: [AtomicU32; 2],
}
impl Block {
    #[inline(always)]
    fn live(&self) -> u64 {
        // Nobody writes while this is of interest.
        unsafe { (self.live.as_ptr() as *const u64).read_unaligned() }
    }
}

/// A piece of the collected part that one thread works on at a time. What
/// it knows of are the live objects that start there.
struct Chunk {
    /// The first one, or NONE.
    first: AtomicU32,
    /// Where the last one ends.
    end: AtomicU32,
    moved: AtomicBool,
}
const NONE: u32 = u32::MAX;

pub struct Collector {
    lo: u32,
    top: u32,
    blocks: Vec<Block>,
    chunks: Vec<Chunk>,
    chunk_shift: u32,
    /// Hashed objects that move need one more word to keep the hash, which
    /// came from their address: for some blocks, the first words of such.
    grew: FxHashMap<u32, u64>,
    /// Objects from here on stay young...
    young_from: u32,
    /// Soft references that were used since then count as strong.
    soft_since: i64,
    /// ...and will be from here on.
    young: u32,
}

/// A thread's part in marking.
struct Marker<'a> {
    c: &'a Collector,
    /// Found, but not looked at.
    stack: Vec<u32>,
    /// Objects that have an identity hash.
    hashed: Vec<u32>,
    /// References that do not keep what they refer to.
    weak: Vec<u32>,
}

/// What marking threads have to spare for others.
struct Pool {
    state: Mutex<Spare>,
    wake: Condvar,
    /// Threads that wait for work.
    hungry: AtomicUsize,
}
struct Spare {
    stacks: Vec<Vec<u32>>,
    idle: usize,
    threads: usize,
}
impl Pool {
    fn give(&self, stack: Vec<u32>) {
        self.state.lock().unwrap().stacks.push(stack);
        self.wake.notify_one();
    }
    /// None: nobody has anything left.
    fn take(&self) -> Option<Vec<u32>> {
        let mut s = self.state.lock().unwrap();
        s.idle += 1;
        loop {
            if let Some(stack) = s.stacks.pop() {
                s.idle -= 1;
                self.hungry.store(s.idle, Relaxed);
                return Some(stack);
            }
            if s.idle == s.threads {
                self.wake.notify_all();
                return None;
            }
            self.hungry.store(s.idle, Relaxed);
            s = self.wake.wait(s).unwrap();
        }
    }
}

/// Runs `work` on this thread and up to `n` - 1 more; `missing` for each one
/// that the system refuses.
fn on_threads(n: usize, work: impl Fn() + Sync, missing: impl Fn()) {
    std::thread::scope(|s| {
        for _ in 1..n {
            if std::thread::Builder::new().name("GC".into()).spawn_scoped(s, &work).is_err() {
                missing();
            }
        }
        work();
    });
}
/// Calls `f` with each of 0..n, started in that order, on `threads` threads.
fn share_out(threads: usize, n: usize, f: impl Fn(usize) + Sync) {
    let next = AtomicUsize::new(0);
    let work = || {
        loop {
            let i = next.fetch_add(1, Relaxed);
            if i >= n {
                return;
            }
            f(i);
        }
    };
    if threads == 1 { work() } else { on_threads(threads, work, || ()) }
}

/// Methods that are compiled twice, once to count bits with the instruction
/// for that. Not every x86-64 processor has it, and doing without takes much
/// longer.
macro_rules! counting {
    ($($name:ident = $body:ident($($a:ident: $t:ty),*) $(-> $r:ty)?;)*) => {
        impl Collector {
            $(fn $name(&self, $($a: $t),*) $(-> $r)? {
                #[cfg(target_arch = "x86_64")]
                {
                    #[target_feature(enable = "popcnt")]
                    fn with_popcnt(c: &Collector, $($a: $t),*) $(-> $r)? {
                        c.$body($($a),*)
                    }
                    if std::arch::is_x86_feature_detected!("popcnt") {
                        return unsafe { with_popcnt(self, $($a),*) };
                    }
                }
                self.$body($($a),*)
            })*
        }
    };
}
counting! {
    update_roots = update_roots_(slots: &[usize]);
    update_old = update_old_(list: &[Ref]) -> Vec<Ref>;
    update_chunk = update_chunk_(i: usize) -> Vec<Ref>;
    move_chunk = move_chunk_(i: usize, moves: &[(u32, u32)]);
}

#[inline(always)]
fn prefetch(a: usize) {
    #[cfg(target_arch = "x86_64")]
    unsafe {
        std::arch::x86_64::_mm_prefetch::<{ std::arch::x86_64::_MM_HINT_T0 }>(a as *const i8)
    };
    #[cfg(not(target_arch = "x86_64"))]
    let _ = a;
}

/// What to do with a reference slot. A trait, as closures do not get compiled
/// for the same processor as the code around them.
trait Visitor {
    fn slot(&mut self, s: *mut u32);
    /// The object at `a` is a soft or weak reference. True if that was all
    /// there is to do.
    fn reference(&mut self, _a: u32, _k: K) -> bool {
        false
    }
}

/// Shows `v` every reference slot of the object at `a`.
#[inline(always)]
fn visit_refs(a: u32, v: &mut impl Visitor) {
    let k = Ref(a).klass();
    let info = k.gc_info;
    if info & GC_ARRAY != 0 {
        if info & GC_REF_ARRAY != 0 {
            let p = (a + DATA) as usize as *mut u32;
            for i in 0..Ref(a).len() {
                v.slot(unsafe { p.add(i) });
            }
        }
        return;
    }
    if info & (GC_SOFT | GC_WEAK) != 0 && v.reference(a, k) {
        return;
    }
    for &off in k.get().ref_offsets.iter() {
        v.slot((a + off as u32) as usize as *mut u32);
    }
}

impl Visitor for Marker<'_> {
    #[inline(always)]
    fn slot(&mut self, slot: *mut u32) {
        let r = unsafe { *slot };
        if r < self.c.lo {
            return; // null, or old during a minor collection
        }
        if cfg!(debug_assertions) {
            self.check(slot, r);
        }
        prefetch(r as usize);
        self.stack.push(r);
    }
    fn reference(&mut self, a: u32, k: K) -> bool {
        let w = &vm().wk;
        let at = |off: u32| (a + off) as usize as *mut u32;
        // Null, or old during a minor collection, or enqueued already.
        if unsafe { *at(w.ref_referent) < self.c.lo || *at(w.ref_next) != 0 } {
            return false;
        }
        if k.gc_info & GC_SOFT != 0 && Ref(a).get::<i64>(w.soft_timestamp) >= self.c.soft_since {
            return false;
        }
        self.weak.push(a);
        for &off in k.get().ref_offsets.iter().filter(|&&o| o as u32 != w.ref_referent) {
            self.slot(at(off as u32));
        }
        true
    }
}

/// Points references at their objects' new homes.
struct Updater<'a> {
    c: &'a Collector,
    /// The next ones, whose blocks are on their way from memory.
    ring: [*mut u32; 16],
    n: usize,
    /// Did it see a reference to an object that stays young?
    young: bool,
}
impl Visitor for Updater<'_> {
    #[inline(always)]
    fn slot(&mut self, slot: *mut u32) {
        let r = unsafe { *slot };
        if r < self.c.lo {
            return;
        }
        self.young |= r >= self.c.young_from;
        prefetch(&raw const self.c.blocks[((r - self.c.lo) / BLOCK) as usize] as usize);
        let first = std::mem::replace(&mut self.ring[self.n % 16], slot);
        self.n += 1;
        self.c.update(first);
    }
}
impl Updater<'_> {
    #[inline(always)]
    fn finish(&mut self) {
        for slot in std::mem::replace(&mut self.ring, [std::ptr::null_mut(); 16]) {
            self.c.update(slot);
        }
    }
}

/// The live objects of a chunk: address, header and size.
struct Objects<'a> {
    c: &'a Collector,
    at: u32,
    limit: u32,
}
impl Iterator for Objects<'_> {
    type Item = (u32, u32, u32);
    #[inline(always)]
    fn next(&mut self) -> Option<(u32, u32, u32)> {
        let a = if self.at == NONE { NONE } else { self.c.next_live(self.at) };
        if a >= self.limit {
            return None;
        }
        let hd = unsafe { *Ref(a).header() };
        let size = size_of_object(a, hd);
        self.at = a + size;
        Some((a, hd, size))
    }
}

impl Marker<'_> {
    fn check(&self, slot: *mut u32, r: u32) {
        if r & 3 == 0 && r < self.c.top {
            let k = Ref(r).klass();
            if k.0 as usize >= arena::META_START && k.magic == crate::vm::KLASS_MAGIC {
                return;
            }
        }
        panic!("GC: slot {slot:?} holds bad ref {r:#x} (top {:#x})", self.c.top);
    }

    /// Mark everything reachable from the gray stack. Popped objects pass
    /// through a small FIFO, so each header was prefetched a few objects
    /// before it is examined. With a pool, other threads mark as well.
    fn drain<const SHARED: bool>(&mut self, pool: Option<&Pool>) {
        const N: usize = 16;
        /// Shorter stacks are not worth sharing.
        const SPARE: usize = 512;
        let mut ring = [0u32; N];
        let (mut head, mut count) = (0, 0);
        loop {
            while count < N {
                let Some(r) = self.stack.pop() else { break };
                prefetch(r as usize);
                ring[(head + count) % N] = r;
                count += 1;
            }
            if count == 0 {
                return;
            }
            let a = ring[head];
            head = (head + 1) % N;
            count -= 1;
            let h = Ref(a).header();
            let mut hd = unsafe { *h };
            if hd & MARK != 0 {
                continue;
            }
            if SHARED {
                hd = unsafe { AtomicU32::from_ptr(h) }.fetch_or(MARK, Relaxed);
                if hd & MARK != 0 {
                    continue;
                }
                let p = pool.unwrap();
                if self.stack.len() > SPARE && p.hungry.load(Relaxed) > 0 {
                    // The oldest entries lead to the most.
                    let newer = self.stack.split_off(self.stack.len() / 2);
                    p.give(std::mem::replace(&mut self.stack, newer));
                }
            } else {
                unsafe { *h = hd | MARK };
            }
            self.c.set_live::<SHARED>(a, size_of_object(a, hd));
            if hd & HASH_MASK == HASHED {
                self.hashed.push(a);
            }
            visit_refs(a, self);
        }
    }

    /// Marks everything there is, on `threads` threads. Returns `hashed` and
    /// `weak`.
    fn finish(mut self, threads: usize) -> (Vec<u32>, Vec<u32>) {
        if threads == 1 {
            self.drain::<false>(None);
            return (self.hashed, self.weak);
        }
        let stacks = self.stack.chunks(1024).map(|s| s.to_vec()).collect();
        let pool = Pool { state: Mutex::new(Spare { stacks, idle: 0, threads }), wake: Condvar::new(), hungry: AtomicUsize::new(0) };
        let found = Mutex::new((self.hashed, self.weak));
        let work = || {
            let mut m = Marker { c: self.c, stack: vec![], hashed: vec![], weak: vec![] };
            while let Some(stack) = pool.take() {
                m.stack = stack;
                m.drain::<true>(Some(&pool));
            }
            let mut f = found.lock().unwrap();
            f.0.append(&mut m.hashed);
            f.1.append(&mut m.weak);
        };
        on_threads(threads, work, || {
            pool.state.lock().unwrap().threads -= 1;
        });
        found.into_inner().unwrap()
    }
}

impl Collector {
    /// `table` must be all zero; a longer one is made if needed.
    fn new(lo: u32, top: u32, mut table: Vec<Block>) -> Collector {
        let n = ((top - lo) / BLOCK + 1) as usize;
        if table.len() < n {
            table = unsafe { Box::new_zeroed_slice(n).assume_init() }.into_vec();
            let start = table.as_ptr() as usize;
            arena::huge_pages(start, start + n * size_of::<Block>());
        }
        let shift = ((top - lo) / 64).next_power_of_two().clamp(BLOCK, 1 << 20).trailing_zeros();
        let chunk = |_| Chunk { first: AtomicU32::new(NONE), end: AtomicU32::new(0), moved: AtomicBool::new(false) };
        let chunks = (0..=(top - lo) >> shift).map(chunk).collect();
        Collector { lo, top, blocks: table, chunks, chunk_shift: shift, grew: FxHashMap::default(), young_from: top, soft_since: i64::MIN, young: top }
    }

    #[inline(always)]
    fn set_live<const SHARED: bool>(&self, from: u32, bytes: u32) {
        let first = &self.chunks[((from - self.lo) >> self.chunk_shift) as usize].first;
        if from < first.load(Relaxed) {
            if SHARED {
                first.fetch_min(from, Relaxed);
            } else {
                first.store(from, Relaxed);
            }
        }
        let mut w = (from - self.lo) / 4;
        let end = w + bytes / 4;
        while w < end {
            let bit = w % 32;
            let n = (end - w).min(32 - bit);
            let bits = (!0u32 >> (32 - n)) << bit;
            let live = &self.blocks[(w / 64) as usize].live[(w / 32 % 2) as usize];
            if SHARED {
                live.fetch_or(bits, Relaxed);
            } else {
                live.store(live.load(Relaxed) | bits, Relaxed);
            }
            w += n;
        }
    }

    /// Decides where live objects go: one after the other. Returns the end
    /// of the last one.
    fn place(&mut self, mut hashed: Vec<u32>) -> u32 {
        hashed.sort_unstable();
        let mut hashed = hashed.into_iter().peekable();
        let mut to = self.lo;
        let n = ((self.top - self.lo) / BLOCK + 1) as usize;
        for (i, b) in self.blocks[..n].iter().enumerate() {
            let live = b.live();
            let start = self.lo + i as u32 * BLOCK;
            let mut grew = 0u64;
            while let Some(a) = hashed.next_if(|a| a - start < BLOCK) {
                let bit = 1u64 << ((a - start) / 4);
                let words = (live & (bit - 1)).count_ones() + (grew & (bit - 1)).count_ones();
                if to + 4 * words < a {
                    grew |= bit;
                }
            }
            b.base.store(to | (grew != 0) as u32, Relaxed);
            if grew != 0 {
                self.grew.insert(i as u32, grew);
            }
            to += 4 * (live.count_ones() + grew.count_ones());
        }
        to
    }

    /// Lets objects allocated at `from` or later stay young, as they had
    /// little time to die yet.
    fn stay_young(&mut self, from: u32) {
        let at = (from - self.lo).div_ceil(1 << self.chunk_shift).max(1) as usize;
        let first = |c: &Chunk| c.first.load(Relaxed);
        if let Some(a) = self.chunks.iter().skip(at).map(first).find(|&a| a != NONE) {
            self.young_from = a;
            self.young = self.forward(a);
        }
    }

    #[inline(always)]
    pub fn forward(&self, old: u32) -> u32 {
        if old < self.lo {
            return old;
        }
        let rel = old - self.lo;
        let b = &self.blocks[(rel / BLOCK) as usize];
        let below = (1u64 << (rel % BLOCK / 4)) - 1;
        let base = b.base.load(Relaxed);
        let mut words = (b.live() & below).count_ones();
        if base & 1 != 0 {
            words += (self.grew[&(rel / BLOCK)] & below).count_ones();
        }
        (base & !1) + 4 * words
    }
    /// Points a reference at its object's new home. Null: there is none.
    #[inline(always)]
    fn update(&self, slot: *mut u32) {
        if !slot.is_null() {
            unsafe { *slot = self.forward(*slot) };
        }
    }
    fn updater(&self) -> Updater<'_> {
        Updater { c: self, ring: [std::ptr::null_mut(); 16], n: 0, young: false }
    }
    pub fn is_live(&self, r: u32) -> bool {
        r < self.lo || unsafe { *Ref(r).header() & MARK != 0 }
    }

    /// The first live object at or after `from`, or the heap's top.
    fn next_live(&self, from: u32) -> u32 {
        let rel = from - self.lo;
        let mut bi = (rel / BLOCK) as usize;
        let Some(b) = self.blocks.get(bi) else { return self.top };
        let mut bits = b.live() & (!0u64 << (rel % BLOCK / 4));
        while bits == 0 {
            bi += 1;
            let Some(b) = self.blocks.get(bi) else { return self.top };
            bits = b.live();
        }
        self.lo + bi as u32 * BLOCK + bits.trailing_zeros() * 4
    }

    #[inline(always)]
    fn objects(&self, i: usize) -> Objects<'_> {
        let limit = self.lo as u64 + ((i as u64 + 1) << self.chunk_shift);
        Objects { c: self, at: self.chunks[i].first.load(Relaxed), limit: limit.min(self.top as u64) as u32 }
    }
    #[inline(always)]
    fn update_roots_(&self, slots: &[usize]) {
        let mut u = self.updater();
        for &s in slots {
            u.slot(s as *mut u32);
        }
        u.finish();
    }
    /// Updates the references in remembered objects. Returns those that
    /// still refer to young ones.
    #[inline(always)]
    fn update_old_(&self, list: &[Ref]) -> Vec<Ref> {
        let mut still = vec![];
        let mut u = self.updater();
        for &r in list {
            u.young = false;
            visit_refs(r.0, &mut u);
            if u.young {
                still.push(r);
            } else {
                unsafe { *r.header() &= !MARK };
            }
        }
        u.finish();
        still
    }
    /// Updates the references in chunk `i`. Returns the objects that will
    /// be old and refer to young ones, by their new addresses.
    #[inline(always)]
    fn update_chunk_(&self, i: usize) -> Vec<Ref> {
        let mut remember = vec![];
        let mut u = self.updater();
        let mut end = 0;
        for (a, _, size) in self.objects(i) {
            u.young = false;
            visit_refs(a, &mut u);
            if u.young && a < self.young_from {
                remember.push(Ref(self.forward(a)));
            }
            end = a + size;
        }
        u.finish();
        self.chunks[i].end.store(end, Relaxed);
        remember
    }

    /// For each chunk, where its objects and those before it end, and where
    /// its first object goes; one more at the end.
    fn moves(&self, new_top: u32) -> Vec<(u32, u32)> {
        let mut end = self.lo;
        let mut moves: Vec<_> = self.chunks.iter().map(|c| { end = c.end.load(Relaxed).max(end); (end, new_top) }).collect();
        moves.push((end, new_top));
        for (i, c) in self.chunks.iter().enumerate().rev() {
            let first = c.first.load(Relaxed);
            moves[i].1 = if first == NONE { moves[i + 1].1 } else { self.forward(first) };
        }
        moves
    }
    /// Moves the objects of chunk `i`, after those have moved that are where
    /// they go.
    #[inline(always)]
    fn move_chunk_(&self, i: usize, moves: &[(u32, u32)]) {
        let (from, to) = (moves[i].1, moves[i + 1].1);
        if from < to {
            let first = moves[..i].partition_point(|m| m.0 <= from);
            let last = i.min(((to - 1 - self.lo) >> self.chunk_shift) as usize + 1);
            for c in self.chunks.get(first..last).unwrap_or(&[]) {
                while !c.moved.load(Acquire) {
                    std::thread::yield_now();
                }
            }
        }
        for (a, hd, size) in self.objects(i) {
            let dest = self.forward(a);
            unsafe {
                if dest != a {
                    std::ptr::copy(a as usize as *const u32, dest as usize as *mut u32, size as usize / 4);
                }
                let nh = dest as usize as *mut u32;
                *nh = hd & !MARK;
                if hd & HASH_MASK == HASHED && dest < a {
                    ((dest + size) as usize as *mut i32).write(address_hash(a));
                    *nh = (hd & !MARK & !HASH_MASK) | HASH_MOVED;
                }
            }
        }
        self.chunks[i].moved.store(true, Release);
    }
}

/// Checks that an old object which is not remembered has no young ones.
struct Verifier {
    of: u32,
    young: u32,
}
impl Visitor for Verifier {
    fn slot(&mut self, s: *mut u32) {
        let (v, a) = (unsafe { *s }, self.of);
        assert!(v < self.young, "GC verify: old {} at {a:#x} offset {} refers to young {v:#x} but is not remembered", Ref(a).klass().name.show(), s as usize as u32 - a);
    }
}
fn verify_remembered(young: u32) {
    for k in &vm().classes {
        let listed = || vm().new_mirrors.contains(k);
        assert!((k.mirror.0 < young && k.protection_domain.0 < young) || listed(), "GC verify: the mirror of {} is young", k.name.show());
    }
    let mut a = arena::HEAP_START as u32;
    while a < young {
        let hd = unsafe { *Ref(a).header() };
        if hd & MARK == 0 {
            visit_refs(a, &mut Verifier { of: a, young });
        }
        a += size_of_object(a, hd);
    }
}

/// Collect garbage: a minor collection, followed by a full one when the old
/// generation has outgrown its limit or the heap is nearly full. Every live reference must be reachable
/// from the roots: VM code that got here through compiled code or a call
/// into Java must hold its references in handles.
pub fn collect() {
    let h = &mut vm().heap;
    if h.nursery != 0 && !h.full_requested {
        collect_range(false);
        if cur().top <= h.soft_limit.min(h.end - h.wanted_reserve()) {
            return;
        }
    }
    collect_range(true);
}

fn collect_range(full: bool) {
    let mut t = cur();
    let h = &mut vm().heap;
    let started = std::time::Instant::now();
    let start = arena::HEAP_START as u32;
    let top = t.top;
    let lo = if full { start } else { h.young_start };
    if h.verify && !full {
        verify_remembered(h.young_start);
    }
    let forget = |list: &mut Vec<Ref>| {
        for r in list.drain(..) {
            unsafe { *r.header() &= !MARK };
        }
    };
    if full {
        forget(&mut h.remembered);
    }
    // What survived last time is what to expect of a minor collection.
    let much = if full { top - lo } else { 32 * h.survived.min((top - lo) / 32) };
    let threads = if much > h.parallel { h.threads } else { 1 };
    let mut phases = [0; 4];
    let mut lap = |i: usize| phases[i] = started.elapsed().as_micros() as u64 - phases[..i].iter().sum::<u64>();
    let mut c = Collector::new(lo, top, if full { vec![] } else { std::mem::take(&mut h.table) });

    if full {
        // The more room there is, the longer they may stay unused: a second
        // for each megabyte, like HotSpot.
        let now = vm().started.elapsed().as_millis() as i64;
        c.soft_since = if h.clear_soft { i64::MAX } else { now - (h.spare >> 20) as i64 * 1000 };
    }

    // 1. Mark, recording each live object's extent in the block bitmaps:
    // the later phases then visit live objects only. Roots are remembered,
    // because looking for them takes longer than going through them.
    let mut roots: Vec<usize> = vec![];
    let mut m = Marker { c: &c, stack: vec![], hashed: vec![], weak: vec![] };
    crate::vm::visit_roots(lo, full, |s| {
        if unsafe { *s } >= lo {
            roots.push(s as usize);
            m.slot(s);
        }
    });
    for r in &h.remembered {
        visit_refs(r.0, &mut m);
    }
    let (hashed, mut dead) = m.finish(threads);
    dead.retain(|&a| {
        let slot = (a + vm().wk.ref_referent) as usize as *mut u32;
        unsafe {
            let is_dead = *Ref(*slot).header() & MARK == 0;
            if is_dead {
                *slot = 0;
            }
            is_dead
        }
    });
    lap(0);

    // 2. New addresses.
    let new_top = c.place(hashed);
    if h.nursery != 0 {
        c.stay_young(h.young_start.max(top.saturating_sub(h.nursery / 4)));
    }
    c.young = c.young.min(new_top);
    for a in dead.iter_mut().filter(|a| **a >= lo) {
        *a = c.forward(*a);
    }
    crate::threads::update_monitors(&c);
    lap(1);

    // 3. Point every reference at its target's new home, and see which old
    // objects refer to young ones now.
    const ROOTS: usize = 4096;
    share_out(threads, roots.len().div_ceil(ROOTS), |i| c.update_roots(roots.chunks(ROOTS).nth(i).unwrap()));
    vm().new_mirrors.retain(|k| k.mirror.0 >= c.young || k.protection_domain.0 >= c.young);
    let old = std::mem::take(&mut h.remembered);
    let still = Mutex::new(vec![]);
    share_out(threads, old.len().div_ceil(ROOTS), |i| {
        let mut list = c.update_old(old.chunks(ROOTS).nth(i).unwrap());
        still.lock().unwrap().append(&mut list);
    });
    h.remembered = still.into_inner().unwrap();
    let remember = Mutex::new(vec![]);
    share_out(threads, c.chunks.len(), |i| {
        let mut r = c.update_chunk(i);
        if !r.is_empty() {
            remember.lock().unwrap().append(&mut r);
        }
    });
    lap(2);

    // 4. Slide objects down, in address order.
    let moves = c.moves(new_top);
    share_out(threads, c.chunks.len(), |i| c.move_chunk(i, &moves));
    for r in remember.into_inner().unwrap() {
        remember_old(&mut h.remembered, r);
    }
    let young = c.young;
    if !full {
        h.table = c.blocks;
        h.table[..((top - lo) / BLOCK + 1) as usize].fill_with(Block::default);
    }
    lap(3);
    t.top = new_top;
    let dirty = t.limit;
    t.limit = new_top;
    if h.nursery != 0 {
        h.young_start = young;
        t.young_start = young;
        // Half the old generation, so small programs stay small and big
        // heaps collect rarely.
        h.nursery = ((new_top - start) / 2).clamp(h.nursery_max.min(NURSERY_MIN), h.nursery_max);
    }
    if full {
        // Live data never exceeds half of the limit.
        let want = (h.min_soft as u64).max((new_top - start) as u64 * 2);
        h.soft_limit = (start as u64 + want).min(h.end as u64) as u32;
        h.spare = h.soft_limit - new_top.min(h.soft_limit);
        h.clear_soft = false;
        h.full_requested = false;
        h.full_count += 1;
    } else {
        h.minor_count += 1;
        h.survived = new_top - lo;
    }
    h.reserve = h.wanted_reserve().min((h.end - new_top) / 2);
    // Return the unused tail to the OS, so that resident memory follows
    // the live set; the next young generation's pages stay.
    let keep = (new_top as usize + h.nursery as usize + 0xfff) & !0xfff;
    if keep < dirty as usize {
        unsafe { libc::madvise(keep as *mut _, dirty as usize - keep, libc::MADV_DONTNEED) };
    }
    hand_over(&dead);
    let ns = started.elapsed().as_nanos() as u64;
    if full { h.full_ns += ns } else { h.minor_ns += ns }
    if h.verbose {
        eprintln!(
            "[GC {} #{}: {}K -> {}K, limit {}K, {} us, by phase {phases:?}, {} references cleared]",
            if full { "full" } else { "minor" },
            if full { h.full_count } else { h.minor_count },
            (top - start) / 1024,
            (new_top - start) / 1024,
            (h.soft_limit - start) / 1024,
            ns / 1000,
            dead.len()
        );
    }
}

/// Gives cleared references to the JDK's reference handler, a thread that
/// waits for them and puts them in their queues.
fn hand_over(cleared: &[u32]) {
    let w = &vm().wk;
    let Some(clock) = w.soft_clock else { return };
    clock.set_value(vm().started.elapsed().as_millis() as u64);
    let (Some(pending), Some(lock)) = (w.ref_pending, w.ref_lock) else { return };
    if cleared.is_empty() {
        return;
    }
    // At the end of its list: the thread may be about to take the first one
    // off, and does not lock out collections.
    let mut last = Ref(pending.value() as u32);
    while !last.is_null() && !last.get::<Ref>(w.ref_discovered).is_null() {
        last = last.get(w.ref_discovered);
    }
    for &r in cleared {
        let r = Ref(r);
        r.set_ref(w.ref_next, r);
        if last.is_null() {
            pending.set_value(r.0 as u64);
        } else {
            last.set_ref(w.ref_discovered, r);
        }
        last = r;
    }
    crate::threads::notify_waiting(Ref(lock.value() as u32));
}
