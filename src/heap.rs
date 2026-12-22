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
//! survivors down onto the old generation's end, which promotes them all.
//! The write barrier remembers an old object the first time a reference to
//! a young one is stored in it; outside a collection an old object's mark
//! bit means "remembered". A full collection is the same code over the
//! whole heap, once the old generation outgrows its limit.
//!
//! Forwarding addresses are computed from a side table built during the
//! collection: per 64-word block, the new address of the block's start and
//! a bitmap of live words. It costs 24 bytes per 256 bytes of collected heap.
//!
//! Allocation bumps `Thread::top` up to `Thread::limit`; the memory between
//! them is already zero. Compiled code does this inline. The window moves on
//! in 64 KB steps, so an object's memory is zeroed shortly before its use.
use crate::arena;
use crate::types::*;
use crate::vm::{K, Klass, cur, vm};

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
    let h = obj.header();
    unsafe {
        if *h & MARK == 0 {
            *h |= MARK;
            vm().heap.remembered.push(obj);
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
    pub full_requested: bool,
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
            full_requested: false,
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
        if self.nursery != 0 { self.young_start.saturating_add(self.nursery).min(self.end) } else { self.soft_limit }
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

pub fn object_bytes(r: Ref) -> u32 {
    let hd = unsafe { *r.header() };
    size_of_object(r.0, hd)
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

#[derive(Clone, Copy)]
struct Block {
    base: u32,
    live: u64,
    grew: u64,
}

pub struct Collector {
    lo: u32,
    top: u32,
    blocks: Vec<Block>,
    stack: Vec<u32>,
    hashed: Vec<u32>,
}

#[inline(always)]
fn prefetch(a: u32) {
    #[cfg(target_arch = "x86_64")]
    unsafe {
        std::arch::x86_64::_mm_prefetch::<{ std::arch::x86_64::_MM_HINT_T0 }>(a as usize as *const i8)
    };
    #[cfg(not(target_arch = "x86_64"))]
    let _ = a;
}

/// Calls `f` on every reference slot of the object at `a`.
#[inline(always)]
fn visit_refs(a: u32, mut f: impl FnMut(*mut u32)) {
    let k = Ref(a).klass();
    let info = k.gc_info;
    if info & GC_ARRAY != 0 {
        if info & GC_REF_ARRAY != 0 {
            let p = (a + DATA) as usize as *mut u32;
            for i in 0..Ref(a).len() {
                f(unsafe { p.add(i) });
            }
        }
        return;
    }
    for &off in k.get().ref_offsets.iter() {
        f((a + off as u32) as usize as *mut u32);
    }
}

impl Collector {
    #[inline(always)]
    fn mark(&mut self, slot: *mut u32) {
        let r = unsafe { *slot };
        if r < self.lo {
            return; // null, or old during a minor collection
        }
        if cfg!(debug_assertions) {
            self.check(slot, r);
        }
        prefetch(r);
        self.stack.push(r);
    }

    fn check(&self, slot: *mut u32, r: u32) {
        if r & 3 == 0 && r < self.top {
            let k = Ref(r).klass();
            if k.0 as usize >= arena::META_START && k.magic == crate::vm::KLASS_MAGIC {
                return;
            }
        }
        panic!("GC: slot {slot:?} holds bad ref {r:#x} (top {:#x})", self.top);
    }

    /// Mark everything reachable from the gray stack. Popped objects pass
    /// through a small FIFO, so each header was prefetched a few objects
    /// before it is examined.
    fn drain(&mut self) {
        const N: usize = 16;
        let mut ring = [0u32; N];
        let (mut head, mut count) = (0, 0);
        loop {
            while count < N {
                let Some(r) = self.stack.pop() else { break };
                prefetch(r);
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
            let hd = unsafe { *h };
            if hd & MARK != 0 {
                continue;
            }
            unsafe { *h = hd | MARK };
            self.set_live(a, size_of_object(a, hd));
            if hd & HASH_MASK == HASHED {
                self.hashed.push(a);
            }
            visit_refs(a, |s| self.mark(s));
        }
    }

    fn set_live(&mut self, from: u32, bytes: u32) {
        let mut w = (from - self.lo) / 4;
        let end = w + bytes / 4;
        while w < end {
            let bit = w % 64;
            let n = (end - w).min(64 - bit);
            self.blocks[(w / 64) as usize].live |= (!0u64 >> (64 - n)) << bit;
            w += n;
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
        b.base + 4 * ((b.live & below).count_ones() + (b.grew & below).count_ones())
    }
    #[inline(always)]
    fn update(&self, slot: *mut u32) {
        unsafe {
            if *slot >= self.lo {
                *slot = self.forward(*slot);
            }
        }
    }
    pub fn is_live(&self, r: u32) -> bool {
        r < self.lo || unsafe { *Ref(r).header() & MARK != 0 }
    }

    /// The first live object at or after `from`, or the heap's top.
    fn next_live(&self, from: u32) -> u32 {
        let rel = from - self.lo;
        let mut bi = (rel / BLOCK) as usize;
        let Some(b) = self.blocks.get(bi) else { return self.top };
        let mut bits = b.live & (!0u64 << (rel % BLOCK / 4));
        while bits == 0 {
            bi += 1;
            let Some(b) = self.blocks.get(bi) else { return self.top };
            bits = b.live;
        }
        self.lo + bi as u32 * BLOCK + bits.trailing_zeros() * 4
    }
}

fn verify_remembered(young: u32) {
    let mut a = arena::HEAP_START as u32;
    while a < young {
        let hd = unsafe { *Ref(a).header() };
        if hd & MARK == 0 {
            visit_refs(a, |s| {
                let v = unsafe { *s };
                assert!(v < young, "GC verify: old {} at {a:#x} offset {} refers to young {v:#x} but is not remembered", Ref(a).klass().name.show(), s as usize as u32 - a);
            });
        }
        a += size_of_object(a, hd);
    }
}

/// Collect garbage: a minor collection, followed by a full one when the old
/// generation has outgrown its limit. Every live reference must be reachable
/// from the roots: VM code that got here through compiled code or a call
/// into Java must hold its references in handles.
pub fn collect() {
    let h = &mut vm().heap;
    if h.nursery != 0 && !h.full_requested {
        collect_range(false);
        if cur().top <= h.soft_limit {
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
    let nblocks = ((top - lo) / BLOCK + 1) as usize;
    let mut c = Collector { lo, top, blocks: vec![Block { base: 0, live: 0, grew: 0 }; nblocks], stack: vec![], hashed: vec![] };

    // 1. Mark, recording each live object's extent in the block bitmaps:
    // the later phases then visit live objects only.
    crate::vm::visit_roots(&mut |s| c.mark(s));
    for r in &h.remembered {
        visit_refs(r.0, |s| c.mark(s));
    }
    c.drain();

    // 2. New addresses. A hashed object that slides down needs one more
    // word to keep its address-derived hash.
    c.hashed.sort_unstable();
    let mut new_top = lo;
    let mut hi = 0;
    for bi in 0..c.blocks.len() {
        c.blocks[bi].base = new_top;
        let block_end = lo as u64 + (bi as u64 + 1) * BLOCK as u64;
        while hi < c.hashed.len() && (c.hashed[hi] as u64) < block_end {
            let a = c.hashed[hi];
            if c.forward(a) < a {
                c.blocks[bi].grew |= 1 << ((a - lo) % BLOCK / 4);
            }
            hi += 1;
        }
        new_top += 4 * (c.blocks[bi].live.count_ones() + c.blocks[bi].grew.count_ones());
    }

    crate::threads::update_monitors(&c);

    // 3. Point every reference at its target's new home.
    crate::vm::visit_roots(&mut |s| c.update(s));
    for r in &h.remembered {
        visit_refs(r.0, |s| c.update(s));
    }
    let mut a = c.next_live(lo);
    while a < top {
        let size = size_of_object(a, unsafe { *Ref(a).header() });
        visit_refs(a, |s| c.update(s));
        a = c.next_live(a + size);
    }

    // 4. Slide objects down, in address order.
    a = c.next_live(lo);
    while a < top {
        let hd = unsafe { *Ref(a).header() };
        let size = size_of_object(a, hd);
        let dest = c.forward(a);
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
        a = c.next_live(a + size);
    }
    // Everything left is old now.
    forget(&mut h.remembered);
    t.top = new_top;
    let dirty = t.limit;
    t.limit = new_top;
    if h.nursery != 0 {
        h.young_start = new_top;
        t.young_start = new_top;
        // Half the old generation, so small programs stay small and big
        // heaps collect rarely.
        h.nursery = ((new_top - start) / 2).clamp(h.nursery_max.min(NURSERY_MIN), h.nursery_max);
    }
    if full {
        // Live data never exceeds half of the limit.
        let want = (h.min_soft as u64).max((new_top - start) as u64 * 2);
        h.soft_limit = (start as u64 + want).min(h.end as u64) as u32;
        h.full_requested = false;
        h.full_count += 1;
    } else {
        h.minor_count += 1;
    }
    // Return the unused tail to the OS, so that resident memory follows
    // the live set; the next young generation's pages stay.
    let keep = (new_top as usize + h.nursery as usize + 0xfff) & !0xfff;
    if keep < dirty as usize {
        unsafe { libc::madvise(keep as *mut _, dirty as usize - keep, libc::MADV_DONTNEED) };
    }
    let ns = started.elapsed().as_nanos() as u64;
    if full { h.full_ns += ns } else { h.minor_ns += ns }
    if h.verbose {
        eprintln!(
            "[GC {} #{}: {}K -> {}K, limit {}K, {} us]",
            if full { "full" } else { "minor" },
            if full { h.full_count } else { h.minor_count },
            (top - start) / 1024,
            (new_top - start) / 1024,
            (h.soft_limit - start) / 1024,
            ns / 1000
        );
    }
}
