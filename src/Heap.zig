//! The Java heap and its mark-compact garbage collector.
//!
//! Layout: one contiguous, lazily-committed reservation of 4-byte words.
//! A `Ref` is a word index into it (word 0 is reserved so 0 == null).
//!
//! Objects:
//!   instance: [header][fields packed by size, byte granularity ...]
//!   array:    [header][length][elements, packed at their natural size ...]
//!   (+1 trailing word holding the identity hash only if the object was
//!    hashed and later moved by the GC)
//!
//! java.lang.Object therefore costs 4 bytes, an empty array 8 bytes.
//!
//! GC: stop-the-world, sliding mark-compact (preserves allocation order, no
//! fragmentation, bump allocation), generational by default. The only
//! per-object GC state is one mark bit in the header.
//!
//! Generations ("sticky mark bits"): everything allocated since the last
//! collection, [young_start, top), is the young generation. A minor
//! collection marks only young objects (from the roots plus the remembered
//! old objects), slides the survivors down onto the old generation's end,
//! and so promotes them all: allocation order is kept and nothing is
//! copied twice. The write barrier remembers an old object the first time
//! a reference to a young one is stored in it; outside a collection an old
//! object's mark bit means "remembered", so remembering costs no memory.
//! A full collection (the same code over the whole heap) runs when the old
//! generation outgrows its limit. Forwarding addresses are not
//! stored in objects; they are computed from a side table built during the
//! collection (Compressor-style): per 64-word block we keep the new address
//! of the block start plus a 64-bit live-word bitmap, so
//!   forward(a) = base[a/64] + popcount(live[a/64] & below(a))
//!                           + popcount(grew[a/64]  & below(a))
//! That table costs 20 bytes per 256 bytes of heap and only exists while the
//! collector runs.
const Heap = @This();
const std = @import("std");
const Allocator = std.mem.Allocator;
const types = @import("types.zig");
const Ref = types.Ref;
const Header = types.Header;
const Vm = @import("Vm.zig");

memory: []u32,
/// First free word (bump pointer).
top: u32 = 1,
/// Non-generational: when `top` passes this, a collection is requested at
/// the next safepoint. Generational: a full collection follows a minor one
/// when the old generation has grown past it.
soft_limit: u32,
/// First word of the young generation (generational mode); 0 otherwise,
/// which turns the write barrier off.
young_start: u32 = 0,
/// Young generation size that triggers a minor collection; 0: not
/// generational. It follows the old generation (see `sizeNursery`), up to
/// `nursery_max`.
nursery_words: u32 = 0,
nursery_max: u32 = 0,
/// Old objects holding references to young ones (each has its mark bit
/// set while listed).
remembered: std.ArrayList(u32) = .empty,
/// The remembered list could not grow: the next collection must be full.
remembered_overflow: bool = false,
full_requested: bool = false,
minor_count: u32 = 0,
minor_ns: u64 = 0,
full_ns: u64 = 0,
/// Check the barrier's invariant before every minor collection.
verify: bool = false,
min_soft_limit: u32,
gc_requested: bool = false,
gc_count: u32 = 0,
/// Time spent collecting (measured only with -verbose:gc).
gc_ns: u64 = 0,
verbose: bool = false,

pub const InitOptions = struct {
    max_bytes: usize,
    initial_bytes: usize,
    /// Young generation size; 0 disables generational collection.
    nursery_bytes: usize = 0,
};

/// Default maximum young generation size for a maximum heap size: an
/// eighth of it, between 256 KiB and 32 MiB.
pub fn defaultNursery(max_bytes: usize) usize {
    return std.math.clamp(max_bytes / 8, 256 << 10, 32 << 20);
}

pub fn init(opts: InitOptions) !Heap {
    const max_words = @min(opts.max_bytes / 4, std.math.maxInt(u32));
    // Pages that are never touched are never committed by the OS, so
    // reserving the maximum up front costs only address space.
    const memory = try std.heap.page_allocator.alloc(u32, max_words);
    const soft: u32 = @intCast(@min(opts.initial_bytes / 4, max_words));
    const nursery: u32 = @intCast(@min(opts.nursery_bytes / 4, max_words / 2));
    return .{
        .memory = memory,
        .soft_limit = soft,
        .min_soft_limit = soft,
        .nursery_words = @min(nursery, nursery_min),
        .nursery_max = nursery,
        .young_start = if (nursery != 0) 1 else 0,
    };
}

const nursery_min = (2 << 20) / 4;

/// Young generation budget after a collection: half the old generation,
/// so small programs stay small and big heaps collect rarely.
fn sizeNursery(h: *Heap) void {
    if (h.nursery_max == 0) return;
    h.nursery_words = std.math.clamp(h.top / 2, @min(nursery_min, h.nursery_max), h.nursery_max);
}

pub fn deinit(h: *Heap) void {
    h.remembered.deinit(remembered_gpa);
    std.heap.page_allocator.free(h.memory);
}

const remembered_gpa = std.heap.smp_allocator;

/// The write barrier: call after storing `v` into a reference field or
/// element of `obj`.
pub inline fn barrier(h: *Heap, obj: Ref, v: Ref) void {
    if (obj.raw() < h.young_start and v.raw() >= h.young_start) h.remember(obj);
}

/// Barrier for a store of possibly many references into `obj` (arraycopy).
pub inline fn barrierAll(h: *Heap, obj: Ref) void {
    if (obj.raw() < h.young_start) h.remember(obj);
}

fn remember(h: *Heap, obj: Ref) void {
    @branchHint(.unlikely);
    const hd = h.header(obj);
    if (hd.mark) return;
    h.remembered.append(remembered_gpa, obj.raw()) catch {
        h.remembered_overflow = true;
        h.gc_requested = true;
        return;
    };
    hd.mark = true;
}

/// Allocate `words` zeroed words. Never collects (collection only happens at
/// interpreter safepoints, so callers may hold raw `Ref`s freely); when the
/// soft limit is exceeded it only requests a collection. Returns null only
/// when the hard reservation is exhausted.
pub fn alloc(h: *Heap, words: u32) ?Ref {
    const start = h.top;
    const end = @as(u64, start) + words;
    if (end > h.memory.len) {
        h.gc_requested = true;
        h.full_requested = true;
        return null;
    }
    if (h.nursery_words != 0) {
        if (end - h.young_start > h.nursery_words) h.gc_requested = true;
    } else if (end > h.soft_limit) h.gc_requested = true;
    h.top = @intCast(end);
    @memset(h.memory[start..h.top], 0);
    return .from(start);
}

pub inline fn header(h: *const Heap, r: Ref) *Header {
    return @ptrCast(&h.memory[r.raw()]);
}

pub inline fn bytes(h: *const Heap, r: Ref) [*]u8 {
    return @as([*]u8, @ptrCast(h.memory.ptr)) + @as(usize, r.raw()) * 4;
}

pub inline fn get(h: *const Heap, comptime T: type, r: Ref, offset: u32) T {
    return @as(*align(1) const T, @ptrCast(h.bytes(r) + offset)).*;
}

pub inline fn set(h: *const Heap, comptime T: type, r: Ref, offset: u32, v: T) void {
    @as(*align(1) T, @ptrCast(h.bytes(r) + offset)).* = v;
}

pub inline fn getRef(h: *const Heap, r: Ref, offset: u32) Ref {
    return .from(h.get(u32, r, offset));
}

pub inline fn setRef(h: *Heap, r: Ref, offset: u32, v: Ref) void {
    h.set(u32, r, offset, v.raw());
    h.barrier(r, v);
}

/// Store reference `v` (raw) as element `i` of the reference array `arr`.
pub inline fn arraySetRef(h: *Heap, arr: Ref, i: usize, v: u32) void {
    h.arrayData(u32, arr)[i] = v;
    h.barrier(arr, .from(v));
}

pub const array_length_offset = 4;
pub const array_data_offset = 8;

pub inline fn arrayLength(h: *const Heap, r: Ref) u32 {
    return h.memory[r.raw() + 1];
}

pub inline fn arrayData(h: *const Heap, comptime T: type, r: Ref) []align(1) T {
    const p: [*]align(1) T = @ptrCast(h.bytes(r) + array_data_offset);
    return p[0..h.arrayLength(r)];
}

pub inline fn classOf(h: *const Heap, r: Ref) types.ClassId {
    return .from(h.header(r).class);
}

/// Identity hash. Never 0 is not required by Java, but keep it positive.
pub fn identityHash(h: *const Heap, vm: *const Vm, r: Ref) i32 {
    const hd = h.header(r);
    switch (hd.hash) {
        .none => {
            hd.hash = .hashed;
            return addressHash(r.raw());
        },
        .hashed => return addressHash(r.raw()),
        .moved => {
            const w = vm.objectWords(r, hd.*) - 1;
            return @bitCast(h.memory[r.raw() + w]);
        },
    }
}

fn addressHash(word: u32) i32 {
    const x = word *% 0x9E3779B1;
    return @intCast((x ^ (x >> 15)) & 0x7fff_ffff);
}

// ---------------------------------------------------------------- GC

const block_words = 64;

const Block = struct {
    base: u32,
    live: u64,
    grew: u64,
};

const Collector = struct {
    heap: *Heap,
    vm: *Vm,
    gpa: Allocator,
    stack: std.ArrayList(Ref) = .empty,
    /// First word collected: 1 for a full collection, the young
    /// generation's start for a minor one. Below it everything is live and
    /// stays put. `blocks` cover [lo, top).
    lo: u32 = 1,
    blocks: []Block = &.{},
    /// Debug builds: the object whose fields are being scanned (null while
    /// scanning roots), to report where a bad reference came from.
    parent: Ref = .null,
    /// Per class id: instance size in words, or `array_flag` | element
    /// bytes. One dense array, so the heap walks that size every object do
    /// not chase a `Class` pointer each time (the main GC cost otherwise).
    sizes: []u32 = &.{},
    /// Per class id: byte offsets of reference fields (instances only).
    ref_maps: [][*]const u16 = &.{},
    /// Live objects with an address-derived hash (they may need a word).
    hashed: std.ArrayList(u32) = .empty,

    const array_flag: u32 = 1 << 31;
    /// In `sizes`, beside `array_flag`: the elements are references.
    const ref_array_flag: u32 = 1 << 30;
    /// For instances, the number of reference fields is kept in the top
    /// bits of `sizes` (below the flags) and the size in the low 20 bits;
    /// classes too big for that fall back to the `Class`.
    const size_mask: u32 = (1 << 20) - 1;
    const nrefs_shift = 20;
    const nrefs_max = (1 << 10) - 1;

    /// Call `f` on every reference slot of the object at `a`.
    inline fn visitRefs(c: *Collector, a: u32, comptime f: fn (*Collector, *u32) void) void {
        const hd = c.heap.header(.from(a)).*;
        const info = c.sizes[hd.class];
        const mem = c.heap.memory;
        if (info & array_flag != 0) {
            if (info & ref_array_flag == 0) return;
            for (mem[a + 2 ..][0..mem[a + 1]]) |*slot| f(c, slot);
            return;
        }
        var n = (info >> nrefs_shift) & nrefs_max;
        if (n == nrefs_max) n = @intCast(c.vm.classes.items[hd.class].ref_offsets.len);
        for (c.ref_maps[hd.class][0..n]) |off| f(c, &mem[a + off / 4]);
    }

    fn objectWords(c: *const Collector, a: u32, hd: Header) u32 {
        const info = c.sizes[hd.class];
        const base = if (info & array_flag != 0) blk: {
            const len: u64 = c.heap.memory[a + 1];
            break :blk 2 + @as(u32, @intCast((len * (info & 0xf) + 3) / 4));
        } else if (info & size_mask != size_mask) info & size_mask else c.vm.classes.items[hd.class].object_words;
        return base + @intFromBool(hd.hash == .moved);
    }

    fn markRef(c: *Collector, slot: *u32) void {
        const r: Ref = .from(slot.*);
        if (r.raw() < c.lo) return; // null, or old during a minor collection
        if (std.debug.runtime_safety) c.check(slot);
        // Marked when popped (see `drain`): the header load, usually a cache
        // miss, then happens after a prefetch.
        @prefetch(&c.heap.memory[r.raw()], .{});
        // Allocation failure here would leave the heap half-marked, which
        // the following phases cannot cope with: treat it as fatal.
        c.stack.append(c.gpa, r) catch @panic("out of memory during GC mark");
    }

    /// Mark everything reachable from the gray stack. Popped objects pass
    /// through a small FIFO so that each header was prefetched a few
    /// objects before it is examined.
    fn drain(c: *Collector) void {
        const ring_len = 16;
        var ring: [ring_len]Ref = undefined;
        var head: usize = 0;
        var count: usize = 0;
        while (true) {
            while (count < ring_len) {
                const r = c.stack.pop() orelse break;
                @prefetch(&c.heap.memory[r.raw()], .{});
                ring[(head + count) % ring_len] = r;
                count += 1;
            }
            if (count == 0) return;
            const r = ring[head];
            head = (head + 1) % ring_len;
            count -= 1;
            const hd = c.heap.header(r);
            if (hd.mark) continue;
            hd.mark = true;
            c.setLive(r.raw(), c.objectWords(r.raw(), hd.*));
            if (hd.hash == .hashed) c.hashed.append(c.gpa, r.raw()) catch @panic("out of memory during GC mark");
            c.parent = r;
            c.visitRefs(r.raw(), markRef);
        }
    }

    /// -Xverifygc: every old object holding a reference into the young
    /// generation must be remembered (a missing write barrier otherwise).
    fn verifyRemembered(c: *Collector) void {
        const h = c.heap;
        var a: u32 = 1;
        while (a < h.young_start) {
            const hd = h.header(.from(a)).*;
            c.parent = .from(a);
            if (!hd.mark) c.visitRefs(a, checkOldSlot);
            a += c.objectWords(a, hd);
        }
        c.parent = .null;
    }

    fn checkOldSlot(c: *Collector, slot: *u32) void {
        if (slot.* < c.heap.young_start) return;
        const p = c.parent.raw();
        const off = (@intFromPtr(slot) - @intFromPtr(&c.heap.memory[p]));
        const cls = c.vm.class(c.heap.classOf(c.parent));
        std.debug.panic("GC verify: old {s}@{d} offset {d} refers to young {d} but is not remembered (missing write barrier)", .{ c.vm.str(cls.name), p, off, slot.* });
    }

    fn check(c: *Collector, slot: *u32) void {
        const r = slot.*;
        const bad = r >= c.heap.top or c.heap.memory[r] & 0x1fff_ffff >= c.vm.classes.items.len;
        if (!bad) return;
        if (c.parent == .null) {
            c.vm.describeSlot(slot);
            std.debug.panic("GC: root slot {*} holds bad ref {d} (top {d})", .{ slot, r, c.heap.top });
        }
        const p = c.parent.raw();
        const off = (@intFromPtr(slot) - @intFromPtr(&c.heap.memory[p]));
        const cls = c.vm.class(c.heap.classOf(c.parent));
        std.debug.panic("GC: {s}@{d} field offset {d} holds bad ref {d} (top {d})", .{ c.vm.str(cls.name), p, off, r, c.heap.top });
    }

    fn forward(c: *const Collector, old: u32) u32 {
        if (old < c.lo) return old;
        const rel = old - c.lo;
        const b = &c.blocks[rel / block_words];
        const below = (@as(u64, 1) << @intCast(rel % block_words)) - 1;
        return b.base + @popCount(b.live & below) + @popCount(b.grew & below);
    }

    fn updateRef(c: *Collector, slot: *u32) void {
        if (slot.* == 0) return;
        slot.* = c.forward(slot.*);
    }

    /// The first live word at or after `from` (an object start, when
    /// `from` is one or follows a live object), or past the heap's top.
    fn nextLive(c: *const Collector, from: u32) u32 {
        const rel = from - c.lo;
        var bi: usize = rel / block_words;
        if (bi >= c.blocks.len) return c.heap.top;
        var bits = c.blocks[bi].live & (~@as(u64, 0) << @intCast(rel % block_words));
        while (bits == 0) {
            bi += 1;
            if (bi >= c.blocks.len) return c.heap.top;
            bits = c.blocks[bi].live;
        }
        return c.lo + @as(u32, @intCast(bi * block_words + @ctz(bits)));
    }

    fn setLive(c: *Collector, from: u32, count: u32) void {
        var a = from - c.lo;
        const end = a + count;
        while (a < end) {
            const b = a / block_words;
            const bit: u6 = @intCast(a % block_words);
            const n: u32 = @min(end - a, block_words - @as(u32, bit));
            const mask: u64 = if (n == 64) ~@as(u64, 0) else ((@as(u64, 1) << @intCast(n)) - 1) << bit;
            c.blocks[b].live |= mask;
            a += n;
        }
    }
};

/// Liveness and new addresses during a collection, for side tables.
pub const Forwarding = struct {
    c: *const Collector,
    pub fn isLive(f: Forwarding, r: u32) bool {
        return r < f.c.lo or f.c.heap.header(.from(r)).mark;
    }
    pub fn forward(f: Forwarding, r: u32) u32 {
        return f.c.forward(r);
    }
};

/// Collect garbage: a minor collection, followed by a full one when the
/// old generation has outgrown its limit (always full when not
/// generational, or when requested). Must only be called at a safepoint:
/// every live reference must be reachable through `Vm.visitRoots`.
pub fn collect(h: *Heap, vm: *Vm) !void {
    if (h.nursery_words != 0 and !h.full_requested and !h.remembered_overflow) {
        try h.collectRange(vm, false);
        if (h.top <= h.soft_limit) return;
    }
    try h.collectRange(vm, true);
}

/// Request a full collection at the next safepoint (System.gc).
pub fn requestFull(h: *Heap) void {
    h.full_requested = true;
    h.gc_requested = true;
}

fn forgetRemembered(h: *Heap) void {
    for (h.remembered.items) |o| h.header(.from(o)).mark = false;
    h.remembered.clearRetainingCapacity();
    h.remembered_overflow = false;
}

fn collectRange(h: *Heap, vm: *Vm, full: bool) !void {
    const gpa = vm.gpa;
    const used_before = h.top;
    const young_before = h.top - @max(h.young_start, 1);
    const t_start = std.Io.Timestamp.now(vm.io, .awake);
    var c: Collector = .{ .heap = h, .vm = vm, .gpa = gpa, .lo = if (full) 1 else h.young_start };
    defer c.stack.deinit(gpa);
    defer c.hashed.deinit(gpa);
    c.sizes = try gpa.alloc(u32, vm.classes.items.len);
    defer gpa.free(c.sizes);
    c.ref_maps = try gpa.alloc([*]const u16, vm.classes.items.len);
    defer gpa.free(c.ref_maps);
    for (c.sizes, c.ref_maps, vm.classes.items) |*sz, *rm, cls| {
        rm.* = cls.ref_offsets.ptr;
        if (cls.kind == .array) {
            sz.* = Collector.array_flag | cls.elem.bytes() | (if (cls.elem == .ref) Collector.ref_array_flag else 0);
        } else {
            const nrefs: u32 = @intCast(@min(cls.ref_offsets.len, Collector.nrefs_max));
            sz.* = @min(cls.object_words, Collector.size_mask) | (nrefs << Collector.nrefs_shift);
        }
    }
    if (!full and h.verify) c.verifyRemembered();
    // A full collection marks everything; the remembered flags (mark bits)
    // must not be mistaken for marks.
    if (full) h.forgetRemembered();
    const nblocks = (h.top - c.lo + block_words - 1) / block_words + 1;
    c.blocks = try gpa.alloc(Block, nblocks);
    defer gpa.free(c.blocks);
    @memset(c.blocks, .{ .base = 0, .live = 0, .grew = 0 });

    // 1. Mark (header bit, explicit gray stack), recording each live
    // object's extent in the block bitmaps: the later phases then visit
    // live objects only, never the garbage between them. A minor
    // collection treats old objects as live and does not trace them; the
    // remembered ones are scanned for references into the young
    // generation.
    vm.visitRoots(&c, Collector.markRef);
    for (h.remembered.items) |o| {
        c.parent = .from(o);
        c.visitRefs(o, Collector.markRef);
    }
    c.parent = .null;
    c.drain();

    // 2. New addresses: each block's base is the live words below it. A
    // hashed object that slides down needs one extra word to keep its
    // address-derived hash; those are rare and handled in address order.
    std.mem.sortUnstable(u32, c.hashed.items, {}, std.sort.asc(u32));
    var new_top: u32 = c.lo;
    var hi: usize = 0;
    for (c.blocks, 0..) |*b, bi| {
        b.base = new_top;
        const block_end: u32 = c.lo + @as(u32, @intCast((bi + 1) * block_words));
        while (hi < c.hashed.items.len and c.hashed.items[hi] < block_end) : (hi += 1) {
            const a = c.hashed.items[hi];
            if (c.forward(a) < a) b.grew |= @as(u64, 1) << @intCast((a - c.lo) % block_words);
        }
        new_top += @popCount(b.live) + @popCount(b.grew);
    }

    // Side tables keyed by object address follow their objects.
    @import("threads.zig").updateMonitors(vm, Forwarding{ .c = &c });

    // 3. Point every reference at its target's new home: roots, the
    // remembered old objects, and the live objects being collected.
    vm.visitRoots(&c, Collector.updateRef);
    for (h.remembered.items) |o| c.visitRefs(o, Collector.updateRef);
    var a: u32 = c.nextLive(c.lo);
    while (a < h.top) {
        const hd = h.header(.from(a)).*;
        c.visitRefs(a, Collector.updateRef);
        a = c.nextLive(a + c.objectWords(a, hd));
    }

    // 4. Slide objects down, in address order.
    a = c.nextLive(c.lo);
    while (a < h.top) {
        const hd = h.header(.from(a)).*;
        const size = c.objectWords(a, hd);
        const dest = c.forward(a);
        const old_hash = addressHash(a);
        if (dest != a) std.mem.copyForwards(u32, h.memory[dest..][0..size], h.memory[a..][0..size]);
        const nh = h.header(.from(dest));
        nh.mark = false;
        if (hd.hash == .hashed and dest < a) {
            h.memory[dest + size] = @bitCast(old_hash);
            nh.hash = .moved;
        }
        a = c.nextLive(a + size);
    }
    h.top = new_top;
    // Everything left is old now: nothing needs remembering.
    h.forgetRemembered();
    if (h.nursery_words != 0) h.young_start = new_top;
    h.sizeNursery();

    if (full) {
        // Grow the limit so that live data never exceeds half of it.
        const want = @max(@as(u64, h.min_soft_limit), @as(u64, new_top) * 2);
        h.soft_limit = @intCast(@min(want, h.memory.len));
        h.full_requested = false;
        h.gc_count += 1;
    } else {
        h.minor_count += 1;
    }
    h.gc_requested = false;

    // Give the now-unused tail back to the OS so resident memory tracks
    // the live set, not the high-water mark (the young generation's pages
    // are about to be used again, so those stay).
    releaseTail(h);

    if (h.verbose) {
        const ns: u64 = @intCast(t_start.durationTo(std.Io.Timestamp.now(vm.io, .awake)).toNanoseconds());
        if (full) h.full_ns += ns else h.minor_ns += ns;
        h.gc_ns += ns;
        if (full) {
            std.debug.print("[GC full #{d}: {d}K -> {d}K, limit {d}K, {d} us, total {d} ms]\n", .{
                h.gc_count, used_before * 4 / 1024, new_top * 4 / 1024, h.soft_limit * 4 / 1024, ns / 1000, h.gc_ns / 1_000_000,
            });
        } else {
            std.debug.print("[GC minor #{d}: young {d}K -> {d}K promoted, old {d}K, {d} us, total {d} ms]\n", .{
                h.minor_count, young_before * 4 / 1024, (new_top - c.lo) * 4 / 1024, new_top * 4 / 1024, ns / 1000, h.gc_ns / 1_000_000,
            });
        }
    }
}

fn releaseTail(h: *Heap) void {
    const page_words = std.heap.pageSize() / 4;
    const start = std.mem.alignForward(usize, @as(usize, h.top) + h.nursery_words, page_words);
    if (start >= h.memory.len) return;
    const region = h.memory[start..];
    const ptr: [*]align(std.heap.page_size_min) u8 = @ptrCast(@alignCast(region.ptr));
    std.posix.madvise(ptr, region.len * 4, std.posix.MADV.DONTNEED) catch {};
}
