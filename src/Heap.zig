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
//! GC: stop-the-world, non-generational, sliding mark-compact (preserves
//! allocation order, no fragmentation, bump allocation). The only per-object
//! GC state is one mark bit in the header. Forwarding addresses are not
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
/// When `top` passes this, a collection is requested at the next safepoint.
soft_limit: u32,
min_soft_limit: u32,
gc_requested: bool = false,
gc_count: u32 = 0,
/// Time spent collecting (measured only with -verbose:gc).
gc_ns: u64 = 0,
verbose: bool = false,

pub const InitOptions = struct {
    max_bytes: usize,
    initial_bytes: usize,
};

pub fn init(opts: InitOptions) !Heap {
    const max_words = @min(opts.max_bytes / 4, std.math.maxInt(u32));
    // Pages that are never touched are never committed by the OS, so
    // reserving the maximum up front costs only address space.
    const memory = try std.heap.page_allocator.alloc(u32, max_words);
    const soft: u32 = @intCast(@min(opts.initial_bytes / 4, max_words));
    return .{ .memory = memory, .soft_limit = soft, .min_soft_limit = soft };
}

pub fn deinit(h: *Heap) void {
    std.heap.page_allocator.free(h.memory);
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
        return null;
    }
    if (end > h.soft_limit) h.gc_requested = true;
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

pub inline fn setRef(h: *const Heap, r: Ref, offset: u32, v: Ref) void {
    h.set(u32, r, offset, v.raw());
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
        if (r == .null) return;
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
        const b = &c.blocks[old / block_words];
        const below = (@as(u64, 1) << @intCast(old % block_words)) - 1;
        return b.base + @popCount(b.live & below) + @popCount(b.grew & below);
    }

    fn updateRef(c: *Collector, slot: *u32) void {
        if (slot.* == 0) return;
        slot.* = c.forward(slot.*);
    }

    /// The first live word at or after `from` (an object start, when
    /// `from` is one or follows a live object), or past the heap's top.
    fn nextLive(c: *const Collector, from: u32) u32 {
        var bi: usize = from / block_words;
        if (bi >= c.blocks.len) return c.heap.top;
        var bits = c.blocks[bi].live & (~@as(u64, 0) << @intCast(from % block_words));
        while (bits == 0) {
            bi += 1;
            if (bi >= c.blocks.len) return c.heap.top;
            bits = c.blocks[bi].live;
        }
        return @intCast(bi * block_words + @ctz(bits));
    }

    fn setLive(c: *Collector, from: u32, count: u32) void {
        var a = from;
        const end = from + count;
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
        return f.c.heap.header(.from(r)).mark;
    }
    pub fn forward(f: Forwarding, r: u32) u32 {
        return f.c.forward(r);
    }
};

/// Collect garbage. Must only be called at a safepoint: every live reference
/// must be reachable through `Vm.visitRoots`.
pub fn collect(h: *Heap, vm: *Vm) !void {
    const gpa = vm.gpa;
    const used_before = h.top;
    const t_start = std.Io.Timestamp.now(vm.io, .awake);
    var c: Collector = .{ .heap = h, .vm = vm, .gpa = gpa };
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
    const nblocks = (h.top + block_words - 1) / block_words + 1;
    c.blocks = try gpa.alloc(Block, nblocks);
    defer gpa.free(c.blocks);
    @memset(c.blocks, .{ .base = 0, .live = 0, .grew = 0 });

    // 1. Mark (header bit, explicit gray stack), recording each live
    // object's extent in the block bitmaps: the later phases then visit
    // live objects only, never the garbage between them.
    vm.visitRoots(&c, Collector.markRef);
    c.parent = .null;
    c.drain();

    // 2. New addresses: each block's base is the live words below it. A
    // hashed object that slides down needs one extra word to keep its
    // address-derived hash; those are rare and handled in address order.
    std.mem.sortUnstable(u32, c.hashed.items, {}, std.sort.asc(u32));
    var new_top: u32 = 1;
    var hi: usize = 0;
    for (c.blocks, 0..) |*b, bi| {
        b.base = new_top;
        const block_end: u32 = @intCast((bi + 1) * block_words);
        while (hi < c.hashed.items.len and c.hashed.items[hi] < block_end) : (hi += 1) {
            const a = c.hashed.items[hi];
            if (c.forward(a) < a) b.grew |= @as(u64, 1) << @intCast(a % block_words);
        }
        new_top += @popCount(b.live) + @popCount(b.grew);
    }

    // Side tables keyed by object address follow their objects.
    @import("threads.zig").updateMonitors(vm, Forwarding{ .c = &c });

    // 3. Point every reference at its target's new home.
    vm.visitRoots(&c, Collector.updateRef);
    var a: u32 = c.nextLive(1);
    while (a < h.top) {
        const hd = h.header(.from(a)).*;
        c.visitRefs(a, Collector.updateRef);
        a = c.nextLive(a + c.objectWords(a, hd));
    }

    // 4. Slide objects down, in address order.
    a = c.nextLive(1);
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

    // Grow the soft limit so that live data never exceeds half of it.
    const want = @max(@as(u64, h.min_soft_limit), @as(u64, new_top) * 2);
    h.soft_limit = @intCast(@min(want, h.memory.len));
    h.gc_requested = false;
    h.gc_count += 1;

    // Give the now-unused tail back to the OS so resident memory tracks
    // the live set, not the high-water mark.
    releaseTail(h);

    if (h.verbose) {
        const ns: u64 = @intCast(t_start.durationTo(std.Io.Timestamp.now(vm.io, .awake)).toNanoseconds());
        h.gc_ns += ns;
        std.debug.print("[GC #{d}: {d}K -> {d}K, soft limit {d}K, {d} us, total {d} ms]\n", .{
            h.gc_count, used_before * 4 / 1024, new_top * 4 / 1024, h.soft_limit * 4 / 1024, ns / 1000, h.gc_ns / 1_000_000,
        });
    }
}

fn releaseTail(h: *Heap) void {
    const page_words = std.heap.pageSize() / 4;
    const start = std.mem.alignForward(usize, h.top, page_words);
    if (start >= h.memory.len) return;
    const region = h.memory[start..];
    const ptr: [*]align(std.heap.page_size_min) u8 = @ptrCast(@alignCast(region.ptr));
    std.posix.madvise(ptr, region.len * 4, std.posix.MADV.DONTNEED) catch {};
}
