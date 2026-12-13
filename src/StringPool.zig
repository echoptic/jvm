//! Global string interner. Every name, descriptor and Utf8 constant in every
//! loaded class is stored exactly once (0-terminated; JVM "modified UTF-8"
//! never contains a raw 0 byte, so this is lossless) and is referred to
//! everywhere else by a 4-byte `Str` offset. A 2-byte length precedes each
//! string, so `get` needs no strlen (0xffff: longer, measured instead).
//!
//! Storage is a list of segments that double in size and never move, so a
//! slice returned by `get` stays valid for the pool's lifetime: callers may
//! hold one across class loading (which interns) and may pass one back to
//! `intern`. Segment 0 holds offsets [0, base); segment k >= 1 holds
//! [base << (k-1), base << k). A string never straddles two segments.
const StringPool = @This();
const std = @import("std");
const Allocator = std.mem.Allocator;

const base_bits = 16;
const base: u32 = 1 << base_bits;
const max_segments = 32 - base_bits + 1;

segments: [max_segments]?[*]u8 = @splat(null),
/// Next free offset.
len: u32 = 0,
table: std.HashMapUnmanaged(u32, void, Context, std.hash_map.default_max_load_percentage) = .empty,

/// Offset of an interned string inside the pool.
pub const Str = enum(u32) {
    /// The empty string is always at offset 0.
    empty = 0,
    _,
};

const Context = struct {
    sp: *const StringPool,
    pub fn hash(c: Context, key: u32) u64 {
        return std.hash_map.hashString(c.sp.get(@fromBackingInt(key)));
    }
    pub fn eql(c: Context, a: u32, b: u32) bool {
        _ = c;
        return a == b;
    }
};

const Adapter = struct {
    sp: *const StringPool,
    pub fn hash(_: Adapter, s: []const u8) u64 {
        return std.hash_map.hashString(s);
    }
    pub fn eql(a: Adapter, s: []const u8, key: u32) bool {
        return std.mem.eql(u8, s, a.sp.get(@fromBackingInt(key)));
    }
};

fn segmentOf(off: u32) u5 {
    if (off < base) return 0;
    return @intCast(32 - @clz(off) - base_bits);
}

fn segmentStart(k: usize) u32 {
    return if (k == 0) 0 else base << @intCast(k - 1);
}

fn segmentSize(k: usize) usize {
    return if (k == 0) base else @as(usize, base) << @intCast(k - 1);
}

pub fn init(gpa: Allocator) !StringPool {
    var sp: StringPool = .{};
    _ = try sp.reserve(gpa, 1);
    sp.segments[0].?[0] = 0; // "" at offset 0
    sp.len = 1;
    // Even a small program's boot interns ~15k names: skip the early
    // rehashes (each rehash re-reads and re-hashes every string).
    try sp.table.ensureTotalCapacityContext(gpa, 16 * 1024, .{ .sp = &sp });
    return sp;
}

pub fn deinit(sp: *StringPool, gpa: Allocator) void {
    for (sp.segments, 0..) |seg, k| if (seg) |p| gpa.free(p[0..segmentSize(k)]);
    sp.table.deinit(gpa);
}

/// Bytes stored, including the unused tails of full segments.
pub fn bytesUsed(sp: *const StringPool) usize {
    return sp.len;
}

/// Find room for `n` contiguous bytes; returns their offset (not yet used).
fn reserve(sp: *StringPool, gpa: Allocator, n: usize) Allocator.Error!u32 {
    var off: usize = sp.len;
    var k: usize = segmentOf(sp.len);
    while (true) {
        if (k >= max_segments) return error.OutOfMemory;
        const start = segmentStart(k);
        const end = start + segmentSize(k);
        if (off < start) off = start;
        if (off + n <= end) break;
        k += 1;
    }
    if (sp.segments[k] == null) sp.segments[k] = (try gpa.alloc(u8, segmentSize(k))).ptr;
    return @intCast(off);
}

const long_len = 0xffff;

pub fn intern(sp: *StringPool, gpa: Allocator, string: []const u8) Allocator.Error!Str {
    if (string.len == 0) return .empty;
    // Reserve first: `string` may point into the pool, which never moves.
    const off = try sp.reserve(gpa, string.len + 3);
    const gop = try sp.table.getOrPutContextAdapted(gpa, string, Adapter{ .sp = sp }, Context{ .sp = sp });
    if (gop.found_existing) return @fromBackingInt(gop.key_ptr.*);
    const k = segmentOf(off);
    const dst = sp.segments[k].? + (off - segmentStart(k));
    std.mem.writeInt(u16, dst[0..2], @intCast(@min(string.len, long_len)), .little);
    @memcpy(dst[2..][0..string.len], string);
    dst[2 + string.len] = 0;
    sp.len = off + @as(u32, @intCast(string.len)) + 3;
    gop.key_ptr.* = off + 2;
    return @fromBackingInt(off + 2);
}

/// Look up without inserting.
pub fn find(sp: *const StringPool, string: []const u8) ?Str {
    if (string.len == 0) return .empty;
    const off = sp.table.getKeyAdapted(string, Adapter{ .sp = sp }) orelse return null;
    return @fromBackingInt(off);
}

pub fn get(sp: *const StringPool, s: Str) [:0]const u8 {
    const off = @backingInt(s);
    if (off == 0) return "";
    const k = segmentOf(off);
    const p = sp.segments[k].? + (off - segmentStart(k));
    const n = std.mem.readInt(u16, (p - 2)[0..2], .little);
    if (n == long_len) return std.mem.sliceTo(@as([*:0]const u8, @ptrCast(p)), 0);
    return p[0..n :0];
}

test "intern dedups" {
    const gpa = std.testing.allocator;
    var sp: StringPool = try .init(gpa);
    defer sp.deinit(gpa);
    const a = try sp.intern(gpa, "java/lang/Object");
    const b = try sp.intern(gpa, "java/lang/String");
    const c = try sp.intern(gpa, "java/lang/Object");
    try std.testing.expectEqual(a, c);
    try std.testing.expect(a != b);
    try std.testing.expectEqualStrings("java/lang/String", sp.get(b));
    try std.testing.expectEqual(Str.empty, try sp.intern(gpa, ""));
    try std.testing.expectEqual(b, sp.find("java/lang/String").?);
}

test "slices stay valid across growth and can be re-interned" {
    const gpa = std.testing.allocator;
    var sp: StringPool = try .init(gpa);
    defer sp.deinit(gpa);
    const first = sp.get(try sp.intern(gpa, "Ljava/lang/Object;"));
    var buf: [32]u8 = undefined;
    var strs: [40000]Str = undefined;
    for (&strs, 0..) |*s, i| s.* = try sp.intern(gpa, std.fmt.bufPrint(&buf, "name{d}", .{i}) catch unreachable);
    try std.testing.expect(sp.len > 4 * base);
    for (strs, 0..) |s, i| try std.testing.expectEqualStrings(std.fmt.bufPrint(&buf, "name{d}", .{i}) catch unreachable, sp.get(s));
    // A substring of a pooled string, interned after the pool grew.
    const inner = try sp.intern(gpa, first[1 .. first.len - 1]);
    try std.testing.expectEqualStrings("java/lang/Object", sp.get(inner));
    try std.testing.expectEqualStrings("Ljava/lang/Object;", first);
    // A string longer than the next segment skips ahead to one that fits.
    const long = try gpa.alloc(u8, 3 * base);
    defer gpa.free(long);
    @memset(long, 'x');
    const l = try sp.intern(gpa, long);
    try std.testing.expectEqual(long.len, sp.get(l).len);
}
