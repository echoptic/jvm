//! A zip archive's central directory, indexed by name without any
//! per-entry objects: the directory stays memory-mapped (file-backed, so
//! shared with the page cache and never copied) and the index holds just
//! each record's u32 offset into it, once in directory order (`records`)
//! and once in a hash set whose context hashes the name in place.
//!
//! Used by the boot class path (ClassPath.zig, which maps the whole jar
//! and reads classes straight out of the mapping) and by
//! java.util.zip.ZipFile (natives_zip.zig, which maps only the directory,
//! like the JDK's own zip_util, and reads entry data with pread).
const ZipIndex = @This();
const std = @import("std");
const Io = std.Io;
const Allocator = std.mem.Allocator;

file: Io.File,
map: Io.File.MemoryMap,
/// The central directory, inside `map.memory`.
cen: []const u8,
/// The whole file when it was mapped whole (`map_all`), else empty.
data: []const u8,
/// Offset into `cen` of every record, in directory order.
records: []u32,
/// Names -> offset into `cen` (the key; there is no value).
names: std.HashMapUnmanaged(u32, void, Context, std.hash_map.default_max_load_percentage) = .empty,
comment: []const u8,
starts_with_loc: bool,
manifest_num: i32,

pub const header_len = 46;
pub const local_header_len = 30;
const cen_sig = 0x02014b50;
const loc_sig = 0x04034b50;

pub fn le16(b: []const u8) u16 {
    return std.mem.readInt(u16, b[0..2], .little);
}
pub fn le32(b: []const u8) u32 {
    return std.mem.readInt(u32, b[0..4], .little);
}
pub fn le64(b: []const u8) u64 {
    return std.mem.readInt(u64, b[0..8], .little);
}

/// Name of the record at `off` in `cen`.
pub fn nameAt(cen: []const u8, off: u32) []const u8 {
    const h = cen[off..];
    return h[header_len..][0..le16(h[28..])];
}

const Context = struct {
    cen: []const u8,
    pub fn hash(c: Context, off: u32) u64 {
        return std.hash_map.hashString(nameAt(c.cen, off));
    }
    pub fn eql(c: Context, a: u32, b: u32) bool {
        return std.mem.eql(u8, nameAt(c.cen, a), nameAt(c.cen, b));
    }
};

const Adapter = struct {
    cen: []const u8,
    pub fn hash(_: Adapter, name: []const u8) u64 {
        return std.hash_map.hashString(name);
    }
    pub fn eql(c: Adapter, name: []const u8, off: u32) bool {
        return std.mem.eql(u8, name, nameAt(c.cen, off));
    }
};

pub const OpenError = error{ NotZip, OutOfMemory, EndOfStream } || Io.File.OpenError || Io.File.MemoryMap.CreateError || Io.File.LengthError;

/// `map_all`: map the whole file (entry data is then read from `data`),
/// else only the central directory.
pub fn open(gpa: Allocator, io: Io, path: []const u8, map_all: bool) OpenError!*ZipIndex {
    const file = try Io.Dir.cwd().openFile(io, path, .{});
    errdefer file.close(io);
    const size = try file.length(io);
    if (size < 22) return error.NotZip;

    // The end record is usually the last 22 bytes; a comment (at most
    // 64 KiB) can push it further back.
    var small: [1024]u8 = undefined;
    var tail: []u8 = small[0..@intCast(@min(size, small.len))];
    var big: []u8 = &.{};
    defer gpa.free(big);
    try readAt(io, file, tail, size - tail.len);
    const e = findEnd(tail) orelse blk: {
        if (tail.len == size) return error.NotZip;
        big = try gpa.alloc(u8, @intCast(@min(size, 0xffff + 22)));
        tail = big;
        try readAt(io, file, tail, size - tail.len);
        break :blk findEnd(tail) orelse return error.NotZip;
    };
    var total: u64 = le16(tail[e + 10 ..]);
    var cen_size: u64 = le32(tail[e + 12 ..]);
    var cen_off: u64 = le32(tail[e + 16 ..]);
    const comment_len = @min(le16(tail[e + 20 ..]), tail.len - e - 22);
    if (e >= 20 and le32(tail[e - 20 ..]) == 0x07064b50) {
        var rec: [56]u8 = undefined;
        try readAt(io, file, &rec, le64(tail[e - 20 + 8 ..]));
        if (le32(&rec) == 0x06064b50) {
            total = le64(rec[32..]);
            cen_size = le64(rec[40..]);
            cen_off = le64(rec[48..]);
        }
    }
    if (cen_off + cen_size > size or cen_size > std.math.maxInt(u32)) return error.NotZip;

    const page = std.heap.pageSize();
    const map_off: u64 = if (map_all) 0 else std.mem.alignBackward(u64, cen_off, page);
    const map_len: usize = @intCast(if (map_all) size else cen_off + cen_size - map_off);
    var map = try Io.File.MemoryMap.create(io, file, .{
        .len = @max(map_len, 1),
        .offset = map_off,
        .protection = .{ .read = true, .write = false },
        .populate = false,
    });
    errdefer map.destroy(io);
    const cen = map.memory[@intCast(cen_off - map_off)..][0..@intCast(cen_size)];

    const z = try gpa.create(ZipIndex);
    errdefer gpa.destroy(z);
    const comment = try gpa.dupe(u8, tail[e + 22 ..][0..comment_len]);
    errdefer gpa.free(comment);
    var records: std.ArrayList(u32) = .empty;
    errdefer records.deinit(gpa);
    try records.ensureTotalCapacity(gpa, @intCast(@min(total, cen_size / header_len)));
    z.* = .{
        .file = file,
        .map = map,
        .cen = cen,
        .data = if (map_all) map.memory[0..@intCast(size)] else &.{},
        .records = &.{},
        .comment = comment,
        .starts_with_loc = false,
        .manifest_num = 0,
    };
    errdefer z.names.deinit(gpa);
    try z.names.ensureTotalCapacityContext(gpa, @intCast(records.capacity), .{ .cen = cen });
    var p: usize = 0;
    while (p + header_len <= cen.len and le32(cen[p..]) == cen_sig) {
        const h = cen[p..];
        const end = p + header_len + @as(usize, le16(h[28..])) + le16(h[30..]) + le16(h[32..]);
        if (end > cen.len) return error.NotZip;
        const off: u32 = @intCast(p);
        try records.append(gpa, off);
        const name = nameAt(cen, off);
        // Like zip_util, the first of duplicate names wins.
        const gop = try z.names.getOrPutContextAdapted(gpa, name, Adapter{ .cen = cen }, .{ .cen = cen });
        if (!gop.found_existing) gop.key_ptr.* = off;
        if (name.len == 20 and std.ascii.eqlIgnoreCase(name, "META-INF/MANIFEST.MF")) z.manifest_num += 1;
        p = end;
    }
    z.records = try records.toOwnedSlice(gpa);
    var sig: [4]u8 = undefined;
    if (map_all) {
        @memcpy(&sig, z.data[0..4]);
    } else {
        readAt(io, file, &sig, 0) catch {};
    }
    z.starts_with_loc = le32(&sig) == loc_sig;
    return z;
}

fn findEnd(tail: []const u8) ?usize {
    if (tail.len < 22) return null;
    var e = tail.len - 22;
    while (true) : (e -= 1) {
        if (le32(tail[e..]) == 0x06054b50) return e;
        if (e == 0) return null;
    }
}

pub fn readAt(io: Io, file: Io.File, buf: []u8, off: u64) !void {
    var done: usize = 0;
    while (done < buf.len) {
        const n = try file.readPositional(io, &.{buf[done..]}, off + done);
        if (n == 0) return error.EndOfStream;
        done += n;
    }
}

pub fn close(z: *ZipIndex, gpa: Allocator, io: Io) void {
    z.names.deinit(gpa);
    gpa.free(z.records);
    gpa.free(z.comment);
    z.map.destroy(io);
    z.file.close(io);
    gpa.destroy(z);
}

/// Offset into `cen` of the record named `name`.
pub fn find(z: *const ZipIndex, name: []const u8) ?u32 {
    return z.names.getKeyAdapted(name, Adapter{ .cen = z.cen });
}

/// The decoded fields of one central directory record.
pub const Entry = struct {
    name: []const u8,
    extra: []const u8,
    comment: []const u8,
    flag: u16,
    method: u16,
    time: u32,
    crc: u32,
    csize: u64,
    size: u64,
    loc_offset: u64,
};

pub fn entry(z: *const ZipIndex, off: u32) Entry {
    return entryAt(z.cen[off..]);
}

/// Decodes the record that `h` starts with (ZIP64 sizes included).
pub fn entryAt(h: []const u8) Entry {
    const nlen = le16(h[28..]);
    const elen = le16(h[30..]);
    const clen = le16(h[32..]);
    const extra = h[header_len + nlen ..][0..elen];
    var ent: Entry = .{
        .name = h[header_len..][0..nlen],
        .extra = extra,
        .comment = h[header_len + nlen + elen ..][0..clen],
        .flag = le16(h[8..]),
        .method = le16(h[10..]),
        .time = le32(h[12..]),
        .crc = le32(h[16..]),
        .csize = le32(h[20..]),
        .size = le32(h[24..]),
        .loc_offset = le32(h[42..]),
    };
    if (ent.size == 0xffffffff or ent.csize == 0xffffffff or ent.loc_offset == 0xffffffff) {
        var i: usize = 0;
        while (i + 4 <= extra.len) {
            const id = le16(extra[i..]);
            const sz = le16(extra[i + 2 ..]);
            if (i + 4 + sz > extra.len) break;
            if (id == 0x0001) {
                var d = extra[i + 4 ..][0..sz];
                if (ent.size == 0xffffffff and d.len >= 8) {
                    ent.size = le64(d);
                    d = d[8..];
                }
                if (ent.csize == 0xffffffff and d.len >= 8) {
                    ent.csize = le64(d);
                    d = d[8..];
                }
                if (ent.loc_offset == 0xffffffff and d.len >= 8) ent.loc_offset = le64(d);
                break;
            }
            i += 4 + sz;
        }
    }
    return ent;
}

/// Offset in the file of the entry's data, from its local header.
pub fn dataOffset(loc: *const [local_header_len]u8, loc_offset: u64) ?u64 {
    if (le32(loc) != loc_sig) return null;
    return loc_offset + local_header_len + le16(loc[26..]) + le16(loc[28..]);
}
