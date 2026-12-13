//! Locates class file bytes on the boot + user class path. Supports
//! directories and jar files. A jar is memory-mapped whole (read-only,
//! file-backed: only the pages of classes actually loaded are touched) and
//! indexed by ZipIndex, so opening rt.jar copies no names and reading a
//! class is a lookup, one decompression into the result and no syscalls.
const ClassPath = @This();
const std = @import("std");
const Io = std.Io;
const Allocator = std.mem.Allocator;
const ZipIndex = @import("ZipIndex.zig");
const Inflate = @import("inflate.zig");

io: Io,
gpa: Allocator,
entries: std.ArrayList(Entry) = .empty,
/// Decoder state for class extraction, allocated on first use (36 KiB).
inflate: ?*Inflate = null,

const Entry = union(enum) {
    dir: Io.Dir,
    jar: *ZipIndex,
};

fn readJar(cp: *ClassPath, jar: *const ZipIndex, class_name: []const u8) !?[]u8 {
    var buf: [1024]u8 = undefined;
    if (class_name.len + ".class".len > buf.len) return null;
    @memcpy(buf[0..class_name.len], class_name);
    @memcpy(buf[class_name.len..][0..".class".len], ".class");
    const off = jar.find(buf[0 .. class_name.len + ".class".len]) orelse return null;
    const e = jar.entry(off);
    if (e.loc_offset + ZipIndex.local_header_len > jar.data.len) return error.ZipBadFileOffset;
    const start = ZipIndex.dataOffset(jar.data[@intCast(e.loc_offset)..][0..ZipIndex.local_header_len], e.loc_offset) orelse
        return error.ZipBadFileOffset;
    const stored = switch (e.method) {
        0 => e.size,
        8 => e.csize,
        else => return error.UnsupportedCompressionMethod,
    };
    if (start + stored > jar.data.len) return error.ZipTruncated;
    const in = jar.data[@intCast(start)..][0..@intCast(stored)];
    const out = try cp.gpa.alloc(u8, @intCast(e.size));
    errdefer cp.gpa.free(out);
    if (e.method == 0) {
        @memcpy(out, in);
        return out;
    }
    const z = cp.inflate orelse blk: {
        const z = try cp.gpa.create(Inflate);
        cp.inflate = z;
        break :blk z;
    };
    z.* = .init(true);
    const consumed, const written = z.run(in, out) catch return error.ZipDecompressFailed;
    _ = consumed;
    if (written != out.len) return error.ZipDecompressTruncated;
    return out;
}

pub fn init(gpa: Allocator, io: Io) ClassPath {
    return .{ .io = io, .gpa = gpa };
}

pub fn deinit(cp: *ClassPath) void {
    for (cp.entries.items) |e| switch (e) {
        .dir => |d| d.close(cp.io),
        .jar => |j| j.close(cp.gpa, cp.io),
    };
    cp.entries.deinit(cp.gpa);
    if (cp.inflate) |z| cp.gpa.destroy(z);
}

/// Add a ':'-separated list of directories and jars.
pub fn addPath(cp: *ClassPath, path_list: []const u8) !void {
    var it = std.mem.tokenizeScalar(u8, path_list, ':');
    while (it.next()) |p| try cp.add(p);
}

pub fn add(cp: *ClassPath, path: []const u8) !void {
    if (std.ascii.endsWithIgnoreCase(path, ".jar") or std.ascii.endsWithIgnoreCase(path, ".zip")) {
        const jar = try ZipIndex.open(cp.gpa, cp.io, path, true);
        try cp.entries.append(cp.gpa, .{ .jar = jar });
    } else {
        const dir = try Io.Dir.cwd().openDir(cp.io, path, .{});
        try cp.entries.append(cp.gpa, .{ .dir = dir });
    }
}

/// Returns the bytes of `class_name` ("java/lang/Object"), owned by caller.
pub fn read(cp: *ClassPath, class_name: []const u8) !?[]u8 {
    for (cp.entries.items) |e| switch (e) {
        .jar => |j| if (try cp.readJar(j, class_name)) |bytes| return bytes,
        .dir => |d| {
            var path_buf: [std.fs.max_path_bytes]u8 = undefined;
            const path = std.fmt.bufPrint(&path_buf, "{s}.class", .{class_name}) catch continue;
            return d.readFileAlloc(cp.io, path, cp.gpa, .limited(64 << 20)) catch |err| switch (err) {
                error.FileNotFound => continue,
                else => |er| return er,
            };
        },
    };
    return null;
}
