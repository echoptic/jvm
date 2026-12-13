//! java.util.zip / java.util.jar natives (what libzip.so provides to JDK 8):
//! ZipFile over a parsed central directory, Inflater (src/inflate.zig),
//! Deflater (std.compress.flate.Compress), CRC32 and Adler32.
//!
//! Native handles (`jzfile`, `jzentry`, z_stream addresses) are Zig
//! pointers passed to Java as longs.
const std = @import("std");
const Vm = @import("Vm.zig");
const types = @import("types.zig");
const natives = @import("natives.zig");
const Inflate = @import("inflate.zig");
const threads = @import("threads.zig");
const ZipIndex = @import("ZipIndex.zig");
const Ref = types.Ref;
const Thread = Vm.Thread;
const Error = Vm.Error;
const Entry = natives.Entry;
const ref = natives.ref;
const int = natives.int;
const long = natives.long;
const retInt = natives.retInt;
const retRef = natives.retRef;

pub const entries = [_]Entry{
    .{ "java/util/zip/ZipFile.initIDs()V", natives.noop },
    .{ "java/util/zip/ZipFile.open(Ljava/lang/String;IJZ)J", zipOpen },
    .{ "java/util/zip/ZipFile.getTotal(J)I", zipGetTotal },
    .{ "java/util/zip/ZipFile.startsWithLOC(J)Z", zipStartsWithLoc },
    .{ "java/util/zip/ZipFile.getManifestNum(J)I", zipGetManifestNum },
    .{ "java/util/zip/ZipFile.getEntry(J[B)J", zipGetEntry },
    .{ "java/util/zip/ZipFile.getEntry(Ljava/lang/String;)Ljava/util/zip/ZipEntry;", zipGetEntryString },
    .{ "java/util/zip/ZipFile.getEntry(J[BZ)J", zipGetEntry },
    .{ "java/util/zip/ZipFile.freeEntry(JJ)V", natives.noop },
    .{ "java/util/zip/ZipFile.getNextEntry(JI)J", zipGetNextEntry },
    .{ "java/util/zip/ZipFile.close(J)V", zipClose },
    .{ "java/util/zip/ZipFile.read(JJJ[BII)I", zipRead },
    .{ "java/util/zip/ZipFile.getEntryTime(J)J", zipGetEntryTime },
    .{ "java/util/zip/ZipFile.getEntryCrc(J)J", zipGetEntryCrc },
    .{ "java/util/zip/ZipFile.getEntryCSize(J)J", zipGetEntryCSize },
    .{ "java/util/zip/ZipFile.getEntrySize(J)J", zipGetEntrySize },
    .{ "java/util/zip/ZipFile.getEntryMethod(J)I", zipGetEntryMethod },
    .{ "java/util/zip/ZipFile.getEntryFlag(J)I", zipGetEntryFlag },
    .{ "java/util/zip/ZipFile.getCommentBytes(J)[B", zipGetCommentBytes },
    .{ "java/util/zip/ZipFile.getEntryBytes(JI)[B", zipGetEntryBytes },
    .{ "java/util/zip/ZipFile.getZipMessage(J)Ljava/lang/String;", natives.returnNull },
    .{ "java/util/jar/JarFile.getMetaInfEntryNames()[Ljava/lang/String;", jarGetMetaInfEntryNames },

    .{ "java/util/zip/Inflater.initIDs()V", natives.noop },
    .{ "java/util/zip/Inflater.init(Z)J", inflaterInit },
    .{ "java/util/zip/Inflater.setDictionary(J[BII)V", inflaterSetDictionary },
    .{ "java/util/zip/Inflater.inflateBytes(J[BII)I", inflaterInflateBytes },
    .{ "java/util/zip/Inflater.getAdler(J)I", inflaterGetAdler },
    .{ "java/util/zip/Inflater.reset(J)V", inflaterReset },
    .{ "java/util/zip/Inflater.end(J)V", inflaterEnd },

    .{ "java/util/zip/Deflater.initIDs()V", natives.noop },
    .{ "java/util/zip/Deflater.init(IIZ)J", deflaterInit },
    .{ "java/util/zip/Deflater.setDictionary(J[BII)V", natives.noop },
    .{ "java/util/zip/Deflater.deflateBytes(J[BIII)I", deflaterDeflateBytes },
    .{ "java/util/zip/Deflater.getAdler(J)I", deflaterGetAdler },
    .{ "java/util/zip/Deflater.reset(J)V", deflaterReset },
    .{ "java/util/zip/Deflater.end(J)V", deflaterEnd },

    .{ "java/util/zip/CRC32.update(II)I", crc32Update },
    .{ "java/util/zip/CRC32.updateBytes(I[BII)I", crc32UpdateBytes },
    .{ "java/util/zip/CRC32.updateByteBuffer(IJII)I", crc32UpdateByteBuffer },
    .{ "java/util/zip/Adler32.update(II)I", adler32Update },
    .{ "java/util/zip/Adler32.updateBytes(I[BII)I", adler32UpdateBytes },
    .{ "java/util/zip/Adler32.updateByteBuffer(IJII)I", adler32UpdateByteBuffer },
};

/// Native zip handles live as long as Java code keeps them; finalizers
/// do not run, so ones never closed stay until exit. Keep them out of the
/// leak-checking debug allocator.
const native_gpa = std.heap.smp_allocator;

fn ptr(comptime T: type, v: u64) *T {
    return @ptrFromInt(@as(usize, @intCast(v)));
}

/// Bounds-checked `arr[off..off+len]` of a byte[] argument.
fn byteRange(vm: *Vm, t: *Thread, arr: Ref, off: i32, len: i32) Error![]u8 {
    if (arr == .null) return vm.throwNpe(t);
    const data = vm.heap.arrayData(u8, arr);
    if (off < 0 or len < 0 or @as(i64, off) + len > data.len) return vm.throw(t, "java/lang/ArrayIndexOutOfBoundsException", null);
    const p: [*]u8 = @ptrCast(data.ptr);
    return p[@intCast(off)..][0..@intCast(len)];
}

// ------------------------------------------------------------- ZipFile

/// An open zip file (see ZipIndex.zig: the mapped central directory and a
/// name index). A `jzentry` is the address of the entry's record in the
/// mapped directory, so entries cost nothing until Java asks for one, and
/// `freeEntry` has nothing to free. Every field is decoded from the record
/// on use; the offset of the entry data (read from its local header) is
/// remembered in a small cache.
const ZipFile = struct {
    idx: *ZipIndex,
    data_cache: [16]struct { loc: u64 = std.math.maxInt(u64), data: u64 = 0 } = @splat(.{}),
};

fn openZip(vm: *Vm, path: []const u8) !*ZipFile {
    const idx = try ZipIndex.open(native_gpa, vm.io, path, false);
    errdefer idx.close(native_gpa, vm.io);
    const z = try native_gpa.create(ZipFile);
    z.* = .{ .idx = idx };
    return z;
}

fn closeZip(vm: *Vm, z: *ZipFile) void {
    z.idx.close(native_gpa, vm.io);
    native_gpa.destroy(z);
}

fn entryRef(idx: *const ZipIndex, off: u32) u64 {
    return @intFromPtr(idx.cen.ptr + off);
}

/// The record a `jzentry` points at (its length is bounded by the record's
/// own name/extra/comment lengths, which `entryAt` reads).
fn entryOf(jzentry: u64) ZipIndex.Entry {
    const p: [*]const u8 = @ptrFromInt(@as(usize, @intCast(jzentry)));
    const h = p[0..ZipIndex.header_len];
    const len = ZipIndex.header_len + @as(usize, ZipIndex.le16(h[28..])) + ZipIndex.le16(h[30..]) + ZipIndex.le16(h[32..]);
    return ZipIndex.entryAt(p[0..len]);
}

fn zipOpen(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const path = try vm.stringToUtf8(vm.gpa, ref(args, 0), false);
    defer vm.gpa.free(path);
    const z = openZip(vm, path) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.FileNotFound => return vm.throwFmt(t, "java/io/FileNotFoundException", "{s} (No such file or directory)", .{path}),
        else => return vm.throwFmt(t, "java/util/zip/ZipException", "error in opening zip file", .{}),
    };
    return @intFromPtr(z);
}

fn zipGetTotal(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return ptr(ZipFile, long(args, 0)).idx.records.len;
}

fn zipStartsWithLoc(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return @intFromBool(ptr(ZipFile, long(args, 0)).idx.starts_with_loc);
}

fn zipGetManifestNum(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retInt(ptr(ZipFile, long(args, 0)).idx.manifest_num);
}

fn zipGetEntry(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const z = ptr(ZipFile, long(args, 0));
    const name = vm.heap.arrayData(u8, ref(args, 2));
    const bytes: [*]const u8 = @ptrCast(name.ptr);
    // getEntry(J[BZ)J: addSlash also finds "name/" (a directory entry).
    const add_slash = args.len > 3 and args[3] != 0;
    return lookupEntry(z.idx, bytes[0..name.len], add_slash);
}

fn lookupEntry(idx: *const ZipIndex, name: []const u8, add_slash: bool) u64 {
    if (idx.find(name)) |off| return entryRef(idx, off);
    if (!add_slash or name.len == 0 or name[name.len - 1] == '/' or name.len >= 1024) return 0;
    var buf: [1024]u8 = undefined;
    @memcpy(buf[0..name.len], name);
    buf[name.len] = '/';
    const off = idx.find(buf[0 .. name.len + 1]) orelse return 0;
    return entryRef(idx, off);
}

/// ZipFile.getEntry(String), intrinsified: class loaders probe every jar
/// on their path, and nearly every probe misses. The JDK code encodes the
/// name in Java first; here an ASCII name (practically every class or
/// resource path) is looked up directly. Other names, and every hit, go
/// through the JDK's own ZipCoder.getBytes / getZipEntry. As in the JDK, a
/// miss retries with a trailing '/', and with `ensuretrailingslash` the
/// entry keeps its stored name ("dir/").
fn zipGetEntryString(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const h = try vm.pushHandle(ref(args, 0));
    defer vm.popHandles(h);
    const name_h = try vm.pushHandle(ref(args, 1));
    if (vm.handle(name_h) == .null) return vm.throw(t, "java/lang/NullPointerException", "name");
    try threads.enter(vm, t, @ptrCast(&vm.handles.items[h]));
    defer {
        const exc = t.exception;
        threads.exit(vm, t, vm.handle(h)) catch {};
        t.exception = exc;
    }
    const jz = vm.heap.get(u64, vm.handle(h), try vm.fieldOffset("java/util/zip/ZipFile", "jzfile", "J"));
    if (jz == 0) return vm.throw(t, "java/lang/IllegalStateException", "zip file closed");
    const z = ptr(ZipFile, jz);
    const idx = z.idx;
    const chars = vm.stringChars(vm.handle(name_h));
    var buf: [512]u8 = undefined;
    const ascii = chars.len <= buf.len and for (chars) |ch| {
        if (ch >= 0x80) break false;
    } else true;
    const entry = if (ascii) blk: {
        for (chars, 0..) |ch, i| buf[i] = @intCast(ch);
        break :blk lookupEntry(idx, buf[0..chars.len], true);
    } else blk: {
        const zc = vm.heap.getRef(vm.handle(h), try vm.fieldOffset("java/util/zip/ZipFile", "zc", "Ljava/util/zip/ZipCoder;"));
        const bytes: Ref = .from(@truncate(try vm.callVirtual(t, zc, "getBytes", "(Ljava/lang/String;)[B", &.{ .{ .ref = zc }, .{ .ref = vm.handle(name_h) } })));
        const data = vm.heap.arrayData(u8, bytes);
        const p: [*]const u8 = @ptrCast(data.ptr);
        break :blk lookupEntry(idx, p[0..data.len], true);
    };
    if (entry == 0) return 0;
    const keep_slash = try vm.getStatic(t, "java/util/zip/ZipFile", "ensuretrailingslash", "Z") != 0;
    const zip_file = try vm.loadOrThrow(t, try vm.intern("java/util/zip/ZipFile"));
    const get = vm.findDeclaredMethod(zip_file, try vm.intern("getZipEntry"), try vm.intern("(Ljava/lang/String;J)Ljava/util/zip/ZipEntry;")) orelse return error.InternalError;
    const name_arg: Ref = if (keep_slash) .null else vm.handle(name_h);
    return vm.call(t, get, &.{ .{ .ref = vm.handle(h) }, .{ .ref = name_arg }, .{ .long = @bitCast(entry) } });
}

fn zipGetNextEntry(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const idx = ptr(ZipFile, long(args, 0)).idx;
    const i: usize = @intCast(int(args, 2));
    if (i >= idx.records.len) return 0;
    return entryRef(idx, idx.records[i]);
}

fn zipClose(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    closeZip(vm, ptr(ZipFile, long(args, 0)));
    return 0;
}

/// read(jzfile, jzentry, pos, b, off, len): raw (possibly compressed)
/// entry bytes starting at `pos`.
fn zipRead(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const z = ptr(ZipFile, long(args, 0));
    const ent = entryOf(long(args, 2));
    const pos = long(args, 4);
    const dst = try byteRange(vm, t, ref(args, 6), int(args, 7), int(args, 8));
    const slot = &z.data_cache[@as(usize, @truncate(ent.loc_offset >> 4)) % z.data_cache.len];
    const data_off = if (slot.loc == ent.loc_offset) slot.data else blk: {
        var loc: [ZipIndex.local_header_len]u8 = undefined;
        ZipIndex.readAt(vm.io, z.idx.file, &loc, ent.loc_offset) catch return vm.throw(t, "java/util/zip/ZipException", "invalid LOC header");
        const off = ZipIndex.dataOffset(&loc, ent.loc_offset) orelse return vm.throw(t, "java/util/zip/ZipException", "invalid LOC header (bad signature)");
        slot.* = .{ .loc = ent.loc_offset, .data = off };
        break :blk off;
    };
    const avail = if (ent.method == 0) ent.size else ent.csize;
    if (pos >= avail) return retInt(-1);
    const n: usize = @intCast(@min(dst.len, avail - pos));
    // The heap does not move during a native that does not allocate.
    const got = z.idx.file.readPositional(vm.io, &.{dst[0..n]}, data_off + pos) catch
        return vm.throw(t, "java/util/zip/ZipException", "read error");
    return got;
}

fn zipGetEntryTime(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return entryOf(long(args, 0)).time;
}
fn zipGetEntryCrc(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return entryOf(long(args, 0)).crc;
}
fn zipGetEntryCSize(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const e = entryOf(long(args, 0));
    return if (e.method == 0) e.size else e.csize;
}
fn zipGetEntrySize(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return entryOf(long(args, 0)).size;
}
fn zipGetEntryMethod(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return entryOf(long(args, 0)).method;
}
fn zipGetEntryFlag(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return entryOf(long(args, 0)).flag;
}

fn newByteArray(vm: *Vm, t: *Thread, bytes: []const u8) Error!Ref {
    const arr = try vm.newPrimitiveArray(t, .byte, @intCast(bytes.len));
    @memcpy(vm.heap.arrayData(u8, arr), bytes);
    return arr;
}

fn zipGetCommentBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const idx = ptr(ZipFile, long(args, 0)).idx;
    if (idx.comment.len == 0) return 0;
    return retRef(try newByteArray(vm, t, idx.comment));
}

fn zipGetEntryBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = entryOf(long(args, 0));
    const bytes = switch (int(args, 2)) {
        0 => e.name,
        1 => e.extra,
        else => e.comment,
    };
    if (bytes.len == 0 and int(args, 2) != 0) return 0;
    return retRef(try newByteArray(vm, t, bytes));
}

fn isMetaInf(name: []const u8) bool {
    return name.len >= 9 and std.ascii.eqlIgnoreCase(name[0..9], "META-INF/");
}

fn jarGetMetaInfEntryNames(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const jzfile = vm.heap.get(u64, ref(args, 0), try vm.fieldOffset("java/util/zip/ZipFile", "jzfile", "J"));
    const idx = ptr(ZipFile, jzfile).idx;
    var count: i32 = 0;
    for (idx.records) |off| {
        if (isMetaInf(ZipIndex.nameAt(idx.cen, off))) count += 1;
    }
    if (count == 0) return 0;
    const ac = vm.loadClassByName("[Ljava/lang/String;") catch return error.InternalError;
    const h = try vm.pushHandle(try vm.newArray(t, ac, count));
    defer vm.popHandles(h);
    var i: usize = 0;
    for (idx.records) |off| {
        const name = ZipIndex.nameAt(idx.cen, off);
        if (isMetaInf(name)) {
            const s = try vm.newString(t, name);
            vm.heap.arrayData(u32, vm.handle(h))[i] = s.raw();
            i += 1;
        }
    }
    return retRef(vm.handle(h));
}

// ------------------------------------------------------------- Inflater

const InflaterFields = struct { buf: u32, off: u32, len: u32, finished: u32, need_dict: u32 };
var inflater_fields: ?InflaterFields = null;

fn inflaterFields(vm: *Vm) Error!InflaterFields {
    if (inflater_fields) |f| return f;
    const c = "java/util/zip/Inflater";
    const f: InflaterFields = .{
        .buf = try vm.fieldOffset(c, "buf", "[B"),
        .off = try vm.fieldOffset(c, "off", "I"),
        .len = try vm.fieldOffset(c, "len", "I"),
        .finished = try vm.fieldOffset(c, "finished", "Z"),
        .need_dict = try vm.fieldOffset(c, "needDict", "Z"),
    };
    inflater_fields = f;
    return f;
}

fn inflaterInit(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const z = try native_gpa.create(Inflate);
    z.* = .init(args[0] != 0);
    return @intFromPtr(z);
}

fn inflaterSetDictionary(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const z = ptr(Inflate, long(args, 0));
    z.setDictionary(try byteRange(vm, t, ref(args, 2), int(args, 3), int(args, 4)));
    return 0;
}

/// inflateBytes(addr, b, off, len): consumes this.buf[off..off+len],
/// updating off/len, finished and needDict; returns bytes written.
fn inflaterInflateBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const f = try inflaterFields(vm);
    const self = ref(args, 0);
    const z = ptr(Inflate, long(args, 1));
    const out = try byteRange(vm, t, ref(args, 3), int(args, 4), int(args, 5));
    const in_off = vm.heap.get(i32, self, f.off);
    const in_len = vm.heap.get(i32, self, f.len);
    const in = try byteRange(vm, t, vm.heap.getRef(self, f.buf), in_off, in_len);
    const consumed, const written = z.run(in, out) catch {
        return vm.throw(t, "java/util/zip/DataFormatException", Inflate.message);
    };
    vm.heap.set(i32, self, f.off, in_off + @as(i32, @intCast(consumed)));
    vm.heap.set(i32, self, f.len, in_len - @as(i32, @intCast(consumed)));
    if (z.finished()) vm.heap.set(u8, self, f.finished, 1);
    if (z.needsDictionary()) vm.heap.set(u8, self, f.need_dict, 1);
    return written;
}

fn inflaterGetAdler(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return ptr(Inflate, long(args, 0)).adler;
}

fn inflaterReset(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    ptr(Inflate, long(args, 0)).reset();
    return 0;
}

fn inflaterEnd(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    native_gpa.destroy(ptr(Inflate, long(args, 0)));
    return 0;
}

// ------------------------------------------------------------- Deflater

const flate = std.compress.flate;

/// Input is handed to the compressor as soon as Java supplies it; the
/// compressed bytes wait in `pending` until Java's output buffer takes them.
const Deflate = struct {
    gpa: std.mem.Allocator,
    nowrap: bool,
    level: i32,
    pending: std.Io.Writer.Allocating,
    taken: usize = 0,
    window: []u8,
    comp: flate.Compress,
    finished: bool = false,
    adler: std.hash.Adler32 = .{},

    fn create(gpa: std.mem.Allocator, level: i32, nowrap: bool) !*Deflate {
        const d = try gpa.create(Deflate);
        errdefer gpa.destroy(d);
        const window = try gpa.alloc(u8, flate.max_window_len);
        d.* = .{
            .gpa = gpa,
            .nowrap = nowrap,
            .level = level,
            .pending = try .initCapacity(gpa, 4096),
            .window = window,
            .comp = undefined,
        };
        try d.start();
        return d;
    }

    fn start(d: *Deflate) !void {
        if (d.level == 0) {
            // NO_COMPRESSION: stored blocks, written by `storeInput`.
            if (!d.nowrap) try d.pending.writer.writeAll(&.{ 0x78, 0x01 });
            return;
        }
        const opts: flate.Compress.Options = switch (d.level) {
            0, 1 => .level_1,
            2 => .level_2,
            3 => .level_3,
            4 => .level_4,
            5 => .level_5,
            7 => .level_7,
            8 => .level_8,
            9 => .level_9,
            else => .level_6,
        };
        d.comp = try .init(&d.pending.writer, d.window, if (d.nowrap) .raw else .zlib, opts);
    }

    /// Non-final stored blocks of at most 64 KiB - 1.
    fn storeInput(d: *Deflate, in: []const u8) !void {
        const w = &d.pending.writer;
        var rest = in;
        while (rest.len > 0) {
            const n: u16 = @intCast(@min(rest.len, 0xffff));
            try w.writeByte(0);
            try w.writeInt(u16, n, .little);
            try w.writeInt(u16, ~n, .little);
            try w.writeAll(rest[0..n]);
            rest = rest[n..];
        }
    }

    /// An empty final stored block, then the zlib trailer.
    fn storeFinish(d: *Deflate) !void {
        const w = &d.pending.writer;
        try w.writeAll(&.{ 1, 0, 0, 0xff, 0xff });
        if (!d.nowrap) try w.writeInt(u32, d.adler.adler, .big);
    }

    fn reset(d: *Deflate) !void {
        d.pending.clearRetainingCapacity();
        d.taken = 0;
        d.finished = false;
        d.adler = .{};
        try d.start();
    }

    fn destroy(d: *Deflate) void {
        d.pending.deinit();
        d.gpa.free(d.window);
        d.gpa.destroy(d);
    }
};

const DeflaterFields = struct { buf: u32, off: u32, len: u32, finish: u32, finished: u32, set_params: u32 };
var deflater_fields: ?DeflaterFields = null;

fn deflaterFields(vm: *Vm) Error!DeflaterFields {
    if (deflater_fields) |f| return f;
    const c = "java/util/zip/Deflater";
    const f: DeflaterFields = .{
        .buf = try vm.fieldOffset(c, "buf", "[B"),
        .off = try vm.fieldOffset(c, "off", "I"),
        .len = try vm.fieldOffset(c, "len", "I"),
        .finish = try vm.fieldOffset(c, "finish", "Z"),
        .finished = try vm.fieldOffset(c, "finished", "Z"),
        .set_params = try vm.fieldOffset(c, "setParams", "Z"),
    };
    deflater_fields = f;
    return f;
}

fn deflaterInit(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const d = Deflate.create(native_gpa, int(args, 0), args[2] != 0) catch return error.OutOfMemory;
    return @intFromPtr(d);
}

/// deflateBytes(addr, b, off, len, flush)
fn deflaterDeflateBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const f = try deflaterFields(vm);
    const self = ref(args, 0);
    const d = ptr(Deflate, long(args, 1));
    const out = try byteRange(vm, t, ref(args, 3), int(args, 4), int(args, 5));
    const flush = int(args, 6);
    vm.heap.set(u8, self, f.set_params, 0);

    if (!d.finished) {
        const in_off = vm.heap.get(i32, self, f.off);
        const in_len = vm.heap.get(i32, self, f.len);
        const in = try byteRange(vm, t, vm.heap.getRef(self, f.buf), in_off, in_len);
        if (in.len > 0) {
            if (d.level == 0) d.storeInput(in) catch return error.OutOfMemory else d.comp.writer.writeAll(in) catch return error.OutOfMemory;
            d.adler.update(in);
            vm.heap.set(i32, self, f.off, in_off + in_len);
            vm.heap.set(i32, self, f.len, 0);
        }
        if (vm.heap.get(u8, self, f.finish) != 0) {
            if (d.level == 0) d.storeFinish() catch return error.OutOfMemory else d.comp.finish() catch return error.OutOfMemory;
            d.finished = true;
        } else if (d.level != 0 and (flush == 2 or flush == 3)) { // SYNC_FLUSH, FULL_FLUSH
            d.comp.writer.flush() catch return error.OutOfMemory;
        }
    }

    const pending = d.pending.written()[d.taken..];
    const n = @min(pending.len, out.len);
    @memcpy(out[0..n], pending[0..n]);
    d.taken += n;
    if (d.taken == d.pending.written().len) {
        d.pending.clearRetainingCapacity();
        d.taken = 0;
        if (d.finished) vm.heap.set(u8, self, f.finished, 1);
    }
    return n;
}

fn deflaterGetAdler(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return ptr(Deflate, long(args, 0)).adler.adler;
}

fn deflaterReset(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    ptr(Deflate, long(args, 0)).reset() catch return error.OutOfMemory;
    return 0;
}

fn deflaterEnd(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    ptr(Deflate, long(args, 0)).destroy();
    return 0;
}

// ------------------------------------------------------------- checksums

/// CRC-32 (zlib's polynomial). std.hash.Crc32 works a byte at a time;
/// slicing-by-8 is about 4x faster, which matters for jar scanning
/// through ZipInputStream (log4j reads the whole server jar several times).
fn crc32(prev: u32, bytes: []const u8) u32 {
    var c = ~prev;
    var p = bytes;
    while (p.len >= 8) {
        // One u64 (not two u32 halves): LLVM turns the split form into
        // slow vector shuffles.
        const v = c ^ std.mem.readInt(u64, p[0..8], .little);
        var r: u32 = 0;
        inline for (0..8) |k| r ^= crc_tables[7 - k][@as(u8, @truncate(v >> (8 * k)))];
        c = r;
        p = p[8..];
    }
    for (p) |byte| c = crc_tables[0][(c ^ byte) & 0xff] ^ (c >> 8);
    return ~c;
}

const crc_tables: [8][256]u32 = blk: {
    @setEvalBranchQuota(100_000);
    var t: [8][256]u32 = undefined;
    for (0..256) |i| {
        var c: u32 = i;
        for (0..8) |_| c = if (c & 1 != 0) 0xedb88320 ^ (c >> 1) else c >> 1;
        t[0][i] = c;
    }
    for (0..256) |i| {
        for (1..8) |k| t[k][i] = t[0][t[k - 1][i] & 0xff] ^ (t[k - 1][i] >> 8);
    }
    break :blk t;
};

test crc32 {
    var data: [1000]u8 = undefined;
    for (&data, 0..) |*b, i| b.* = @truncate(i * 31 + (i >> 3));
    for ([_]usize{ 0, 1, 7, 8, 9, 63, 1000 }) |n| {
        try std.testing.expectEqual(std.hash.Crc32.hash(data[0..n]), crc32(0, data[0..n]));
        try std.testing.expectEqual(std.hash.Crc32.hash(data[0..n]), crc32(crc32(0, data[0 .. n / 2]), data[n / 2 .. n]));
    }
}

fn crc32Update(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return crc32(args[0], &.{@truncate(args[1])});
}
fn crc32UpdateBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return crc32(args[0], try byteRange(vm, t, ref(args, 1), int(args, 2), int(args, 3)));
}
fn crc32UpdateByteBuffer(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const p: [*]const u8 = @ptrFromInt(@as(usize, @intCast(long(args, 1))));
    return crc32(args[0], p[@intCast(int(args, 3))..][0..@intCast(int(args, 4))]);
}

fn adler32Update(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return std.hash.Adler32.permute(args[0], &.{@truncate(args[1])});
}
fn adler32UpdateBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return std.hash.Adler32.permute(args[0], try byteRange(vm, t, ref(args, 1), int(args, 2), int(args, 3)));
}
fn adler32UpdateByteBuffer(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const p: [*]const u8 = @ptrFromInt(@as(usize, @intCast(long(args, 1))));
    return std.hash.Adler32.permute(args[0], p[@intCast(int(args, 3))..][0..@intCast(int(args, 4))]);
}
