//! java.io natives on Linux file descriptors (what libjava's io_util and
//! UnixFileSystem_md provide): FileInputStream, FileOutputStream,
//! RandomAccessFile and UnixFileSystem.
//!
//! These use raw Linux system calls: the streams' semantics are defined in
//! terms of the descriptor's own file position, which the Io file API
//! deliberately does not expose.
const std = @import("std");
const linux = std.os.linux;
const Vm = @import("Vm.zig");
const types = @import("types.zig");
const natives = @import("natives.zig");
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
    // java.io serialization
    .{ "java/io/ObjectStreamClass.initNative()V", natives.noop },
    .{ "java/io/ObjectStreamClass.hasStaticInitializer(Ljava/lang/Class;)Z", hasStaticInitializer },
    .{ "java/io/ObjectInputStream.bytesToFloats([BI[FII)V", bytesToFloats(u32) },
    .{ "java/io/ObjectInputStream.bytesToDoubles([BI[DII)V", bytesToFloats(u64) },
    .{ "java/io/ObjectOutputStream.floatsToBytes([FI[BII)V", floatsToBytes(u32) },
    .{ "java/io/ObjectOutputStream.doublesToBytes([DI[BII)V", floatsToBytes(u64) },
    .{ "java/io/FileDescriptor.initIDs()V", natives.noop },
    .{ "java/io/FileDescriptor.sync()V", fdSync },
    .{ "java/io/FileInputStream.initIDs()V", natives.noop },
    .{ "java/io/FileInputStream.open0(Ljava/lang/String;)V", fisOpen0 },
    .{ "java/io/FileInputStream.read0()I", read0 },
    .{ "java/io/FileInputStream.readBytes([BII)I", readBytes },
    .{ "java/io/FileInputStream.skip0(J)J", fisSkip0 },
    .{ "java/io/FileInputStream.available0()I", fisAvailable0 },
    .{ "java/io/FileInputStream.close0()V", close0 },
    .{ "java/io/FileOutputStream.initIDs()V", natives.noop },
    .{ "java/io/FileOutputStream.open0(Ljava/lang/String;Z)V", fosOpen0 },
    .{ "java/io/FileOutputStream.write(IZ)V", write0 },
    .{ "java/io/FileOutputStream.writeBytes([BIIZ)V", writeBytes },
    .{ "java/io/FileOutputStream.close0()V", close0 },
    .{ "java/io/RandomAccessFile.initIDs()V", natives.noop },
    .{ "java/io/RandomAccessFile.open0(Ljava/lang/String;I)V", rafOpen0 },
    .{ "java/io/RandomAccessFile.read0()I", read0 },
    .{ "java/io/RandomAccessFile.readBytes([BII)I", readBytes },
    .{ "java/io/RandomAccessFile.write0(I)V", write0 },
    .{ "java/io/RandomAccessFile.writeBytes([BII)V", writeBytes },
    .{ "java/io/RandomAccessFile.getFilePointer()J", rafGetFilePointer },
    .{ "java/io/RandomAccessFile.seek0(J)V", rafSeek0 },
    .{ "java/io/RandomAccessFile.length()J", rafLength },
    .{ "java/io/RandomAccessFile.setLength(J)V", rafSetLength },
    .{ "java/io/RandomAccessFile.close0()V", close0 },
    .{ "java/io/UnixFileSystem.initIDs()V", natives.noop },
    .{ "java/io/UnixFileSystem.getBooleanAttributes0(Ljava/io/File;)I", ufsGetBooleanAttributes0 },
    .{ "java/io/UnixFileSystem.checkAccess(Ljava/io/File;I)Z", ufsCheckAccess },
    .{ "java/io/UnixFileSystem.getLastModifiedTime(Ljava/io/File;)J", ufsGetLastModifiedTime },
    .{ "java/io/UnixFileSystem.getLength(Ljava/io/File;)J", ufsGetLength },
    .{ "java/io/UnixFileSystem.setPermission(Ljava/io/File;IZZ)Z", ufsSetPermission },
    .{ "java/io/UnixFileSystem.createFileExclusively(Ljava/lang/String;)Z", ufsCreateFileExclusively },
    .{ "java/io/UnixFileSystem.delete0(Ljava/io/File;)Z", ufsDelete0 },
    .{ "java/io/UnixFileSystem.list(Ljava/io/File;)[Ljava/lang/String;", ufsList },
    .{ "java/io/UnixFileSystem.createDirectory(Ljava/io/File;)Z", ufsCreateDirectory },
    .{ "java/io/UnixFileSystem.rename0(Ljava/io/File;Ljava/io/File;)Z", ufsRename0 },
    .{ "java/io/UnixFileSystem.setLastModifiedTime(Ljava/io/File;J)Z", ufsSetLastModifiedTime },
    .{ "java/io/UnixFileSystem.setReadOnly(Ljava/io/File;)Z", ufsSetReadOnly },
    .{ "java/io/UnixFileSystem.getSpace(Ljava/io/File;I)J", ufsGetSpace },
    .{ "java/io/UnixFileSystem.canonicalize0(Ljava/lang/String;)Ljava/lang/String;", ufsCanonicalize0 },
    .{ "java/lang/ProcessEnvironment.environ()[[B", processEnviron },
    .{ "sun/misc/Perf.createLong(Ljava/lang/String;IIJ)Ljava/nio/ByteBuffer;", perfCreateLong },
    .{ "java/util/TimeZone.getSystemTimeZoneID(Ljava/lang/String;)Ljava/lang/String;", timeZoneGetSystemTimeZoneID },
    .{ "java/util/TimeZone.getSystemGMTOffsetID()Ljava/lang/String;", timeZoneGetSystemGMTOffsetID },
};

// ------------------------------------------------------------- descriptors

/// Offsets of `fd` in FileInputStream / FileOutputStream /
/// RandomAccessFile (all named "fd") and FileDescriptor.fd.
const Offsets = struct { stream_fd: [3]u32, fd: u32 };
var offsets: ?Offsets = null;

fn getOffsets(vm: *Vm) Error!Offsets {
    if (offsets) |o| return o;
    const o: Offsets = .{
        .stream_fd = .{
            try vm.fieldOffset("java/io/FileInputStream", "fd", "Ljava/io/FileDescriptor;"),
            try vm.fieldOffset("java/io/FileOutputStream", "fd", "Ljava/io/FileDescriptor;"),
            try vm.fieldOffset("java/io/RandomAccessFile", "fd", "Ljava/io/FileDescriptor;"),
        },
        .fd = try vm.fieldOffset("java/io/FileDescriptor", "fd", "I"),
    };
    offsets = o;
    return o;
}

/// The FileDescriptor object of a stream (`this`).
fn fdObject(vm: *Vm, stream: Ref) Error!Ref {
    const o = try getOffsets(vm);
    const names = [3][]const u8{ "java/io/FileInputStream", "java/io/FileOutputStream", "java/io/RandomAccessFile" };
    const cid = vm.heap.classOf(stream);
    for (names, o.stream_fd) |name, off| {
        const base = vm.findLoaded(0, try vm.intern(name)) orelse continue;
        if (vm.isSubclassOf(cid, base)) return vm.heap.getRef(stream, off);
    }
    return error.InternalError;
}

fn streamFd(vm: *Vm, t: *Thread, stream: Ref) Error!i32 {
    const obj = try fdObject(vm, stream);
    const fd = if (obj == .null) -1 else vm.heap.get(i32, obj, (try getOffsets(vm)).fd);
    if (fd < 0) return vm.throw(t, "java/io/IOException", "Stream Closed");
    return fd;
}

fn setStreamFd(vm: *Vm, stream: Ref, fd: i32) Error!void {
    const obj = try fdObject(vm, stream);
    if (obj != .null) vm.heap.set(i32, obj, (try getOffsets(vm)).fd, fd);
}

fn errnoOf(rc: usize) linux.E {
    return linux.errno(rc);
}

fn ioError(vm: *Vm, t: *Thread, e: linux.E) Error {
    return vm.throwFmt(t, "java/io/IOException", "{s}", .{describe(e)});
}

pub fn describe(e: linux.E) []const u8 {
    return switch (e) {
        .NOENT => "No such file or directory",
        .ACCES, .PERM => "Permission denied",
        .ISDIR => "Is a directory",
        .NOTDIR => "Not a directory",
        .EXIST => "File exists",
        .NOSPC => "No space left on device",
        .ROFS => "Read-only file system",
        .BADF => "Bad file descriptor",
        .IO => "Input/output error",
        .MFILE, .NFILE => "Too many open files",
        .NAMETOOLONG => "File name too long",
        else => @tagName(e),
    };
}

fn pathZ(vm: *Vm, s: Ref) Error![:0]u8 {
    const path = try vm.stringToUtf8(vm.gpa, s, false);
    defer vm.gpa.free(path);
    return vm.gpa.dupeSentinel(u8, path, 0);
}

fn filePathZ(vm: *Vm, file: Ref) Error![:0]u8 {
    if (file == .null) return error.InternalError;
    return pathZ(vm, vm.heap.getRef(file, try vm.fieldOffset("java/io/File", "path", "Ljava/lang/String;")));
}

/// open(2) for FileInputStream/FileOutputStream/RandomAccessFile, with
/// HotSpot's FileNotFoundException messages. Directories are refused.
fn openFor(vm: *Vm, t: *Thread, stream: Ref, path_str: Ref, flags: linux.O) Error!void {
    const path = try pathZ(vm, path_str);
    defer vm.gpa.free(path);
    var f = flags;
    f.CLOEXEC = true;
    const rc = while (true) {
        const rc = linux.open(path, f, 0o666);
        if (errnoOf(rc) != .INTR) break rc;
    };
    switch (errnoOf(rc)) {
        .SUCCESS => {},
        else => |e| return vm.throwFmt(t, "java/io/FileNotFoundException", "{s} ({s})", .{ path, describe(e) }),
    }
    const fd: i32 = @intCast(rc);
    var st: linux.Statx = undefined;
    if (errnoOf(linux.statx(fd, "", linux.AT.EMPTY_PATH, .{ .TYPE = true }, &st)) == .SUCCESS and
        st.mode & linux.S.IFMT == linux.S.IFDIR)
    {
        _ = linux.close(fd);
        return vm.throwFmt(t, "java/io/FileNotFoundException", "{s} (Is a directory)", .{path});
    }
    try setStreamFd(vm, stream, fd);
}

fn fisOpen0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    try openFor(vm, t, ref(args, 0), ref(args, 1), .{ .ACCMODE = .RDONLY });
    return 0;
}

fn fosOpen0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const append = args[2] != 0;
    try openFor(vm, t, ref(args, 0), ref(args, 1), .{ .ACCMODE = .WRONLY, .CREAT = true, .APPEND = append, .TRUNC = !append });
    return 0;
}

fn rafOpen0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const mode = args[2];
    const rw = mode & 2 != 0;
    try openFor(vm, t, ref(args, 0), ref(args, 1), .{
        .ACCMODE = if (rw) .RDWR else .RDONLY,
        .CREAT = rw,
        .SYNC = mode & 4 != 0,
        .DSYNC = mode & 8 != 0,
    });
    return 0;
}

fn close0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const obj = try fdObject(vm, ref(args, 0));
    if (obj == .null) return 0;
    const off = (try getOffsets(vm)).fd;
    const fd = vm.heap.get(i32, obj, off);
    if (fd == -1) return 0;
    vm.heap.set(i32, obj, off, -1);
    // Like the JDK, closing System.in/out/err redirects them to /dev/null
    // instead of freeing the descriptor number.
    if (fd > 2) _ = linux.close(fd);
    return 0;
}

fn fdSync(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const fd = vm.heap.get(i32, ref(args, 0), (try getOffsets(vm)).fd);
    if (fd >= 0) _ = linux.fsync(fd);
    return 0;
}

// ------------------------------------------------------------- read / write

/// Up to this much is read or written per native call through a C buffer,
/// so the Java array is not touched while a system call blocks.
const chunk_len = 64 * 1024;

fn readBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const arr = ref(args, 1);
    if (arr == .null) return vm.throwNpe(t);
    const off = int(args, 2);
    const len = int(args, 3);
    const n_arr = vm.heap.arrayLength(arr);
    if (off < 0 or len < 0 or @as(i64, off) + len > n_arr) return vm.throw(t, "java/lang/IndexOutOfBoundsException", null);
    if (len == 0) return 0;
    const fd = try streamFd(vm, t, ref(args, 0));
    var buf: [chunk_len]u8 = undefined;
    const want: usize = @min(buf.len, @as(usize, @intCast(len)));
    // stdin, pipes and sockets can block: read outside the VM.
    vm.enterBlocking(t);
    const rc = while (true) {
        const rc = linux.read(fd, &buf, want);
        if (errnoOf(rc) != .INTR) break rc;
    };
    vm.leaveBlocking(t);
    if (errnoOf(rc) != .SUCCESS) return ioError(vm, t, errnoOf(rc));
    if (rc == 0) return retInt(-1);
    @memcpy(vm.heap.arrayData(u8, ref(args, 1))[@intCast(off)..][0..rc], buf[0..rc]);
    return rc;
}

fn read0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try streamFd(vm, t, ref(args, 0));
    var b: [1]u8 = undefined;
    // stdin, pipes and sockets can block: read outside the VM.
    vm.enterBlocking(t);
    const rc = while (true) {
        const rc = linux.read(fd, &b, 1);
        if (errnoOf(rc) != .INTR) break rc;
    };
    vm.leaveBlocking(t);
    if (errnoOf(rc) != .SUCCESS) return ioError(vm, t, errnoOf(rc));
    if (rc == 0) return retInt(-1);
    return b[0];
}

fn writeAll(vm: *Vm, t: *Thread, fd: i32, bytes: []const u8) Error!void {
    var done: usize = 0;
    while (done < bytes.len) {
        const rc = linux.write(fd, bytes[done..].ptr, bytes.len - done);
        switch (errnoOf(rc)) {
            .SUCCESS => done += rc,
            .INTR => {},
            else => |e| return ioError(vm, t, e),
        }
    }
}

fn writeBytes(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const arr = ref(args, 1);
    if (arr == .null) return vm.throwNpe(t);
    const off = int(args, 2);
    const len = int(args, 3);
    if (off < 0 or len < 0 or @as(i64, off) + len > vm.heap.arrayLength(arr)) return vm.throw(t, "java/lang/IndexOutOfBoundsException", null);
    const fd = try streamFd(vm, t, ref(args, 0));
    // A write that does not block for long: the heap does not move during
    // a native that does not allocate, so write straight from the array.
    const data = vm.heap.arrayData(u8, arr);
    const p: [*]const u8 = @ptrCast(data.ptr);
    try writeAll(vm, t, fd, p[@intCast(off)..][0..@intCast(len)]);
    return 0;
}

fn write0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try streamFd(vm, t, ref(args, 0));
    try writeAll(vm, t, fd, &.{@truncate(args[1])});
    return 0;
}

fn seek(vm: *Vm, t: *Thread, fd: i32, offset: i64, whence: u32) Error!i64 {
    const rc = linux.lseek(fd, offset, whence);
    if (errnoOf(rc) != .SUCCESS) return ioError(vm, t, errnoOf(rc));
    return @bitCast(rc);
}

fn fileSize(vm: *Vm, t: *Thread, fd: i32) Error!i64 {
    var st: linux.Statx = undefined;
    const rc = linux.statx(fd, "", linux.AT.EMPTY_PATH, .{ .SIZE = true, .TYPE = true }, &st);
    if (errnoOf(rc) != .SUCCESS) return ioError(vm, t, errnoOf(rc));
    return @intCast(st.size);
}

fn fisSkip0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try streamFd(vm, t, ref(args, 0));
    const n: i64 = @bitCast(long(args, 1));
    const cur = try seek(vm, t, fd, 0, linux.SEEK.CUR);
    const end = try seek(vm, t, fd, n, linux.SEEK.CUR);
    return @bitCast(end - cur);
}

fn fisAvailable0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try streamFd(vm, t, ref(args, 0));
    var st: linux.Statx = undefined;
    if (errnoOf(linux.statx(fd, "", linux.AT.EMPTY_PATH, .{ .SIZE = true, .TYPE = true }, &st)) == .SUCCESS and
        st.mode & linux.S.IFMT == linux.S.IFREG)
    {
        const pos = try seek(vm, t, fd, 0, linux.SEEK.CUR);
        const left = @as(i64, @intCast(st.size)) - pos;
        return retInt(@intCast(std.math.clamp(left, 0, std.math.maxInt(i32))));
    }
    var n: c_int = 0;
    if (errnoOf(linux.ioctl(fd, linux.T.FIONREAD, @intFromPtr(&n))) == .SUCCESS) return retInt(n);
    return 0;
}

fn rafGetFilePointer(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return @bitCast(try seek(vm, t, try streamFd(vm, t, ref(args, 0)), 0, linux.SEEK.CUR));
}

fn rafSeek0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try seek(vm, t, try streamFd(vm, t, ref(args, 0)), @bitCast(long(args, 1)), linux.SEEK.SET);
    return 0;
}

fn rafLength(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return @bitCast(try fileSize(vm, t, try streamFd(vm, t, ref(args, 0))));
}

fn rafSetLength(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try streamFd(vm, t, ref(args, 0));
    const len: i64 = @bitCast(long(args, 1));
    const pos = try seek(vm, t, fd, 0, linux.SEEK.CUR);
    const rc = linux.ftruncate(fd, len);
    if (errnoOf(rc) != .SUCCESS) return ioError(vm, t, errnoOf(rc));
    if (pos > len) _ = try seek(vm, t, fd, len, linux.SEEK.SET);
    return 0;
}

// ------------------------------------------------------------- UnixFileSystem

fn statPath(path: [:0]const u8, mask: linux.STATX) ?linux.Statx {
    var st: linux.Statx = undefined;
    if (errnoOf(linux.statx(linux.AT.FDCWD, path, 0, mask, &st)) != .SUCCESS) return null;
    return st;
}

fn ufsGetBooleanAttributes0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    const st = statPath(path, .{ .TYPE = true }) orelse return 0;
    const fmt = st.mode & linux.S.IFMT;
    var r: u32 = 0x01; // BA_EXISTS
    if (fmt == linux.S.IFREG) r |= 0x02; // BA_REGULAR
    if (fmt == linux.S.IFDIR) r |= 0x04; // BA_DIRECTORY
    return r; // BA_HIDDEN is decided in Java from the name
}

fn ufsCheckAccess(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    // ACCESS_READ = 4, ACCESS_WRITE = 2, ACCESS_EXECUTE = 1: as access(2).
    return @intFromBool(errnoOf(linux.faccessat(linux.AT.FDCWD, path, args[2] & 7, 0)) == .SUCCESS);
}

fn ufsGetLastModifiedTime(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    const st = statPath(path, .{ .MTIME = true }) orelse return 0;
    const ms = st.mtime.sec * 1000 + @divFloor(st.mtime.nsec, 1_000_000);
    return @bitCast(ms);
}

fn ufsGetLength(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    const st = statPath(path, .{ .SIZE = true }) orelse return 0;
    return st.size;
}

fn chmodBits(path: [:0]const u8, bits: u32, enable: bool) bool {
    const st = statPath(path, .{ .MODE = true }) orelse return false;
    const old: u32 = st.mode & 0o7777;
    const new = if (enable) old | bits else old & ~bits;
    return errnoOf(linux.fchmodat(linux.AT.FDCWD, path, new)) == .SUCCESS;
}

fn ufsSetPermission(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    const access = args[2];
    const enable = args[3] != 0;
    const owner_only = args[4] != 0;
    // ACCESS_READ = 4 -> 0o444, ACCESS_WRITE = 2 -> 0o222, ACCESS_EXECUTE = 1 -> 0o111
    const per_class: u32 = switch (access) {
        4 => 4,
        2 => 2,
        1 => 1,
        else => return 0,
    };
    const bits = if (owner_only) per_class << 6 else per_class * 0o111;
    return @intFromBool(chmodBits(path, bits, enable));
}

fn ufsSetReadOnly(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    return @intFromBool(chmodBits(path, 0o222, false));
}

fn ufsCreateFileExclusively(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const path = try pathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    const rc = linux.open(path, .{ .ACCMODE = .RDWR, .CREAT = true, .EXCL = true, .CLOEXEC = true }, 0o666);
    switch (errnoOf(rc)) {
        .SUCCESS => {
            _ = linux.close(@intCast(rc));
            return 1;
        },
        .EXIST => return 0,
        else => |e| return ioError(vm, t, e),
    }
}

fn ufsDelete0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    if (errnoOf(linux.unlinkat(linux.AT.FDCWD, path, 0)) == .SUCCESS) return 1;
    return @intFromBool(errnoOf(linux.unlinkat(linux.AT.FDCWD, path, linux.AT.REMOVEDIR)) == .SUCCESS);
}

fn ufsCreateDirectory(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    return @intFromBool(errnoOf(linux.mkdirat(linux.AT.FDCWD, path, 0o777)) == .SUCCESS);
}

fn ufsRename0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const from = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(from);
    const to = try filePathZ(vm, ref(args, 2));
    defer vm.gpa.free(to);
    return @intFromBool(errnoOf(linux.renameat(linux.AT.FDCWD, from, linux.AT.FDCWD, to)) == .SUCCESS);
}

fn ufsSetLastModifiedTime(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    const ms: i64 = @bitCast(long(args, 2));
    const ts: linux.timespec = .{ .sec = @divFloor(ms, 1000), .nsec = @mod(ms, 1000) * 1_000_000 };
    // Keep the access time (UTIME_OMIT), set the modification time.
    const times = [2]linux.timespec{ linux.UTIME.OMIT, ts };
    return @intFromBool(errnoOf(linux.utimensat(linux.AT.FDCWD, path, &times, 0)) == .SUCCESS);
}

fn ufsGetSpace(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    // struct statfs: f_type, f_bsize, f_blocks, f_bfree, f_bavail, ...
    var buf: [16]u64 = undefined;
    if (errnoOf(linux.syscall2(.statfs, @intFromPtr(path.ptr), @intFromPtr(&buf))) != .SUCCESS) return 0;
    const bsize = buf[1];
    return switch (args[2]) {
        0 => buf[2] * bsize, // SPACE_TOTAL
        1 => buf[3] * bsize, // SPACE_FREE
        else => buf[4] * bsize, // SPACE_USABLE
    };
}

fn ufsList(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const path = try filePathZ(vm, ref(args, 1));
    defer vm.gpa.free(path);
    var dir = std.Io.Dir.cwd().openDir(vm.io, path, .{ .iterate = true }) catch return 0;
    defer dir.close(vm.io);
    var names: std.ArrayList([]u8) = .empty;
    defer {
        for (names.items) |n| vm.gpa.free(n);
        names.deinit(vm.gpa);
    }
    var it = dir.iterate();
    while (it.next(vm.io) catch return 0) |e| {
        try names.append(vm.gpa, try vm.gpa.dupe(u8, e.name));
    }
    const ac = vm.loadClassByName("[Ljava/lang/String;") catch return error.InternalError;
    const h = try vm.pushHandle(try vm.newArray(t, ac, @intCast(names.items.len)));
    defer vm.popHandles(h);
    for (names.items, 0..) |n, i| {
        const s = try vm.newString(t, n);
        vm.heap.arrayData(u32, vm.handle(h))[i] = s.raw();
    }
    return retRef(vm.handle(h));
}

/// Like the JDK: resolve the longest existing prefix with realpath and
/// append the rest; "." and ".." in the rest are collapsed in Java.
fn ufsCanonicalize0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const path = try vm.stringToUtf8(vm.gpa, ref(args, 1), false);
    defer vm.gpa.free(path);
    var end = path.len;
    while (true) {
        const prefix = if (end == 0) "/" else path[0..end];
        if (std.Io.Dir.cwd().realPathFileAlloc(vm.io, prefix, vm.gpa)) |real| {
            defer vm.gpa.free(real);
            const rest = path[end..];
            const joined = try std.mem.concat(vm.gpa, u8, &.{ real, if (rest.len > 0 and real.len > 1 and rest[0] != '/') "/" else "", if (real.len == 1 and rest.len > 0 and rest[0] == '/') rest[1..] else rest });
            defer vm.gpa.free(joined);
            return retRef(try vm.newString(t, joined));
        } else |_| {}
        if (end == 0) return args[1];
        end = std.mem.findScalarLast(u8, path[0..end], '/') orelse 0;
    }
}

// ------------------------------------------------------------- environment

/// The process environment, "NAME=value\0..." from /proc/self/environ
/// (the same in the executable and in libjvm.so).
var environ_data: ?[]const u8 = null;

fn environ(vm: *Vm) []const u8 {
    if (environ_data) |d| return d;
    const d = std.Io.Dir.cwd().readFileAlloc(vm.io, "/proc/self/environ", std.heap.smp_allocator, .limited(16 << 20)) catch "";
    environ_data = d;
    return d;
}

pub fn getenv(vm: *Vm, name: []const u8) ?[]const u8 {
    var it = std.mem.splitScalar(u8, environ(vm), 0);
    while (it.next()) |kv| {
        if (kv.len > name.len and kv[name.len] == '=' and std.mem.eql(u8, kv[0..name.len], name)) return kv[name.len + 1 ..];
    }
    return null;
}

/// byte[][] of alternating names and values.
fn processEnviron(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    var count: i32 = 0;
    var it = std.mem.splitScalar(u8, environ(vm), 0);
    while (it.next()) |kv| {
        if (std.mem.findScalar(u8, kv, '=')) |eq| if (eq > 0) {
            count += 2;
        };
    }
    const ac = vm.loadClassByName("[[B") catch return error.InternalError;
    const h = try vm.pushHandle(try vm.newArray(t, ac, count));
    defer vm.popHandles(h);
    var i: usize = 0;
    it.reset();
    while (it.next()) |kv| {
        const eq = std.mem.findScalar(u8, kv, '=') orelse continue;
        if (eq == 0) continue;
        for ([2][]const u8{ kv[0..eq], kv[eq + 1 ..] }) |part| {
            const arr = try vm.newPrimitiveArray(t, .byte, @intCast(part.len));
            @memcpy(vm.heap.arrayData(u8, arr), part);
            vm.heap.arrayData(u32, vm.handle(h))[i] = arr.raw();
            i += 1;
        }
    }
    return retRef(vm.handle(h));
}

/// Like the JDK on Linux: $TZ, else the zoneinfo name /etc/localtime
/// links to, else /etc/timezone, else UTC.
fn timeZoneGetSystemTimeZoneID(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    var buf: [256]u8 = undefined;
    const id: []const u8 = blk: {
        if (getenv(vm, "TZ")) |tz| if (tz.len > 0) break :blk if (tz[0] == ':') tz[1..] else tz;
        const n = linux.readlink("/etc/localtime", &buf, buf.len);
        if (errnoOf(n) == .SUCCESS) {
            const target = buf[0..n];
            if (std.mem.find(u8, target, "zoneinfo/")) |i| break :blk target[i + "zoneinfo/".len ..];
        }
        if (std.Io.Dir.cwd().readFile(vm.io, "/etc/timezone", &buf)) |text| {
            const trimmed = std.mem.trim(u8, text, " \t\r\n");
            if (trimmed.len > 0) break :blk trimmed;
        } else |_| {}
        break :blk "UTC";
    };
    return retRef(try vm.newString(t, id));
}

fn timeZoneGetSystemGMTOffsetID(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return retRef(try vm.newString(t, "GMT"));
}

/// Performance counters are kept in plain 8-byte heap buffers: nothing
/// outside the process reads them.
fn perfCreateLong(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const bb = try vm.callStatic(t, "java/nio/ByteBuffer", "allocate", "(I)Ljava/nio/ByteBuffer;", &.{.{ .int = 8 }});
    const h = try vm.pushHandle(.from(@truncate(bb)));
    defer vm.popHandles(h);
    _ = try vm.callVirtual(t, vm.handle(h), "putLong", "(IJ)Ljava/nio/ByteBuffer;", &.{ .{ .ref = vm.handle(h) }, .{ .int = 0 }, .{ .long = @bitCast(long(args, 4)) } });
    return retRef(vm.handle(h));
}

// ------------------------------------------------------------- serialization

fn hasStaticInitializer(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    if (ref(args, 0) == .null) return vm.throwNpe(t);
    const cid = vm.classFromMirror(ref(args, 0));
    return @intFromBool(vm.findDeclaredMethod(cid, vm.names.clinit, try vm.intern("()V")) != null);
}

/// Check that [pos, pos+n) lies within an array of length `len`.
fn inBounds(pos: i32, n: i32, len: u32) bool {
    return pos >= 0 and n >= 0 and @as(i64, pos) + n <= len;
}

/// bytesToFloats/bytesToDoubles(byte[] src, int srcpos, T[] dst, int dstpos, int n):
/// big-endian IEEE bits (`Bits` is u32 for float, u64 for double).
fn bytesToFloats(comptime Bits: type) Vm.NativeFn {
    return struct {
        fn f(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
            const src = ref(args, 0);
            const dst = ref(args, 2);
            if (src == .null or dst == .null) return vm.throwNpe(t);
            const sp = natives.int(args, 1);
            const dp = natives.int(args, 3);
            const n = natives.int(args, 4);
            const size = @sizeOf(Bits);
            if (!inBounds(dp, n, vm.heap.arrayLength(dst)) or sp < 0 or @as(i64, sp) + @as(i64, n) * size > vm.heap.arrayLength(src))
                return vm.throw(t, "java/lang/ArrayIndexOutOfBoundsException", null);
            const in = vm.heap.arrayData(u8, src)[@intCast(sp)..];
            const out = vm.heap.arrayData(Bits, dst)[@intCast(dp)..];
            for (0..@intCast(n)) |i| out[i] = std.mem.readInt(Bits, in[i * size ..][0..size], .big);
            return 0;
        }
    }.f;
}

/// floatsToBytes/doublesToBytes(T[] src, int srcpos, byte[] dst, int dstpos, int n),
/// NaNs canonicalized as by floatToIntBits/doubleToLongBits.
fn floatsToBytes(comptime Bits: type) Vm.NativeFn {
    return struct {
        fn f(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
            const src = ref(args, 0);
            const dst = ref(args, 2);
            if (src == .null or dst == .null) return vm.throwNpe(t);
            const sp = natives.int(args, 1);
            const dp = natives.int(args, 3);
            const n = natives.int(args, 4);
            const size = @sizeOf(Bits);
            if (!inBounds(sp, n, vm.heap.arrayLength(src)) or dp < 0 or @as(i64, dp) + @as(i64, n) * size > vm.heap.arrayLength(dst))
                return vm.throw(t, "java/lang/ArrayIndexOutOfBoundsException", null);
            const F = if (Bits == u32) f32 else f64;
            const nan: Bits = if (Bits == u32) 0x7fc00000 else 0x7ff8000000000000;
            const in = vm.heap.arrayData(Bits, src)[@intCast(sp)..];
            const out = vm.heap.arrayData(u8, dst)[@intCast(dp)..];
            for (0..@intCast(n)) |i| {
                const v = in[i];
                const bits = if (std.math.isNan(@as(F, @bitCast(v)))) nan else v;
                std.mem.writeInt(Bits, out[i * size ..][0..size], bits, .big);
            }
            return 0;
        }
    }.f;
}
