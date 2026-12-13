//! sun.nio.fs natives (libnio's UnixNativeDispatcher on Linux), the base of
//! java.nio.file. Paths arrive as addresses of NUL-terminated native
//! buffers; failures throw sun.nio.fs.UnixException(errno).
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

const D = "sun/nio/fs/UnixNativeDispatcher.";
pub const entries = [_]Entry{
    .{ D ++ "init()I", natives.returnZero }, // no openat/futimes/birthtime
    .{ D ++ "getcwd()[B", getcwd },
    .{ D ++ "dup(I)I", dup },
    .{ D ++ "open0(JII)I", open0 },
    .{ D ++ "close(I)V", close },
    .{ D ++ "link0(JJ)V", link0 },
    .{ D ++ "unlink0(J)V", unlink0 },
    .{ D ++ "rename0(JJ)V", rename0 },
    .{ D ++ "mkdir0(JI)V", mkdir0 },
    .{ D ++ "rmdir0(J)V", rmdir0 },
    .{ D ++ "readlink0(J)[B", readlink0 },
    .{ D ++ "realpath0(J)[B", realpath0 },
    .{ D ++ "symlink0(JJ)V", symlink0 },
    .{ D ++ "stat0(JLsun/nio/fs/UnixFileAttributes;)V", stat0 },
    .{ D ++ "lstat0(JLsun/nio/fs/UnixFileAttributes;)V", lstat0 },
    .{ D ++ "fstat(ILsun/nio/fs/UnixFileAttributes;)V", fstat },
    .{ D ++ "chmod0(JI)V", chmod0 },
    .{ D ++ "fchmod(II)V", fchmod },
    .{ D ++ "chown0(JII)V", chown0 },
    .{ D ++ "lchown0(JII)V", lchown0 },
    .{ D ++ "fchown(III)V", fchown },
    .{ D ++ "utimes0(JJJ)V", utimes0 },
    .{ D ++ "opendir0(J)J", opendir0 },
    .{ D ++ "fdopendir(I)J", fdopendir },
    .{ D ++ "closedir(J)V", closedir },
    .{ D ++ "readdir(J)[B", readdir },
    .{ D ++ "read(IJI)I", read },
    .{ D ++ "write(IJI)I", write },
    .{ D ++ "access0(JI)V", access0 },
    .{ D ++ "getpwuid(I)[B", getpwuid },
    .{ D ++ "getgrgid(I)[B", getpwuid },
    .{ D ++ "getpwnam0(J)I", getpwnam0 },
    .{ D ++ "getgrnam0(J)I", getpwnam0 },
    .{ D ++ "statvfs0(JLsun/nio/fs/UnixFileStoreAttributes;)V", statvfs0 },
    .{ D ++ "pathconf0(JI)J", pathconf0 },
    .{ D ++ "fpathconf(II)J", fpathconf },
    .{ D ++ "strerror(I)[B", strerror },
    .{ "sun/nio/fs/UnixCopyFile.transfer(IIJ)V", copyTransfer },
    .{ L ++ "init()V", natives.noop },
    .{ L ++ "fgetxattr0(IJJI)I", fgetxattr0 },
    .{ L ++ "fsetxattr0(IJJI)V", fsetxattr0 },
    .{ L ++ "fremovexattr0(IJ)V", fremovexattr0 },
    .{ L ++ "flistxattr(IJI)I", flistxattr },
};

const L = "sun/nio/fs/LinuxNativeDispatcher.";

var no_buffer: u8 = 0;

/// A buffer address; 0 (allowed by the kernel when the size is 0, to query
/// the size needed) maps to a dummy pointer.
fn ptr(args: []const u32, i: usize) [*]u8 {
    const a: usize = @intCast(long(args, i));
    return if (a == 0) @ptrCast(&no_buffer) else @ptrFromInt(a);
}

// Extended attributes (user-defined file attribute views, Files.copy with
// COPY_ATTRIBUTES): (fd, name address, value address, length).
fn fgetxattr0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return try sys(vm, t, linux.fgetxattr(int(args, 0), cpath(args, 1), ptr(args, 3), args[5]));
}
fn fsetxattr0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.fsetxattr(int(args, 0), cpath(args, 1), ptr(args, 3), args[5], 0));
    return 0;
}
fn fremovexattr0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.fremovexattr(int(args, 0), cpath(args, 1)));
    return 0;
}
fn flistxattr(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return try sys(vm, t, linux.flistxattr(int(args, 0), ptr(args, 1), args[3]));
}

/// UnixCopyFile.transfer(dst, src, cancelAddress): copy src to its end.
/// A nonzero int at cancelAddress (when given) aborts with ECANCELED.
fn copyTransfer(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const dst = int(args, 0);
    const src = int(args, 1);
    const cancel_addr: usize = @intCast(long(args, 2));
    const cancel: ?*const volatile i32 = if (cancel_addr == 0) null else @ptrFromInt(cancel_addr);
    var buf: [64 * 1024]u8 = undefined;
    while (true) {
        if (cancel) |c| if (c.* != 0) return throwUnix(vm, t, .CANCELED);
        const rc = linux.read(src, &buf, buf.len);
        if (linux.errno(rc) == .INTR) continue;
        const n = try sys(vm, t, rc);
        if (n == 0) return 0;
        var done: usize = 0;
        while (done < n) {
            const w = linux.write(dst, buf[done..n].ptr, n - done);
            if (linux.errno(w) == .INTR) continue;
            done += try sys(vm, t, w);
        }
    }
}

fn cpath(args: []const u32, i: usize) [*:0]const u8 {
    return @ptrFromInt(@as(usize, @intCast(long(args, i))));
}

fn throwUnix(vm: *Vm, t: *Thread, e: linux.E) Error {
    const cid = try vm.loadOrThrow(t, try vm.intern("sun/nio/fs/UnixException"));
    try vm.initClass(t, cid);
    const h = try vm.pushHandle(try vm.newObject(t, cid));
    defer vm.popHandles(h);
    const ctor = vm.findDeclaredMethod(cid, vm.names.init, try vm.intern("(I)V")) orelse return error.InternalError;
    _ = try vm.call(t, ctor, &.{ .{ .ref = vm.handle(h) }, .{ .int = @backingInt(e) } });
    t.exception = vm.handle(h);
    return error.JavaThrow;
}

/// Run a syscall, retrying on EINTR; throw UnixException on failure.
fn sys(vm: *Vm, t: *Thread, rc_in: usize) Error!usize {
    const e = linux.errno(rc_in);
    if (e == .SUCCESS) return rc_in;
    return throwUnix(vm, t, e);
}

fn byteArray(vm: *Vm, t: *Thread, bytes: []const u8) Error!u64 {
    const arr = try vm.newPrimitiveArray(t, .byte, @intCast(bytes.len));
    @memcpy(vm.heap.arrayData(u8, arr), bytes);
    return retRef(arr);
}

fn getcwd(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    var buf: [4096]u8 = undefined;
    const rc = try sys(vm, t, linux.getcwd(&buf, buf.len));
    _ = rc;
    return byteArray(vm, t, std.mem.sliceTo(&buf, 0));
}

fn dup(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return try sys(vm, t, linux.dup(int(args, 0)));
}

fn open0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const flags: linux.O = @bitCast(@as(u32, args[2]));
    while (true) {
        const rc = linux.open(cpath(args, 0), flags, @intCast(args[3]));
        if (linux.errno(rc) == .INTR) continue;
        return try sys(vm, t, rc);
    }
}

fn close(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    _ = linux.close(int(args, 0));
    return 0;
}

fn link0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.linkat(linux.AT.FDCWD, cpath(args, 0), linux.AT.FDCWD, cpath(args, 2), 0));
    return 0;
}

fn unlink0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.unlinkat(linux.AT.FDCWD, cpath(args, 0), 0));
    return 0;
}

fn rename0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.renameat(linux.AT.FDCWD, cpath(args, 0), linux.AT.FDCWD, cpath(args, 2)));
    return 0;
}

fn mkdir0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.mkdirat(linux.AT.FDCWD, cpath(args, 0), args[2]));
    return 0;
}

fn rmdir0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.unlinkat(linux.AT.FDCWD, cpath(args, 0), linux.AT.REMOVEDIR));
    return 0;
}

fn readlink0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var buf: [4096]u8 = undefined;
    const n = try sys(vm, t, linux.readlink(cpath(args, 0), &buf, buf.len));
    return byteArray(vm, t, buf[0..n]);
}

fn realpath0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const path = std.mem.span(cpath(args, 0));
    const real = std.Io.Dir.cwd().realPathFileAlloc(vm.io, path, vm.gpa) catch |err| {
        return throwUnix(vm, t, switch (err) {
            error.FileNotFound => .NOENT,
            error.AccessDenied => .ACCES,
            error.NotDir => .NOTDIR,
            error.NameTooLong => .NAMETOOLONG,
            else => .IO,
        });
    };
    defer vm.gpa.free(real);
    return byteArray(vm, t, real);
}

fn symlink0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.symlinkat(cpath(args, 0), linux.AT.FDCWD, cpath(args, 2)));
    return 0;
}

// ------------------------------------------------------------- attributes

const all_stat: linux.STATX = .{
    .TYPE = true,
    .MODE = true,
    .NLINK = true,
    .UID = true,
    .GID = true,
    .ATIME = true,
    .MTIME = true,
    .CTIME = true,
    .INO = true,
    .SIZE = true,
    .BTIME = true,
};

/// Copy a statx result into a UnixFileAttributes object.
fn fillAttrs(vm: *Vm, attrs: Ref, st: *const linux.Statx) Error!void {
    const c = "sun/nio/fs/UnixFileAttributes";
    const h = &vm.heap;
    h.set(i32, attrs, try vm.fieldOffset(c, "st_mode", "I"), st.mode);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_ino", "J"), @bitCast(st.ino));
    h.set(i64, attrs, try vm.fieldOffset(c, "st_dev", "J"), (@as(i64, st.dev_major) << 8) | st.dev_minor);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_rdev", "J"), (@as(i64, st.rdev_major) << 8) | st.rdev_minor);
    h.set(i32, attrs, try vm.fieldOffset(c, "st_nlink", "I"), @bitCast(st.nlink));
    h.set(i32, attrs, try vm.fieldOffset(c, "st_uid", "I"), @bitCast(st.uid));
    h.set(i32, attrs, try vm.fieldOffset(c, "st_gid", "I"), @bitCast(st.gid));
    h.set(i64, attrs, try vm.fieldOffset(c, "st_size", "J"), @bitCast(st.size));
    h.set(i64, attrs, try vm.fieldOffset(c, "st_atime_sec", "J"), st.atime.sec);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_atime_nsec", "J"), st.atime.nsec);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_mtime_sec", "J"), st.mtime.sec);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_mtime_nsec", "J"), st.mtime.nsec);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_ctime_sec", "J"), st.ctime.sec);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_ctime_nsec", "J"), st.ctime.nsec);
    h.set(i64, attrs, try vm.fieldOffset(c, "st_birthtime_sec", "J"), st.btime.sec);
}

fn statWith(vm: *Vm, t: *Thread, args: []u32, flags: u32) Error!u64 {
    var st: linux.Statx = undefined;
    _ = try sys(vm, t, linux.statx(linux.AT.FDCWD, cpath(args, 0), flags, all_stat, &st));
    try fillAttrs(vm, ref(args, 2), &st);
    return 0;
}

fn stat0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return statWith(vm, t, args, 0);
}

fn lstat0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return statWith(vm, t, args, linux.AT.SYMLINK_NOFOLLOW);
}

fn fstat(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var st: linux.Statx = undefined;
    _ = try sys(vm, t, linux.statx(int(args, 0), "", linux.AT.EMPTY_PATH, all_stat, &st));
    try fillAttrs(vm, ref(args, 1), &st);
    return 0;
}

fn chmod0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.fchmodat(linux.AT.FDCWD, cpath(args, 0), args[2]));
    return 0;
}

fn fchmod(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.fchmod(int(args, 0), args[1]));
    return 0;
}

fn chown0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.fchownat(linux.AT.FDCWD, cpath(args, 0), args[2], args[3], 0));
    return 0;
}

fn lchown0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.fchownat(linux.AT.FDCWD, cpath(args, 0), args[2], args[3], linux.AT.SYMLINK_NOFOLLOW));
    return 0;
}

fn fchown(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.fchown(int(args, 0), args[1], args[2]));
    return 0;
}

/// utimes0(path, atime µs, mtime µs)
fn utimes0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const at: i64 = @bitCast(long(args, 2));
    const mt: i64 = @bitCast(long(args, 4));
    const times = [2]linux.timespec{
        .{ .sec = @divFloor(at, 1_000_000), .nsec = @mod(at, 1_000_000) * 1000 },
        .{ .sec = @divFloor(mt, 1_000_000), .nsec = @mod(mt, 1_000_000) * 1000 },
    };
    _ = try sys(vm, t, linux.utimensat(linux.AT.FDCWD, cpath(args, 0), &times, 0));
    return 0;
}

fn access0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    _ = try sys(vm, t, linux.faccessat(linux.AT.FDCWD, cpath(args, 0), args[2], 0));
    return 0;
}

// ------------------------------------------------------------- directories

/// A DIR stream: the descriptor and a getdents64 buffer.
const Dir = struct {
    fd: i32,
    buf: [8192]u8 align(8) = undefined,
    pos: usize = 0,
    len: usize = 0,
};

const native_gpa = std.heap.smp_allocator;

fn opendir0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try sys(vm, t, linux.open(cpath(args, 0), .{ .ACCMODE = .RDONLY, .DIRECTORY = true, .CLOEXEC = true }, 0));
    const d = native_gpa.create(Dir) catch {
        _ = linux.close(@intCast(fd));
        return error.OutOfMemory;
    };
    d.* = .{ .fd = @intCast(fd) };
    return @intFromPtr(d);
}

fn fdopendir(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const d = native_gpa.create(Dir) catch return error.OutOfMemory;
    d.* = .{ .fd = int(args, 0) };
    return @intFromPtr(d);
}

fn closedir(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const d: *Dir = @ptrFromInt(@as(usize, @intCast(long(args, 0))));
    _ = linux.close(d.fd);
    native_gpa.destroy(d);
    return 0;
}

/// The next entry's name, or null at the end ("." and ".." included).
fn readdir(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const d: *Dir = @ptrFromInt(@as(usize, @intCast(long(args, 0))));
    if (d.pos >= d.len) {
        const n = try sys(vm, t, linux.getdents64(d.fd, &d.buf, d.buf.len));
        if (n == 0) return 0;
        d.pos = 0;
        d.len = n;
    }
    // struct linux_dirent64 { u64 ino; i64 off; u16 reclen; u8 type; char name[]; }
    const rec = d.buf[d.pos..];
    const reclen = std.mem.readInt(u16, rec[16..18], .little);
    const name = std.mem.sliceTo(rec[19..reclen], 0);
    d.pos += reclen;
    return byteArray(vm, t, name);
}

// ------------------------------------------------------------- raw I/O

fn read(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const p: [*]u8 = @ptrFromInt(@as(usize, @intCast(long(args, 1))));
    while (true) {
        const rc = linux.read(int(args, 0), p, @intCast(args[3]));
        if (linux.errno(rc) == .INTR) continue;
        return try sys(vm, t, rc);
    }
}

fn write(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const p: [*]const u8 = @ptrFromInt(@as(usize, @intCast(long(args, 1))));
    while (true) {
        const rc = linux.write(int(args, 0), p, @intCast(args[3]));
        if (linux.errno(rc) == .INTR) continue;
        return try sys(vm, t, rc);
    }
}

// ------------------------------------------------------------- users

/// User and group names are the numeric ids: there is no libc NSS here.
fn getpwuid(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var buf: [16]u8 = undefined;
    return byteArray(vm, t, std.fmt.bufPrint(&buf, "{d}", .{args[0]}) catch unreachable);
}

fn getpwnam0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const name = std.mem.span(cpath(args, 0));
    const id = std.fmt.parseInt(i32, name, 10) catch {
        if (std.mem.eql(u8, name, "root")) return 0;
        return throwUnix(vm, t, .NOENT);
    };
    return retInt(id);
}

// ------------------------------------------------------------- file stores

fn statvfs0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    // struct statfs: f_type, f_bsize, f_blocks, f_bfree, f_bavail, ...
    var buf: [16]u64 = undefined;
    _ = try sys(vm, t, linux.syscall2(.statfs, long(args, 0), @intFromPtr(&buf)));
    const c = "sun/nio/fs/UnixFileStoreAttributes";
    const attrs = ref(args, 2);
    vm.heap.set(u64, attrs, try vm.fieldOffset(c, "f_frsize", "J"), buf[1]);
    vm.heap.set(u64, attrs, try vm.fieldOffset(c, "f_blocks", "J"), buf[2]);
    vm.heap.set(u64, attrs, try vm.fieldOffset(c, "f_bfree", "J"), buf[3]);
    vm.heap.set(u64, attrs, try vm.fieldOffset(c, "f_bavail", "J"), buf[4]);
    return 0;
}

/// _PC_NAME_MAX = 3, _PC_PATH_MAX = 4: Linux's fixed limits.
fn pathconfValue(name: i32) u64 {
    return switch (name) {
        3 => 255,
        4 => 4096,
        else => @bitCast(@as(i64, -1)),
    };
}

fn pathconf0(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return pathconfValue(int(args, 2));
}

fn fpathconf(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return pathconfValue(int(args, 1));
}

fn strerror(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e: linux.E = @fromBackingInt(@intCast(args[0]));
    return byteArray(vm, t, @import("natives_io.zig").describe(e));
}
