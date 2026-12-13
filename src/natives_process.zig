//! java.lang.UNIXProcess natives: fork/execve with raw syscalls.
//! Everything the child needs is prepared before fork, so the child only
//! makes system calls (it must not allocate or touch the Java heap).
const std = @import("std");
const linux = std.os.linux;
const Vm = @import("Vm.zig");
const natives = @import("natives.zig");
const Thread = Vm.Thread;
const Error = Vm.Error;
const Entry = natives.Entry;
const ref = natives.ref;
const int = natives.int;
const retInt = natives.retInt;

const P = "java/lang/UNIXProcess.";
pub const entries = [_]Entry{
    .{ P ++ "init()V", natives.noop },
    .{ P ++ "forkAndExec(I[B[B[BI[BI[B[IZ)I", forkAndExec },
    .{ P ++ "waitForProcessExit(I)I", waitForProcessExit },
    .{ P ++ "destroyProcess(IZ)V", destroyProcess },
};

const CString = ?[*:0]const u8;

/// Split a block of `count` NUL-terminated strings into a null-terminated
/// pointer array (the strings stay in `block`).
fn splitBlock(arena: std.mem.Allocator, block: []const u8, count: usize, first: CString) ![:null]CString {
    const extra: usize = @intFromBool(first != null);
    const out = try arena.allocSentinel(CString, count + extra, null);
    if (first) |f| out[0] = f;
    var pos: usize = 0;
    for (0..count) |i| {
        const end = std.mem.findScalarPos(u8, block, pos, 0) orelse block.len;
        out[i + extra] = @ptrCast(block[pos..end :0]);
        pos = end + 1;
    }
    return out;
}

fn byteArrayCopyZ(vm: *Vm, arena: std.mem.Allocator, r: anytype) !?[:0]const u8 {
    if (r == .null) return null;
    const data = vm.heap.arrayData(u8, r);
    // Blocks from Java already end in NUL; add one regardless.
    return try arena.dupeSentinel(u8, data, 0);
}

/// Exec candidates for `prog`: itself if it has a '/', else each PATH entry.
fn candidates(vm: *Vm, arena: std.mem.Allocator, prog: [:0]const u8) ![]const [*:0]const u8 {
    const name = std.mem.sliceTo(prog, 0);
    if (std.mem.findScalar(u8, name, '/') != null) {
        const one = try arena.alloc([*:0]const u8, 1);
        one[0] = prog.ptr;
        return one;
    }
    const path = @import("natives_io.zig").getenv(vm, "PATH") orelse "/bin:/usr/bin";
    var list: std.ArrayList([*:0]const u8) = .empty;
    var dirs = std.mem.splitScalar(u8, path, ':');
    while (dirs.next()) |dir| {
        const d = if (dir.len == 0) "." else dir;
        const full = try std.fmt.allocPrintSentinel(arena, "{s}/{s}", .{ d, name }, 0);
        try list.append(arena, full.ptr);
    }
    return list.items;
}

fn inheritedEnviron(vm: *Vm, arena: std.mem.Allocator) ![:null]CString {
    const text = std.Io.Dir.cwd().readFileAlloc(vm.io, "/proc/self/environ", arena, .limited(1 << 20)) catch "";
    const z = try arena.dupeSentinel(u8, text, 0);
    var count: usize = 0;
    for (text) |c| count += @intFromBool(c == 0);
    return splitBlock(arena, z, count, null);
}

fn forkAndExec(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var arena_state: std.heap.ArenaAllocator = .init(vm.gpa);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const prog = (try byteArrayCopyZ(vm, arena, ref(args, 3))) orelse return vm.throwNpe(t);
    const arg_block = (try byteArrayCopyZ(vm, arena, ref(args, 4))) orelse "";
    const argv = try splitBlock(arena, arg_block, @intCast(int(args, 5)), prog.ptr);
    const envp = if (ref(args, 6) == .null)
        try inheritedEnviron(vm, arena)
    else
        try splitBlock(arena, (try byteArrayCopyZ(vm, arena, ref(args, 6))).?, @intCast(int(args, 7)), null);
    const dir = try byteArrayCopyZ(vm, arena, ref(args, 8));
    const execs = try candidates(vm, arena, prog);
    const fds_ref = ref(args, 9);
    const fds = vm.heap.arrayData(i32, fds_ref);
    const redirect_err = args[10] != 0;

    // Pipes for each stream whose fds[i] is -1; the parent keeps its end.
    var pipes: [3][2]i32 = .{ .{ -1, -1 }, .{ -1, -1 }, .{ -1, -1 } };
    var child_fd: [3]i32 = undefined;
    errdefer for (pipes) |p| for (p) |fd| if (fd >= 0) {
        _ = linux.close(fd);
    };
    for (0..3) |i| {
        if (i == 2 and redirect_err) {
            child_fd[2] = -2; // dup of stdout
            continue;
        }
        if (fds[i] == -1) {
            const e = linux.errno(linux.pipe2(&pipes[i], .{ .CLOEXEC = true }));
            if (e != .SUCCESS) return vm.throwFmt(t, "java/io/IOException", "pipe failed: {t}", .{e});
            child_fd[i] = if (i == 0) pipes[i][0] else pipes[i][1];
        } else child_fd[i] = fds[i];
    }
    // Reports exec failure (errno) from the child; closes on successful exec.
    var fail: [2]i32 = undefined;
    if (linux.errno(linux.pipe2(&fail, .{ .CLOEXEC = true })) != .SUCCESS) return vm.throw(t, "java/io/IOException", "pipe failed");
    defer _ = linux.close(fail[0]);

    const rc = linux.fork();
    if (linux.errno(rc) != .SUCCESS) {
        _ = linux.close(fail[1]);
        return vm.throwFmt(t, "java/io/IOException", "fork failed: {t}", .{linux.errno(rc)});
    }
    if (rc == 0) childExec(child_fd, dir, execs, argv, envp, fail[1]);

    const pid: i32 = @intCast(rc);
    _ = linux.close(fail[1]);
    var err: i32 = 0;
    const n = while (true) {
        const r = linux.read(fail[0], @ptrCast(&err), 4);
        if (linux.errno(r) != .INTR) break r;
    };
    if (linux.errno(n) == .SUCCESS and n == 4) {
        var status: i32 = 0;
        _ = linux.wait4(pid, &status, 0, null);
        return vm.throwFmt(t, "java/io/IOException", "error={d}, {s}", .{ err, @import("natives_io.zig").describe(@fromBackingInt(@intCast(err))) });
    }
    // Hand the parent's pipe ends back in fds[] (re-read: no GC happened,
    // but keep the pattern safe).
    const out = vm.heap.arrayData(i32, ref(args, 9));
    for (0..3) |i| {
        if (pipes[i][0] < 0) {
            out[i] = -1;
            continue;
        }
        if (i == 0) {
            _ = linux.close(pipes[0][0]);
            out[0] = pipes[0][1];
        } else {
            _ = linux.close(pipes[i][1]);
            out[i] = pipes[i][0];
        }
    }
    return retInt(pid);
}

fn childExec(fd: [3]i32, dir: ?[:0]const u8, execs: []const [*:0]const u8, argv: [:null]CString, envp: [:null]CString, fail: i32) noreturn {
    // Move the stream descriptors above 2 first so dup2 cannot clobber one
    // that is still needed.
    var src = fd;
    for (&src) |*s| if (s.* >= 0 and s.* <= 2) {
        const d = linux.fcntl(s.*, linux.F.DUPFD_CLOEXEC, 3);
        if (linux.errno(d) == .SUCCESS) s.* = @intCast(d);
    };
    for (0..3) |i| {
        const target: i32 = @intCast(i);
        const from = if (src[i] == -2) 1 else src[i];
        if (linux.errno(linux.dup2(from, target)) != .SUCCESS) childFail(fail);
    }
    if (dir) |d| if (linux.errno(linux.chdir(d.ptr)) != .SUCCESS) childFail(fail);
    var last: linux.E = .NOENT;
    for (execs) |path| {
        const e = linux.errno(linux.execve(path, argv.ptr, envp.ptr));
        if (e != .NOENT and e != .NOTDIR) last = e;
    }
    reportErrno(fail, last);
}

fn childFail(fail: i32) noreturn {
    reportErrno(fail, .IO);
}

fn reportErrno(fail: i32, e: linux.E) noreturn {
    const v: i32 = @intCast(@backingInt(e));
    _ = linux.write(fail, @ptrCast(&v), 4);
    linux.exit(127);
}

/// The exit code, or 0x80 + signal number for a killed process.
fn waitForProcessExit(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const pid = int(args, 1);
    var status: i32 = 0;
    vm.enterBlocking(t);
    defer vm.leaveBlocking(t);
    while (true) {
        const rc = linux.wait4(pid, &status, 0, null);
        switch (linux.errno(rc)) {
            .SUCCESS => break,
            .INTR => continue,
            else => return retInt(0),
        }
    }
    const s: u32 = @bitCast(status);
    if (s & 0x7f == 0) return retInt(@intCast((s >> 8) & 0xff));
    return retInt(@intCast(0x80 + (s & 0x7f)));
}

fn destroyProcess(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    _ = linux.kill(int(args, 0), if (args[1] != 0) .KILL else .TERM);
    return 0;
}
