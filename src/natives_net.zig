//! Socket, selector and file channel natives: sun.nio.ch (libnio) and the
//! java.net natives they rest on (libnet). IPv4 only: isIPv6Supported is
//! false, so the JDK never asks for AF_INET6 sockets.
const std = @import("std");
const linux = std.os.linux;
const Vm = @import("Vm.zig");
const types = @import("types.zig");
const natives = @import("natives.zig");
const describe = @import("natives_io.zig").describe;
const Ref = types.Ref;
const Thread = Vm.Thread;
const Error = Vm.Error;
const Entry = natives.Entry;
const ref = natives.ref;
const int = natives.int;
const long = natives.long;
const retInt = natives.retInt;
const retRef = natives.retRef;
const noop = natives.noop;
const no = natives.returnFalse;

const N = "sun/nio/ch/Net.";
const FD = "sun/nio/ch/FileDispatcherImpl.";
const IO = "sun/nio/ch/IOUtil.";
const EA = "sun/nio/ch/EPollArrayWrapper.";
const EP = "sun/nio/ch/EPoll.";
const NI = "java/net/NetworkInterface.";
const PS = "java/net/PlainSocketImpl.";
const FDesc = "Ljava/io/FileDescriptor;";
const IA = "Ljava/net/InetAddress;";

pub const entries = [_]Entry{
    // ---- IOUtil
    .{ IO ++ "initIDs()V", noop },
    .{ IO ++ "randomBytes([B)Z", no },
    .{ IO ++ "makePipe(Z)J", makePipe },
    .{ IO ++ "drain(I)Z", drain },
    .{ IO ++ "configureBlocking(" ++ FDesc ++ "Z)V", configureBlocking },
    .{ IO ++ "fdVal(" ++ FDesc ++ ")I", fdValNative },
    .{ IO ++ "setfdVal(" ++ FDesc ++ "I)V", setfdValNative },
    .{ IO ++ "fdLimit()I", fdLimit },
    .{ IO ++ "iovMax()I", iovMax },

    // ---- FileDispatcherImpl (SocketDispatcher reuses these)
    .{ FD ++ "init()V", noop },
    .{ FD ++ "read0(" ++ FDesc ++ "JI)I", read0 },
    .{ FD ++ "pread0(" ++ FDesc ++ "JIJ)I", pread0 },
    .{ FD ++ "readv0(" ++ FDesc ++ "JI)J", readv0 },
    .{ FD ++ "write0(" ++ FDesc ++ "JI)I", write0 },
    .{ FD ++ "pwrite0(" ++ FDesc ++ "JIJ)I", pwrite0 },
    .{ FD ++ "writev0(" ++ FDesc ++ "JI)J", writev0 },
    .{ FD ++ "force0(" ++ FDesc ++ "Z)I", force0 },
    .{ FD ++ "seek0(" ++ FDesc ++ "J)J", seek0 },
    .{ FD ++ "truncate0(" ++ FDesc ++ "J)I", truncate0 },
    .{ FD ++ "size0(" ++ FDesc ++ ")J", size0 },
    .{ FD ++ "lock0(" ++ FDesc ++ "ZJJZ)I", lock0 },
    .{ FD ++ "release0(" ++ FDesc ++ "JJ)V", release0 },
    .{ FD ++ "close0(" ++ FDesc ++ ")V", dispatcherClose0 },
    .{ FD ++ "preClose0(" ++ FDesc ++ ")V", preClose0 },
    .{ FD ++ "closeIntFD(I)V", closeIntFD },

    // ---- FileChannelImpl, FileKey, MappedByteBuffer
    .{ "sun/nio/ch/FileChannelImpl.initIDs()J", pageSize },
    .{ "sun/nio/ch/FileChannelImpl.map0(IJJ)J", map0 },
    .{ "sun/nio/ch/FileChannelImpl.unmap0(JJ)I", unmap0 },
    .{ "sun/nio/ch/FileChannelImpl.transferTo0(" ++ FDesc ++ "JJ" ++ FDesc ++ ")J", transferTo0 },
    .{ "sun/nio/ch/FileKey.initIDs()V", noop },
    .{ "sun/nio/ch/FileKey.init(" ++ FDesc ++ ")V", fileKeyInit },
    .{ "java/nio/MappedByteBuffer.isLoaded0(JJI)Z", natives.returnTrue },
    .{ "java/nio/MappedByteBuffer.load0(JJ)V", noop },
    .{ "java/nio/MappedByteBuffer.force0(" ++ FDesc ++ "JJ)V", mappedForce0 },

    // ---- NativeThread: no signalling of blocked threads yet
    .{ "sun/nio/ch/NativeThread.init()V", noop },
    .{ "sun/nio/ch/NativeThread.current()J", natives.returnZero },
    .{ "sun/net/ExtendedOptionsImpl.init()V", noop },
    .{ "sun/net/ExtendedOptionsImpl.flowSupported()Z", natives.returnZero },
    .{ "sun/net/ExtendedOptionsImpl.setFlowOption(Ljava/io/FileDescriptor;Ljdk/net/SocketFlow;)V", flowUnsupported },
    .{ "sun/net/ExtendedOptionsImpl.getFlowOption(Ljava/io/FileDescriptor;Ljdk/net/SocketFlow;)V", flowUnsupported },
    .{ "sun/net/ExtendedOptionsImpl.keepAliveOptionsSupported()Z", natives.returnOne },
    .{ "sun/net/ExtendedOptionsImpl.setTcpKeepAliveProbes(Ljava/io/FileDescriptor;I)V", keepAliveOpt(6, true) },
    .{ "sun/net/ExtendedOptionsImpl.setTcpKeepAliveTime(Ljava/io/FileDescriptor;I)V", keepAliveOpt(4, true) },
    .{ "sun/net/ExtendedOptionsImpl.setTcpKeepAliveIntvl(Ljava/io/FileDescriptor;I)V", keepAliveOpt(5, true) },
    .{ "sun/net/ExtendedOptionsImpl.getTcpKeepAliveProbes(Ljava/io/FileDescriptor;)I", keepAliveOpt(6, false) },
    .{ "sun/net/ExtendedOptionsImpl.getTcpKeepAliveTime(Ljava/io/FileDescriptor;)I", keepAliveOpt(4, false) },
    .{ "sun/net/ExtendedOptionsImpl.getTcpKeepAliveIntvl(Ljava/io/FileDescriptor;)I", keepAliveOpt(5, false) },
    .{ "sun/nio/ch/NativeThread.signal(J)V", noop },

    // ---- Net
    .{ N ++ "initIDs()V", noop },
    .{ N ++ "isIPv6Available0()Z", no },
    .{ N ++ "isExclusiveBindAvailable()I", minusOne },
    .{ N ++ "canIPv6SocketJoinIPv4Group0()Z", no },
    .{ N ++ "canJoin6WithIPv4Group0()Z", no },
    .{ N ++ "socket0(ZZZZ)I", socket0 },
    .{ N ++ "bind0(" ++ FDesc ++ "ZZ" ++ IA ++ "I)V", bind0 },
    .{ N ++ "listen(" ++ FDesc ++ "I)V", listen },
    .{ N ++ "connect0(Z" ++ FDesc ++ IA ++ "I)I", connect0 },
    .{ N ++ "shutdown(" ++ FDesc ++ "I)V", shutdown },
    .{ N ++ "localPort(" ++ FDesc ++ ")I", localPort },
    .{ N ++ "localInetAddress(" ++ FDesc ++ ")" ++ IA, localInetAddress },
    .{ N ++ "remotePort(" ++ FDesc ++ ")I", remotePort },
    .{ N ++ "remoteInetAddress(" ++ FDesc ++ ")" ++ IA, remoteInetAddress },
    .{ N ++ "getIntOption0(" ++ FDesc ++ "ZII)I", getIntOption0 },
    .{ N ++ "setIntOption0(" ++ FDesc ++ "ZIIIZ)V", setIntOption0 },
    .{ N ++ "poll(" ++ FDesc ++ "IJ)I", netPoll },
    .{ N ++ "pollinValue()S", pollin },
    .{ N ++ "polloutValue()S", pollout },
    .{ N ++ "pollerrValue()S", pollerr },
    .{ N ++ "pollhupValue()S", pollhup },
    .{ N ++ "pollnvalValue()S", pollnval },
    .{ N ++ "pollconnValue()S", pollout },

    // ---- socket channels
    .{ "sun/nio/ch/ServerSocketChannelImpl.initIDs()V", noop },
    .{ "sun/nio/ch/ServerSocketChannelImpl.accept0(" ++ FDesc ++ FDesc ++ "[Ljava/net/InetSocketAddress;)I", accept0 },
    .{ "sun/nio/ch/SocketChannelImpl.checkConnect(" ++ FDesc ++ "ZZ)I", checkConnect },
    .{ "sun/nio/ch/SocketChannelImpl.sendOutOfBandData(" ++ FDesc ++ "B)I", sendOutOfBandData },

    // ---- selectors
    .{ EA ++ "init()V", noop },
    .{ EA ++ "epollCreate()I", epollCreateInst },
    .{ EA ++ "epollCtl(IIII)V", epollCtlInst },
    .{ EA ++ "epollWait(JIJI)I", epollWaitInst },
    .{ EA ++ "sizeofEPollEvent()I", eventSize },
    .{ EA ++ "offsetofData()I", dataOffset },
    .{ EA ++ "interrupt(I)V", interruptFd },
    .{ EP ++ "eventSize()I", eventSize },
    .{ EP ++ "eventsOffset()I", natives.returnZero },
    .{ EP ++ "dataOffset()I", dataOffset },
    .{ EP ++ "epollCreate()I", epollCreate },
    .{ EP ++ "epollCtl(IIII)I", epollCtl },
    .{ EP ++ "epollWait(IJI)I", epollWait },
    .{ "sun/nio/ch/PollArrayWrapper.poll0(JIJ)I", poll0 },
    .{ "sun/nio/ch/PollArrayWrapper.interrupt(I)V", interruptFd },

    // ---- java.net
    .{ "java/net/InetAddress.init()V", noop },
    .{ "java/net/Inet4Address.init()V", noop },
    .{ "java/net/Inet6Address.init()V", noop },
    .{ "java/net/InetAddressImplFactory.isIPv6Supported()Z", no },
    .{ "java/net/Inet4AddressImpl.getLocalHostName()Ljava/lang/String;", getLocalHostName },
    .{ "java/net/Inet4AddressImpl.lookupAllHostAddr(Ljava/lang/String;)[Ljava/net/InetAddress;", lookupAllHostAddr },
    .{ "java/net/Inet4AddressImpl.getHostByAddr([B)Ljava/lang/String;", getHostByAddr },
    .{ "java/net/Inet4AddressImpl.isReachable0([BI[BI)Z", no },
    .{ "java/net/DatagramPacket.init()V", noop },
    .{ "java/net/SocketInputStream.init()V", noop },
    .{ "java/net/SocketInputStream.socketRead0(" ++ FDesc ++ "[BIII)I", socketRead0 },
    .{ "java/net/SocketOutputStream.socketWrite0(" ++ FDesc ++ "[BII)V", socketWrite0 },
    .{ PS ++ "initProto()V", noop },
    .{ PS ++ "socketCreate(Z)V", psCreate },
    .{ PS ++ "socketConnect(" ++ IA ++ "II)V", psConnect },
    .{ PS ++ "socketBind(" ++ IA ++ "I)V", psBind },
    .{ PS ++ "socketListen(I)V", psListen },
    .{ PS ++ "socketAccept(Ljava/net/SocketImpl;)V", psAccept },
    .{ PS ++ "socketAvailable()I", psAvailable },
    .{ PS ++ "socketClose0(Z)V", psClose },
    .{ PS ++ "socketShutdown(I)V", psShutdown },
    .{ PS ++ "socketSetOption0(IZLjava/lang/Object;)V", psSetOption },
    .{ PS ++ "socketGetOption(ILjava/lang/Object;)I", psGetOption },
    .{ PS ++ "socketSendUrgentData(I)V", psSendUrgent },
    .{ "java/net/SocketOutputStream.init()V", noop },
    .{ NI ++ "init()V", noop },
    .{ NI ++ "getAll()[Ljava/net/NetworkInterface;", nifGetAll },
    .{ NI ++ "getByName0(Ljava/lang/String;)Ljava/net/NetworkInterface;", nifGetByName },
    .{ NI ++ "getByIndex0(I)Ljava/net/NetworkInterface;", nifGetByIndex },
    .{ NI ++ "getByInetAddress0(" ++ IA ++ ")Ljava/net/NetworkInterface;", nifGetByAddress },
    .{ NI ++ "isUp0(Ljava/lang/String;I)Z", nifIsUp },
    .{ NI ++ "isLoopback0(Ljava/lang/String;I)Z", nifIsLoopback },
    .{ NI ++ "supportsMulticast0(Ljava/lang/String;I)Z", nifMulticast },
    .{ NI ++ "isP2P0(Ljava/lang/String;I)Z", nifP2P },
    .{ NI ++ "getMacAddr0([BLjava/lang/String;I)[B", nifMacAddr },
    .{ NI ++ "getMTU0(Ljava/lang/String;I)I", nifMtu },
};

// ------------------------------------------------------------- helpers

/// sun.nio.ch.IOStatus
const IOS = struct {
    const eof: i64 = -1;
    const unavailable: i64 = -2;
    const interrupted: i64 = -3;
    const unsupported_case: i64 = -6;
};

fn fdOffset(vm: *Vm) Error!u32 {
    return vm.fieldOffset("java/io/FileDescriptor", "fd", "I");
}

fn fdOf(vm: *Vm, fdo: Ref) Error!i32 {
    if (fdo == .null) return -1;
    return vm.heap.get(i32, fdo, try fdOffset(vm));
}

fn argFd(vm: *Vm, args: []const u32, i: usize) Error!i32 {
    return fdOf(vm, ref(args, i));
}

fn addr(comptime T: type, args: []const u32, i: usize) T {
    return @ptrFromInt(@as(usize, @intCast(long(args, i))));
}

fn ret64(v: i64) u64 {
    return @bitCast(v);
}

fn minusOne(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return retInt(-1);
}

fn ioException(vm: *Vm, t: *Thread, e: linux.E) Error {
    return vm.throwFmt(t, "java/io/IOException", "{s}", .{netDescribe(e)});
}

fn netDescribe(e: linux.E) []const u8 {
    return switch (e) {
        .CONNREFUSED => "Connection refused",
        .CONNRESET => "Connection reset by peer",
        .PIPE => "Broken pipe",
        .ADDRINUSE => "Address already in use",
        .ADDRNOTAVAIL => "Cannot assign requested address",
        .TIMEDOUT => "Connection timed out",
        .HOSTUNREACH => "No route to host",
        .NETUNREACH => "Network is unreachable",
        .NOTCONN => "Transport endpoint is not connected",
        .NOTSOCK => "Socket operation on non-socket",
        .INVAL => "Invalid argument",
        .AFNOSUPPORT => "Address family not supported by protocol",
        .NOPROTOOPT => "Protocol not available",
        .AGAIN => "Resource temporarily unavailable",
        else => describe(e),
    };
}

/// libnet's NET_ThrowNew mapping of errno to java.net exceptions.
fn socketException(vm: *Vm, t: *Thread, e: linux.E) Error {
    const cls = switch (e) {
        .CONNREFUSED, .TIMEDOUT => "java/net/ConnectException",
        .HOSTUNREACH => "java/net/NoRouteToHostException",
        .ADDRINUSE, .ADDRNOTAVAIL => "java/net/BindException",
        else => "java/net/SocketException",
    };
    return vm.throwFmt(t, cls, "{s}", .{netDescribe(e)});
}

/// libnio's convertReturnVal / convertLongReturnVal.
fn convert(vm: *Vm, t: *Thread, rc: usize, reading: bool) Error!u64 {
    const e = linux.errno(rc);
    if (e == .SUCCESS) {
        if (rc == 0 and reading) return ret64(IOS.eof);
        return rc;
    }
    return switch (e) {
        .AGAIN => ret64(IOS.unavailable),
        .INTR => ret64(IOS.interrupted),
        else => ioException(vm, t, e),
    };
}

/// Run a syscall that may block outside the VM, so other threads run
/// meanwhile. Its arguments are evaluated before the VM is released.
fn blocking(vm: *Vm, t: *Thread, comptime f: anytype, a: std.meta.ArgsTuple(@TypeOf(f))) usize {
    vm.enterBlocking(t);
    defer vm.leaveBlocking(t);
    return @call(.auto, f, a);
}

// ------------------------------------------------------------- IOUtil

fn makePipe(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var fds: [2]i32 = undefined;
    const e = linux.errno(linux.pipe2(&fds, .{ .CLOEXEC = true, .NONBLOCK = args[0] == 0 }));
    if (e != .SUCCESS) return ioException(vm, t, e);
    return (@as(u64, @as(u32, @bitCast(fds[0]))) << 32) | @as(u32, @bitCast(fds[1]));
}

fn drain(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var buf: [128]u8 = undefined;
    var any = false;
    while (true) {
        const rc = linux.read(int(args, 0), &buf, buf.len);
        const e = linux.errno(rc);
        if (e == .AGAIN) break;
        if (e == .INTR) continue;
        if (e != .SUCCESS) return ioException(vm, t, e);
        if (rc > 0) any = true;
        if (rc < buf.len) break;
    }
    return @intFromBool(any);
}

fn setBlocking(fd: i32, block: bool) linux.E {
    const flags = linux.fcntl(fd, linux.F.GETFL, 0);
    if (linux.errno(flags) != .SUCCESS) return linux.errno(flags);
    const nonblock: usize = @as(u32, @bitCast(linux.O{ .NONBLOCK = true }));
    const new = if (block) flags & ~nonblock else flags | nonblock;
    if (new == flags) return .SUCCESS;
    return linux.errno(linux.fcntl(fd, linux.F.SETFL, new));
}

fn configureBlocking(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = setBlocking(try argFd(vm, args, 0), args[1] != 0);
    if (e != .SUCCESS) return ioException(vm, t, e);
    return 0;
}

fn fdValNative(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retInt(try argFd(vm, args, 0));
}

fn setfdValNative(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    vm.heap.set(i32, ref(args, 0), try fdOffset(vm), int(args, 1));
    return 0;
}

fn fdLimit(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    var rl: linux.rlimit = undefined;
    if (linux.errno(linux.getrlimit(.NOFILE, &rl)) != .SUCCESS) return retInt(1024);
    return retInt(@intCast(@min(rl.cur, std.math.maxInt(i32))));
}

fn iovMax(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 1024;
}

// ------------------------------------------------------------- dispatcher

fn read0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    return convert(vm, t, blocking(vm, t, linux.read, .{ fd, addr([*]u8, args, 1), args[3] }), true);
}

fn pread0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    return convert(vm, t, blocking(vm, t, linux.pread, .{ fd, addr([*]u8, args, 1), args[3], @bitCast(long(args, 4)) }), true);
}

fn readv0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    return convert(vm, t, blocking(vm, t, linux.readv, .{ fd, addr([*]const linux.iovec, args, 1), args[3] }), true);
}

fn write0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    return convert(vm, t, blocking(vm, t, linux.write, .{ fd, addr([*]const u8, args, 1), args[3] }), false);
}

fn pwrite0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    return convert(vm, t, blocking(vm, t, linux.pwrite, .{ fd, addr([*]const u8, args, 1), args[3], @bitCast(long(args, 4)) }), false);
}

fn writev0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    return convert(vm, t, blocking(vm, t, linux.writev, .{ fd, addr([*]const linux.iovec_const, args, 1), args[3] }), false);
}

fn force0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const rc = if (args[1] != 0) linux.fsync(fd) else linux.fdatasync(fd);
    if (linux.errno(rc) != .SUCCESS) return ioException(vm, t, linux.errno(rc));
    return 0;
}

fn seek0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const off: i64 = @bitCast(long(args, 1));
    const rc = if (off < 0) linux.lseek(fd, 0, linux.SEEK.CUR) else linux.lseek(fd, off, linux.SEEK.SET);
    return convert(vm, t, rc, false);
}

fn truncate0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    return convert(vm, t, linux.ftruncate(fd, @bitCast(long(args, 1))), false);
}

fn size0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    var st: linux.Statx = undefined;
    const rc = linux.statx(fd, "", linux.AT.EMPTY_PATH, .{ .SIZE = true }, &st);
    if (linux.errno(rc) != .SUCCESS) return ioException(vm, t, linux.errno(rc));
    return st.size;
}

fn flockFor(kind: i16, pos: i64, size: i64) linux.Flock {
    var fl: linux.Flock = std.mem.zeroes(linux.Flock);
    fl.type = kind;
    fl.whence = linux.SEEK.SET;
    fl.start = pos;
    fl.len = if (size == std.math.maxInt(i64)) 0 else size;
    return fl;
}

/// Returns FileDispatcher.NO_LOCK (-1), LOCKED (0) or INTERRUPTED (2).
fn lock0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const block = args[1] != 0;
    const shared = args[6] != 0;
    var fl = flockFor(if (shared) linux.F.RDLCK else linux.F.WRLCK, @bitCast(long(args, 2)), @bitCast(long(args, 4)));
    const cmd: i32 = if (block) linux.F.SETLKW else linux.F.SETLK;
    const rc = blocking(vm, t, linux.fcntl, .{ fd, cmd, @intFromPtr(&fl) });
    return switch (linux.errno(rc)) {
        .SUCCESS => 0,
        .AGAIN, .ACCES => if (!block) retInt(-1) else ioException(vm, t, linux.errno(rc)),
        .INTR => 2,
        else => |e| ioException(vm, t, e),
    };
}

fn release0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    var fl = flockFor(linux.F.UNLCK, @bitCast(long(args, 1)), @bitCast(long(args, 3)));
    const rc = linux.fcntl(fd, linux.F.SETLK, @intFromPtr(&fl));
    if (linux.errno(rc) != .SUCCESS) return ioException(vm, t, linux.errno(rc));
    return 0;
}

fn dispatcherClose0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fdo = ref(args, 0);
    const fd = try fdOf(vm, fdo);
    if (fd < 0) return 0;
    vm.heap.set(i32, fdo, try fdOffset(vm), -1);
    const e = linux.errno(linux.close(fd));
    if (e != .SUCCESS and e != .INTR) return ioException(vm, t, e);
    return 0;
}

/// One end of a socketpair whose peer is closed: dup2'd over a descriptor
/// before it is closed, so threads blocked on it see EOF.
var pre_close_fd: i32 = -1;

fn preClose0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    if (pre_close_fd < 0) {
        var sp: [2]i32 = undefined;
        const e = linux.errno(linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sp));
        if (e != .SUCCESS) return ioException(vm, t, e);
        _ = linux.close(sp[1]);
        pre_close_fd = sp[0];
    }
    _ = linux.dup2(pre_close_fd, fd);
    return 0;
}

fn closeIntFD(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    _ = linux.close(int(args, 0));
    return 0;
}

// ------------------------------------------------------------- file channels

fn pageSize(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return std.heap.pageSize();
}

/// map0(prot, position, length) on `this.fd`: MAP_RO 0, MAP_RW 1, MAP_PV 2.
fn map0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fdo = vm.heap.getRef(ref(args, 0), try vm.fieldOffset("sun/nio/ch/FileChannelImpl", "fd", FDesc));
    const fd = try fdOf(vm, fdo);
    const mode = args[1];
    const prot: linux.PROT = if (mode == 0) .{ .READ = true } else .{ .READ = true, .WRITE = true };
    const flags: linux.MAP = .{ .TYPE = if (mode == 2) .PRIVATE else .SHARED };
    const rc = linux.mmap(null, @intCast(long(args, 4)), prot, flags, fd, @bitCast(long(args, 2)));
    return switch (linux.errno(rc)) {
        .SUCCESS => rc,
        .NOMEM => vm.throw(t, "java/lang/OutOfMemoryError", "Map failed"),
        else => |e| ioException(vm, t, e),
    };
}

fn unmap0(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const rc = linux.munmap(addr([*]const u8, args, 0), @intCast(long(args, 2)));
    return if (linux.errno(rc) == .SUCCESS) 0 else retInt(-1);
}

fn transferTo0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const src = try argFd(vm, args, 1);
    const dst = try argFd(vm, args, 6);
    var off: i64 = @bitCast(long(args, 2));
    const rc = blocking(vm, t, linux.sendfile, .{ dst, src, &off, @intCast(long(args, 4)) });
    return switch (linux.errno(rc)) {
        .SUCCESS => rc,
        .AGAIN => ret64(IOS.unavailable),
        .INVAL, .NOSYS => ret64(IOS.unsupported_case),
        .INTR => ret64(IOS.interrupted),
        else => |e| ioException(vm, t, e),
    };
}

fn fileKeyInit(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 1);
    var st: linux.Statx = undefined;
    const rc = linux.statx(fd, "", linux.AT.EMPTY_PATH, .{ .INO = true }, &st);
    if (linux.errno(rc) != .SUCCESS) return ioException(vm, t, linux.errno(rc));
    const key = ref(args, 0);
    vm.heap.set(i64, key, try vm.fieldOffset("sun/nio/ch/FileKey", "st_dev", "J"), (@as(i64, st.dev_major) << 8) | st.dev_minor);
    vm.heap.set(i64, key, try vm.fieldOffset("sun/nio/ch/FileKey", "st_ino", "J"), @bitCast(st.ino));
    return 0;
}

fn mappedForce0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const rc = linux.msync(addr([*]const u8, args, 2), @intCast(long(args, 4)), linux.MSF.SYNC);
    if (linux.errno(rc) != .SUCCESS) return ioException(vm, t, linux.errno(rc));
    return 0;
}

// ------------------------------------------------------------- addresses

const Inet4 = struct { addr: u32, port: u16 };

/// The IPv4 address of an InetAddress (host byte order).
fn inetAddressValue(vm: *Vm, t: *Thread, ia: Ref) Error!u32 {
    if (ia == .null) return vm.throwNpe(t);
    const holder = vm.heap.getRef(ia, try vm.fieldOffset("java/net/InetAddress", "holder", "Ljava/net/InetAddress$InetAddressHolder;"));
    const hc = "java/net/InetAddress$InetAddressHolder";
    const family = vm.heap.get(i32, holder, try vm.fieldOffset(hc, "family", "I"));
    if (family != 1) return vm.throw(t, "java/net/SocketException", "Protocol family unavailable");
    return @bitCast(vm.heap.get(i32, holder, try vm.fieldOffset(hc, "address", "I")));
}

fn sockaddrIn(a: u32, port: i32) linux.sockaddr.in {
    return .{ .port = std.mem.nativeToBig(u16, @intCast(port & 0xffff)), .addr = std.mem.nativeToBig(u32, a) };
}

/// new Inet4Address(hostName, address)
fn newInet4(vm: *Vm, t: *Thread, host: ?[]const u8, a: u32) Error!Ref {
    const cid = try vm.loadOrThrow(t, try vm.intern("java/net/Inet4Address"));
    try vm.initClass(t, cid);
    const base = vm.handles.items.len;
    defer vm.popHandles(@intCast(base));
    const name_h = try vm.pushHandle(if (host) |h| try vm.newString(t, h) else .null);
    const h = try vm.pushHandle(try vm.newObject(t, cid));
    const ctor = vm.findDeclaredMethod(cid, vm.names.init, try vm.intern("(Ljava/lang/String;I)V")) orelse return error.InternalError;
    _ = try vm.call(t, ctor, &.{ .{ .ref = vm.handle(h) }, .{ .ref = vm.handle(name_h) }, .{ .int = @bitCast(a) } });
    return vm.handle(h);
}

/// new InetSocketAddress(new Inet4Address(null, address), port)
fn newSocketAddress(vm: *Vm, t: *Thread, sa: *const linux.sockaddr.in) Error!Ref {
    const cid = try vm.loadOrThrow(t, try vm.intern("java/net/InetSocketAddress"));
    try vm.initClass(t, cid);
    const base = vm.handles.items.len;
    defer vm.popHandles(@intCast(base));
    const ia = try vm.pushHandle(try newInet4(vm, t, null, std.mem.bigToNative(u32, sa.addr)));
    const h = try vm.pushHandle(try vm.newObject(t, cid));
    const ctor = vm.findDeclaredMethod(cid, vm.names.init, try vm.intern("(" ++ IA ++ "I)V")) orelse return error.InternalError;
    _ = try vm.call(t, ctor, &.{ .{ .ref = vm.handle(h) }, .{ .ref = vm.handle(ia) }, .{ .int = std.mem.bigToNative(u16, sa.port) } });
    return vm.handle(h);
}

fn sockName(vm: *Vm, t: *Thread, fd: i32, peer: bool) Error!linux.sockaddr.in {
    var sa: linux.sockaddr.in = undefined;
    var len: linux.socklen_t = @sizeOf(linux.sockaddr.in);
    const rc = if (peer)
        linux.getpeername(fd, @ptrCast(&sa), &len)
    else
        linux.getsockname(fd, @ptrCast(&sa), &len);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return sa;
}

// ------------------------------------------------------------- Net

fn socket0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const stream = args[1] != 0;
    const kind: u32 = @as(u32, if (stream) linux.SOCK.STREAM else linux.SOCK.DGRAM) | linux.SOCK.CLOEXEC;
    const rc = linux.socket(linux.AF.INET, kind, 0);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    const fd: i32 = @intCast(rc);
    if (args[2] != 0) {
        const one: i32 = 1;
        _ = linux.setsockopt(fd, linux.SOL.SOCKET, linux.SO.REUSEADDR, @ptrCast(&one), 4);
    }
    return retInt(fd);
}

fn bind0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const sa = sockaddrIn(try inetAddressValue(vm, t, ref(args, 3)), int(args, 4));
    const rc = linux.bind(fd, @ptrCast(&sa), @sizeOf(linux.sockaddr.in));
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return 0;
}

fn listen(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const backlog: u32 = @intCast(@max(int(args, 1), 1));
    const rc = linux.listen(fd, backlog);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return 0;
}

fn connect0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 1);
    const sa = sockaddrIn(try inetAddressValue(vm, t, ref(args, 2)), int(args, 3));
    const rc = blocking(vm, t, linux.connect, .{ fd, &sa, @sizeOf(linux.sockaddr.in) });
    return switch (linux.errno(rc)) {
        .SUCCESS => 1,
        .INPROGRESS => ret64(IOS.unavailable),
        .INTR => ret64(IOS.interrupted),
        else => |e| socketException(vm, t, e),
    };
}

fn shutdown(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const rc = linux.shutdown(fd, int(args, 1));
    const e = linux.errno(rc);
    if (e != .SUCCESS and e != .NOTCONN) return socketException(vm, t, e);
    return 0;
}

fn localPort(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const sa = try sockName(vm, t, try argFd(vm, args, 0), false);
    return std.mem.bigToNative(u16, sa.port);
}

fn remotePort(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const sa = try sockName(vm, t, try argFd(vm, args, 0), true);
    return std.mem.bigToNative(u16, sa.port);
}

fn localInetAddress(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const sa = try sockName(vm, t, try argFd(vm, args, 0), false);
    return retRef(try newInet4(vm, t, null, std.mem.bigToNative(u32, sa.addr)));
}

fn remoteInetAddress(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const sa = try sockName(vm, t, try argFd(vm, args, 0), true);
    return retRef(try newInet4(vm, t, null, std.mem.bigToNative(u32, sa.addr)));
}

const Linger = extern struct { onoff: i32, linger: i32 };

fn getIntOption0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const level = int(args, 2);
    const opt: u32 = args[3];
    if (level == linux.SOL.SOCKET and opt == linux.SO.LINGER) {
        var l: Linger = undefined;
        var len: linux.socklen_t = @sizeOf(Linger);
        const rc = linux.getsockopt(fd, level, opt, @ptrCast(&l), &len);
        if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
        return retInt(if (l.onoff != 0) l.linger else -1);
    }
    var v: i32 = 0;
    var len: linux.socklen_t = 4;
    const rc = linux.getsockopt(fd, level, opt, @ptrCast(&v), &len);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    if (len == 1) v = @as(*const u8, @ptrCast(&v)).*;
    return retInt(v);
}

fn setIntOption0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const level = int(args, 2);
    const opt: u32 = args[3];
    const arg = int(args, 4);
    const rc = if (level == linux.SOL.SOCKET and opt == linux.SO.LINGER) blk: {
        const l: Linger = if (arg >= 0) .{ .onoff = 1, .linger = arg } else .{ .onoff = 0, .linger = 0 };
        break :blk linux.setsockopt(fd, level, opt, @ptrCast(&l), @sizeOf(Linger));
    } else linux.setsockopt(fd, level, opt, @ptrCast(&arg), 4);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return 0;
}

// sun.net.ExtendedOptionsImpl (jdk.net): SO_FLOW_SLA is Solaris-only; the
// TCP keep-alive tuning options are Linux's TCP_KEEPIDLE/INTVL/CNT.

fn flowUnsupported(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return vm.throw(t, "java/lang/UnsupportedOperationException", "unsupported socket option");
}

fn keepAliveOpt(comptime opt: u32, comptime set: bool) Vm.NativeFn {
    return struct {
        fn f(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
            const fd = try fdOf(vm, ref(args, 0));
            if (set) {
                const v = int(args, 1);
                const rc = linux.setsockopt(fd, linux.IPPROTO.TCP, opt, @ptrCast(&v), 4);
                if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
                return 0;
            }
            var v: i32 = 0;
            var len: linux.socklen_t = 4;
            const rc = linux.getsockopt(fd, linux.IPPROTO.TCP, opt, @ptrCast(&v), &len);
            if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
            return retInt(v);
        }
    }.f;
}

fn netPoll(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var pfd: [1]linux.pollfd = .{.{ .fd = try argFd(vm, args, 0), .events = @intCast(args[1] & 0xffff), .revents = 0 }};
    const timeout: i64 = @bitCast(long(args, 2));
    const ms: i32 = @intCast(std.math.clamp(timeout, -1, std.math.maxInt(i32)));
    const rc = blocking(vm, t, linux.poll, .{ &pfd, 1, ms });
    return switch (linux.errno(rc)) {
        .SUCCESS => if (rc == 0) 0 else @as(u16, @bitCast(pfd[0].revents)),
        .INTR => 0,
        else => |e| socketException(vm, t, e),
    };
}

fn pollin(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return linux.POLL.IN;
}
fn pollout(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return linux.POLL.OUT;
}
fn pollerr(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return linux.POLL.ERR;
}
fn pollhup(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return linux.POLL.HUP;
}
fn pollnval(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return linux.POLL.NVAL;
}

// ------------------------------------------------------------- channels

fn accept0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const ssfd = try argFd(vm, args, 1);
    var sa: linux.sockaddr.in = undefined;
    const fd: i32 = while (true) {
        var len: linux.socklen_t = @sizeOf(linux.sockaddr.in);
        const rc = blocking(vm, t, linux.accept4, .{ ssfd, @ptrCast(&sa), &len, linux.SOCK.CLOEXEC });
        switch (linux.errno(rc)) {
            .SUCCESS => break @intCast(rc),
            .AGAIN => return ret64(IOS.unavailable),
            .INTR => return ret64(IOS.interrupted),
            .CONNABORTED => continue,
            else => |e| return socketException(vm, t, e),
        }
    };
    vm.heap.set(i32, ref(args, 2), try fdOffset(vm), fd);
    const isa = try newSocketAddress(vm, t, &sa);
    vm.heap.arrayData(u32, ref(args, 3))[0] = @backingInt(isa);
    return 1;
}

fn checkConnect(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const block = args[1] != 0;
    var pfd: [1]linux.pollfd = .{.{ .fd = fd, .events = linux.POLL.OUT, .revents = 0 }};
    const rc = blocking(vm, t, linux.poll, .{ &pfd, 1, if (block) -1 else 0 });
    switch (linux.errno(rc)) {
        .SUCCESS => {},
        .INTR => return ret64(IOS.interrupted),
        else => |e| return socketException(vm, t, e),
    }
    if (!block and rc == 0) return ret64(IOS.unavailable);
    if (pfd[0].revents != 0) {
        var err: i32 = 0;
        var len: linux.socklen_t = 4;
        const r2 = linux.getsockopt(fd, linux.SOL.SOCKET, linux.SO.ERROR, @ptrCast(&err), &len);
        if (linux.errno(r2) != .SUCCESS) return socketException(vm, t, linux.errno(r2));
        if (err != 0) return socketException(vm, t, @fromBackingInt(@intCast(err)));
        return 1;
    }
    return 0;
}

fn sendOutOfBandData(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 0);
    const b: u8 = @truncate(args[1]);
    const rc = linux.sendto(fd, @ptrCast(&b), 1, linux.MSG.OOB, null, 0);
    return convert(vm, t, rc, false);
}

// ------------------------------------------------------------- selectors

fn eventSize(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @sizeOf(linux.epoll_event);
}

fn dataOffset(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @offsetOf(linux.epoll_event, "data");
}

fn createEpoll(vm: *Vm, t: *Thread) Error!u64 {
    const rc = linux.epoll_create1(linux.EPOLL.CLOEXEC);
    if (linux.errno(rc) != .SUCCESS) return ioException(vm, t, linux.errno(rc));
    return rc;
}

fn epollCreateInst(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return createEpoll(vm, t);
}

fn epollCreate(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return createEpoll(vm, t);
}

fn ctl(epfd: i32, op: u32, fd: i32, events: u32) linux.E {
    var ev: linux.epoll_event = .{ .events = events, .data = .{ .u64 = 0 } };
    ev.data.fd = fd;
    return linux.errno(linux.epoll_ctl(epfd, op, fd, &ev));
}

/// EPollArrayWrapper.epollCtl(epfd, op, fd, events): some errors ignored.
fn epollCtlInst(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = ctl(int(args, 1), args[2], int(args, 3), args[4]);
    switch (e) {
        .SUCCESS, .BADF, .NOENT, .PERM => {},
        else => return ioException(vm, t, e),
    }
    return 0;
}

fn epollCtl(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return @backingInt(ctl(int(args, 0), args[1], int(args, 2), args[3]));
}

fn waitEpoll(vm: *Vm, t: *Thread, epfd: i32, events: [*]linux.epoll_event, n: u32, timeout_ms: i64) Error!u64 {
    const ms: i32 = @intCast(std.math.clamp(timeout_ms, -1, std.math.maxInt(i32)));
    const rc = blocking(vm, t, linux.epoll_wait, .{ epfd, events, n, ms });
    return switch (linux.errno(rc)) {
        .SUCCESS => rc,
        .INTR => 0,
        else => |e| ioException(vm, t, e),
    };
}

/// EPollArrayWrapper.epollWait(pollAddress, numfds, timeout, epfd)
fn epollWaitInst(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return waitEpoll(vm, t, int(args, 6), addr([*]linux.epoll_event, args, 1), args[3], @bitCast(long(args, 4)));
}

/// EPoll.epollWait(epfd, address, numfds): no timeout.
fn epollWait(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return waitEpoll(vm, t, int(args, 0), addr([*]linux.epoll_event, args, 1), args[3], -1);
}

fn interruptFd(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const one: u8 = 1;
    const rc = linux.write(int(args, 0), @ptrCast(&one), 1);
    if (linux.errno(rc) != .SUCCESS) return ioException(vm, t, linux.errno(rc));
    return 0;
}

/// PollArrayWrapper.poll0(address, numfds, timeout)
fn poll0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const timeout: i64 = @bitCast(long(args, 4));
    const ms: i32 = @intCast(std.math.clamp(timeout, -1, std.math.maxInt(i32)));
    const rc = blocking(vm, t, linux.poll, .{ addr([*]linux.pollfd, args, 1), args[3], ms });
    return switch (linux.errno(rc)) {
        .SUCCESS => rc,
        .INTR => 0,
        else => |e| ioException(vm, t, e),
    };
}

// ------------------------------------------------------------- name lookup

fn hostName(buf: *linux.utsname) []const u8 {
    _ = linux.uname(buf);
    return std.mem.sliceTo(&buf.nodename, 0);
}

fn getLocalHostName(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    var uts: linux.utsname = undefined;
    const name = hostName(&uts);
    return retRef(try vm.newString(t, if (name.len == 0) "localhost" else name));
}

fn parseIp4(s: []const u8) ?u32 {
    var parts = std.mem.splitScalar(u8, s, '.');
    var v: u32 = 0;
    var n: u32 = 0;
    while (parts.next()) |p| : (n += 1) {
        if (n == 4) return null;
        v = (v << 8) | (std.fmt.parseInt(u8, p, 10) catch return null);
    }
    return if (n == 4) v else null;
}

/// Look `host` up in /etc/hosts (IPv4 lines only).
fn hostsFile(vm: *Vm, host: []const u8, out: *std.ArrayList(u32)) !void {
    var buf: [64 * 1024]u8 = undefined;
    const text = std.Io.Dir.cwd().readFile(vm.io, "/etc/hosts", &buf) catch return;
    var lines = std.mem.splitScalar(u8, text, '\n');
    while (lines.next()) |raw| {
        const line = raw[0 .. std.mem.findScalar(u8, raw, '#') orelse raw.len];
        var fields = std.mem.tokenizeAny(u8, line, " \t\r");
        const ip = parseIp4(fields.next() orelse continue) orelse continue;
        while (fields.next()) |name| {
            if (std.ascii.eqlIgnoreCase(name, host)) {
                try out.append(vm.gpa, ip);
                break;
            }
        }
    }
}

fn lookupAllHostAddr(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const host_ref = ref(args, 1);
    if (host_ref == .null) return vm.throwNpe(t);
    const host = try vm.stringToUtf8(vm.gpa, host_ref, false);
    defer vm.gpa.free(host);
    var found: std.ArrayList(u32) = .empty;
    defer found.deinit(vm.gpa);
    if (parseIp4(host)) |ip| {
        try found.append(vm.gpa, ip);
    } else {
        try hostsFile(vm, host, &found);
        if (found.items.len == 0) {
            var uts: linux.utsname = undefined;
            if (std.ascii.eqlIgnoreCase(host, "localhost") or std.ascii.eqlIgnoreCase(host, hostName(&uts)))
                try found.append(vm.gpa, 0x7f000001);
        }
    }
    if (found.items.len == 0) return vm.throwFmt(t, "java/net/UnknownHostException", "{s}: Name or service not known", .{host});
    const ac = vm.loadClassByName("[Ljava/net/InetAddress;") catch return error.InternalError;
    const arr_h = try vm.pushHandle(try vm.newArray(t, ac, @intCast(found.items.len)));
    defer vm.popHandles(arr_h);
    for (found.items, 0..) |ip, i| {
        const ia = try newInet4(vm, t, host, ip);
        vm.heap.arrayData(u32, vm.handle(arr_h))[i] = @backingInt(ia);
    }
    return retRef(vm.handle(arr_h));
}

fn getHostByAddr(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return vm.throw(t, "java/net/UnknownHostException", null);
}

// ------------------------------------------------------------- interfaces

const Iface = struct {
    name: [16]u8,
    name_len: u8,
    index: i32,
    flags: u32,
    addr: u32,
    mask_len: u8,
    broadcast: ?u32,
};

fn ifreqFor(name: []const u8) linux.ifreq {
    var r: linux.ifreq = std.mem.zeroes(linux.ifreq);
    @memcpy(r.ifrn.name[0..name.len], name);
    return r;
}

fn ifIoctl(sock: i32, req: u32, r: *linux.ifreq) bool {
    return linux.errno(linux.ioctl(sock, req, @intFromPtr(r))) == .SUCCESS;
}

fn inAddr(sa: *const linux.sockaddr) u32 {
    const in: *const linux.sockaddr.in = @ptrCast(@alignCast(sa));
    return std.mem.bigToNative(u32, in.addr);
}

/// The IPv4 interfaces (SIOCGIFCONF), one entry per address.
fn listInterfaces(vm: *Vm, t: *Thread, out: *std.ArrayList(Iface)) Error!void {
    const sock_rc = linux.socket(linux.AF.INET, linux.SOCK.DGRAM | linux.SOCK.CLOEXEC, 0);
    if (linux.errno(sock_rc) != .SUCCESS) return socketException(vm, t, linux.errno(sock_rc));
    const sock: i32 = @intCast(sock_rc);
    defer _ = linux.close(sock);
    var reqs: [64]linux.ifreq = undefined;
    const IfConf = extern struct { len: i32, buf: ?[*]linux.ifreq };
    var conf: IfConf = .{ .len = @sizeOf(@TypeOf(reqs)), .buf = &reqs };
    const rc = linux.ioctl(sock, linux.SIOCGIFCONF, @intFromPtr(&conf));
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    const n: usize = @intCast(@divExact(conf.len, @sizeOf(linux.ifreq)));
    for (reqs[0..n]) |*r| {
        const name = std.mem.sliceTo(&r.ifrn.name, 0);
        var it: Iface = .{
            .name = r.ifrn.name,
            .name_len = @intCast(name.len),
            .index = 0,
            .flags = 0,
            .addr = inAddr(&r.ifru.addr),
            .mask_len = 0,
            .broadcast = null,
        };
        var q = ifreqFor(name);
        if (ifIoctl(sock, linux.SIOCGIFINDEX, &q)) it.index = q.ifru.ivalue;
        q = ifreqFor(name);
        if (ifIoctl(sock, linux.SIOCGIFFLAGS, &q)) it.flags = @as(u16, @bitCast(q.ifru.flags));
        q = ifreqFor(name);
        if (ifIoctl(sock, linux.SIOCGIFNETMASK, &q)) it.mask_len = @popCount(inAddr(&q.ifru.netmask));
        q = ifreqFor(name);
        if (it.flags & 0x2 != 0 and ifIoctl(sock, linux.SIOCGIFBRDADDR, &q)) it.broadcast = inAddr(&q.ifru.broadaddr);
        try out.append(vm.gpa, it);
    }
}

/// Build NetworkInterface objects for the interfaces accepted by `filter`,
/// merging addresses of interfaces with the same name.
fn buildInterfaces(vm: *Vm, t: *Thread, list: []const Iface) Error!Ref {
    var names: std.ArrayList([]const u8) = .empty;
    defer names.deinit(vm.gpa);
    for (list) |*it| {
        const name = it.name[0..it.name_len];
        for (names.items) |n| {
            if (std.mem.eql(u8, n, name)) break;
        } else try names.append(vm.gpa, name);
    }
    const nic = try vm.loadOrThrow(t, try vm.intern("java/net/NetworkInterface"));
    try vm.initClass(t, nic);
    const iac = try vm.loadOrThrow(t, try vm.intern("java/net/InterfaceAddress"));
    try vm.initClass(t, iac);
    const nif_arr_c = vm.loadClassByName("[Ljava/net/NetworkInterface;") catch return error.InternalError;
    const ia_arr_c = vm.loadClassByName("[Ljava/net/InetAddress;") catch return error.InternalError;
    const bind_arr_c = vm.loadClassByName("[Ljava/net/InterfaceAddress;") catch return error.InternalError;
    const N_ = "java/net/NetworkInterface";
    const off_display = try vm.fieldOffset(N_, "displayName", "Ljava/lang/String;");
    const off_bindings = try vm.fieldOffset(N_, "bindings", "[Ljava/net/InterfaceAddress;");
    const off_childs = try vm.fieldOffset(N_, "childs", "[Ljava/net/NetworkInterface;");
    const I_ = "java/net/InterfaceAddress";
    const off_address = try vm.fieldOffset(I_, "address", IA);
    const off_broadcast = try vm.fieldOffset(I_, "broadcast", "Ljava/net/Inet4Address;");
    const off_mask = try vm.fieldOffset(I_, "maskLength", "S");
    const ctor = vm.findDeclaredMethod(nic, vm.names.init, try vm.intern("(Ljava/lang/String;I[Ljava/net/InetAddress;)V")) orelse return error.InternalError;

    const result_h = try vm.pushHandle(try vm.newArray(t, nif_arr_c, @intCast(names.items.len)));
    defer vm.popHandles(result_h);
    for (names.items, 0..) |name, ni| {
        var count: i32 = 0;
        var index: i32 = 0;
        for (list) |*it| if (std.mem.eql(u8, it.name[0..it.name_len], name)) {
            count += 1;
            index = it.index;
        };
        const base: u32 = @intCast(vm.handles.items.len);
        defer vm.popHandles(base);
        const addrs_h = try vm.pushHandle(try vm.newArray(t, ia_arr_c, count));
        const binds_h = try vm.pushHandle(try vm.newArray(t, bind_arr_c, count));
        var k: usize = 0;
        for (list) |*it| if (std.mem.eql(u8, it.name[0..it.name_len], name)) {
            const ia_h = try vm.pushHandle(try newInet4(vm, t, null, it.addr));
            vm.heap.arrayData(u32, vm.handle(addrs_h))[k] = @backingInt(vm.handle(ia_h));
            const b_h = try vm.pushHandle(try vm.newObject(t, iac));
            vm.heap.setRef(vm.handle(b_h), off_address, vm.handle(ia_h));
            vm.heap.set(i16, vm.handle(b_h), off_mask, it.mask_len);
            if (it.broadcast) |bc| {
                const bc_ref = try newInet4(vm, t, null, bc);
                vm.heap.setRef(vm.handle(b_h), off_broadcast, bc_ref);
            }
            vm.heap.arrayData(u32, vm.handle(binds_h))[k] = @backingInt(vm.handle(b_h));
            k += 1;
        };
        const name_h = try vm.pushHandle(try vm.newString(t, name));
        const nif_h = try vm.pushHandle(try vm.newObject(t, nic));
        _ = try vm.call(t, ctor, &.{ .{ .ref = vm.handle(nif_h) }, .{ .ref = vm.handle(name_h) }, .{ .int = index }, .{ .ref = vm.handle(addrs_h) } });
        const nif = vm.handle(nif_h);
        vm.heap.setRef(nif, off_display, vm.handle(name_h));
        vm.heap.setRef(nif, off_bindings, vm.handle(binds_h));
        vm.heap.setRef(nif, off_childs, try vm.newArray(t, nif_arr_c, 0));
        vm.heap.arrayData(u32, vm.handle(result_h))[ni] = @backingInt(vm.handle(nif_h));
    }
    return vm.handle(result_h);
}

fn nifGetAll(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    var list: std.ArrayList(Iface) = .empty;
    defer list.deinit(vm.gpa);
    try listInterfaces(vm, t, &list);
    return retRef(try buildInterfaces(vm, t, list.items));
}

/// The single NetworkInterface matching `pred`, or null.
fn nifFind(vm: *Vm, t: *Thread, ctx: anytype, comptime pred: fn (@TypeOf(ctx), *const Iface) bool) Error!u64 {
    var list: std.ArrayList(Iface) = .empty;
    defer list.deinit(vm.gpa);
    try listInterfaces(vm, t, &list);
    var name: ?[]const u8 = null;
    for (list.items) |*it| if (pred(ctx, it)) {
        name = it.name[0..it.name_len];
        break;
    };
    const want = name orelse return 0;
    var keep: std.ArrayList(Iface) = .empty;
    defer keep.deinit(vm.gpa);
    for (list.items) |it| if (std.mem.eql(u8, it.name[0..it.name_len], want)) try keep.append(vm.gpa, it);
    const arr = try buildInterfaces(vm, t, keep.items);
    return @backingInt(@as(Ref, @fromBackingInt(@intCast(vm.heap.arrayData(u32, arr)[0]))));
}

fn byName(name: []const u8, it: *const Iface) bool {
    return std.mem.eql(u8, it.name[0..it.name_len], name);
}
fn byIndex(index: i32, it: *const Iface) bool {
    return it.index == index;
}
fn byAddress(a: u32, it: *const Iface) bool {
    return it.addr == a;
}

fn nifGetByName(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    if (ref(args, 0) == .null) return vm.throwNpe(t);
    const name = try vm.stringToUtf8(vm.gpa, ref(args, 0), false);
    defer vm.gpa.free(name);
    return nifFind(vm, t, @as([]const u8, name), byName);
}

fn nifGetByIndex(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return nifFind(vm, t, int(args, 0), byIndex);
}

fn nifGetByAddress(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const a = inetAddressValue(vm, t, ref(args, 0)) catch |e| {
        if (e == error.JavaThrow) {
            t.exception = .null;
            return 0;
        }
        return e;
    };
    return nifFind(vm, t, a, byAddress);
}

/// The flags of the interface named by a String argument.
fn nifFlags(vm: *Vm, t: *Thread, name_ref: Ref) Error!u32 {
    if (name_ref == .null) return vm.throwNpe(t);
    const name = try vm.stringToUtf8(vm.gpa, name_ref, false);
    defer vm.gpa.free(name);
    if (name.len >= 16) return vm.throw(t, "java/net/SocketException", "No such device");
    const sock_rc = linux.socket(linux.AF.INET, linux.SOCK.DGRAM | linux.SOCK.CLOEXEC, 0);
    if (linux.errno(sock_rc) != .SUCCESS) return socketException(vm, t, linux.errno(sock_rc));
    defer _ = linux.close(@intCast(sock_rc));
    var q = ifreqFor(name);
    const rc = linux.ioctl(@intCast(sock_rc), linux.SIOCGIFFLAGS, @intFromPtr(&q));
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return @as(u16, @bitCast(q.ifru.flags));
}

fn nifIsUp(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const f = try nifFlags(vm, t, ref(args, 0));
    return @intFromBool(f & 0x41 == 0x41); // IFF_UP | IFF_RUNNING
}
fn nifIsLoopback(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return @intFromBool(try nifFlags(vm, t, ref(args, 0)) & 0x8 != 0);
}
fn nifMulticast(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return @intFromBool(try nifFlags(vm, t, ref(args, 0)) & 0x1000 != 0);
}
fn nifP2P(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return @intFromBool(try nifFlags(vm, t, ref(args, 0)) & 0x10 != 0);
}

fn nifIoctl(vm: *Vm, t: *Thread, name_ref: Ref, req: u32) Error!?linux.ifreq {
    if (name_ref == .null) return vm.throwNpe(t);
    const name = try vm.stringToUtf8(vm.gpa, name_ref, false);
    defer vm.gpa.free(name);
    if (name.len >= 16) return null;
    const sock_rc = linux.socket(linux.AF.INET, linux.SOCK.DGRAM | linux.SOCK.CLOEXEC, 0);
    if (linux.errno(sock_rc) != .SUCCESS) return socketException(vm, t, linux.errno(sock_rc));
    defer _ = linux.close(@intCast(sock_rc));
    var q = ifreqFor(name);
    if (!ifIoctl(@intCast(sock_rc), req, &q)) return null;
    return q;
}

fn nifMacAddr(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const q = try nifIoctl(vm, t, ref(args, 1), linux.SIOCGIFHWADDR) orelse return 0;
    const mac = q.ifru.hwaddr.data[0..6];
    if (std.mem.allEqual(u8, mac, 0)) return 0;
    const arr = try vm.newPrimitiveArray(t, .byte, 6);
    @memcpy(vm.heap.arrayData(u8, arr), mac);
    return retRef(arr);
}

fn nifMtu(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const q = try nifIoctl(vm, t, ref(args, 0), linux.SIOCGIFMTU) orelse return retInt(-1);
    return retInt(q.ifru.mtu);
}

// ------------------------------------------------------------- java.net.Socket

const SI = "java/net/SocketImpl";

fn implFd(vm: *Vm, impl: Ref) Error!Ref {
    return vm.heap.getRef(impl, try vm.fieldOffset(SI, "fd", FDesc));
}

/// The descriptor of a PlainSocketImpl, or SocketException("Socket closed").
fn implFdVal(vm: *Vm, t: *Thread, impl: Ref) Error!i32 {
    const fdo = try implFd(vm, impl);
    const fd = try fdOf(vm, fdo);
    if (fd < 0) return vm.throw(t, "java/net/SocketException", "Socket closed");
    return fd;
}

fn implTimeout(vm: *Vm, impl: Ref) Error!i32 {
    return vm.heap.get(i32, impl, try vm.fieldOffset("java/net/AbstractPlainSocketImpl", "timeout", "I"));
}

/// Wait up to `ms` for `events`; false on timeout.
fn waitFd(vm: *Vm, t: *Thread, fd: i32, events: i16, ms: i32) Error!bool {
    var pfd: [1]linux.pollfd = .{.{ .fd = fd, .events = events, .revents = 0 }};
    while (true) {
        const rc = blocking(vm, t, linux.poll, .{ &pfd, 1, ms });
        switch (linux.errno(rc)) {
            .SUCCESS => return rc > 0,
            .INTR => continue,
            else => |e| return socketException(vm, t, e),
        }
    }
}

fn psCreate(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const stream = args[1] != 0;
    const kind: u32 = @as(u32, if (stream) linux.SOCK.STREAM else linux.SOCK.DGRAM) | linux.SOCK.CLOEXEC;
    const rc = linux.socket(linux.AF.INET, kind, 0);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    const fd: i32 = @intCast(rc);
    // Server sockets get SO_REUSEADDR, as in libnet.
    if (vm.heap.getRef(ref(args, 0), try vm.fieldOffset(SI, "serverSocket", "Ljava/net/ServerSocket;")) != .null) {
        const one: i32 = 1;
        _ = linux.setsockopt(fd, linux.SOL.SOCKET, linux.SO.REUSEADDR, @ptrCast(&one), 4);
    }
    vm.heap.set(i32, try implFd(vm, ref(args, 0)), try fdOffset(vm), fd);
    return 0;
}

fn setLocalPort(vm: *Vm, t: *Thread, impl: Ref, fd: i32) Error!void {
    const sa = try sockName(vm, t, fd, false);
    vm.heap.set(i32, impl, try vm.fieldOffset(SI, "localport", "I"), std.mem.bigToNative(u16, sa.port));
}

fn psConnect(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    const port = int(args, 2);
    const timeout = int(args, 3);
    const sa = sockaddrIn(try inetAddressValue(vm, t, ref(args, 1)), port);
    if (timeout <= 0) {
        while (true) {
            const rc = blocking(vm, t, linux.connect, .{ fd, &sa, @sizeOf(linux.sockaddr.in) });
            switch (linux.errno(rc)) {
                .SUCCESS => break,
                .INTR => continue,
                else => |e| return socketException(vm, t, e),
            }
        }
    } else {
        _ = setBlocking(fd, false);
        const rc = linux.connect(fd, &sa, @sizeOf(linux.sockaddr.in));
        switch (linux.errno(rc)) {
            .SUCCESS => {},
            .INPROGRESS => {
                if (!try waitFd(vm, t, fd, linux.POLL.OUT, timeout)) {
                    _ = setBlocking(fd, true);
                    return vm.throw(t, "java/net/SocketTimeoutException", "connect timed out");
                }
                var err: i32 = 0;
                var len: linux.socklen_t = 4;
                _ = linux.getsockopt(fd, linux.SOL.SOCKET, linux.SO.ERROR, @ptrCast(&err), &len);
                if (err != 0) {
                    _ = setBlocking(fd, true);
                    return socketException(vm, t, @fromBackingInt(@intCast(err)));
                }
            },
            else => |e| {
                _ = setBlocking(fd, true);
                return socketException(vm, t, e);
            },
        }
        _ = setBlocking(fd, true);
    }
    const impl = ref(args, 0);
    vm.heap.setRef(impl, try vm.fieldOffset(SI, "address", IA), ref(args, 1));
    vm.heap.set(i32, impl, try vm.fieldOffset(SI, "port", "I"), port);
    if (vm.heap.get(i32, impl, try vm.fieldOffset(SI, "localport", "I")) == 0) try setLocalPort(vm, t, impl, fd);
    return 0;
}

fn psBind(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    const lport = int(args, 2);
    const sa = sockaddrIn(try inetAddressValue(vm, t, ref(args, 1)), lport);
    const rc = linux.bind(fd, @ptrCast(&sa), @sizeOf(linux.sockaddr.in));
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    const impl = ref(args, 0);
    vm.heap.setRef(impl, try vm.fieldOffset(SI, "address", IA), ref(args, 1));
    if (lport == 0) try setLocalPort(vm, t, impl, fd) else vm.heap.set(i32, impl, try vm.fieldOffset(SI, "localport", "I"), lport);
    return 0;
}

fn psListen(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    const rc = linux.listen(fd, @intCast(@max(int(args, 1), 1)));
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return 0;
}

fn psAccept(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    const timeout = try implTimeout(vm, ref(args, 0));
    if (timeout > 0 and !try waitFd(vm, t, fd, linux.POLL.IN, timeout))
        return vm.throw(t, "java/net/SocketTimeoutException", "Accept timed out");
    var sa: linux.sockaddr.in = undefined;
    const nfd: i32 = while (true) {
        var len: linux.socklen_t = @sizeOf(linux.sockaddr.in);
        const rc = blocking(vm, t, linux.accept4, .{ fd, @ptrCast(&sa), &len, linux.SOCK.CLOEXEC });
        switch (linux.errno(rc)) {
            .SUCCESS => break @intCast(rc),
            .INTR, .CONNABORTED => continue,
            else => |e| return socketException(vm, t, e),
        }
    };
    const ia = try newInet4(vm, t, null, std.mem.bigToNative(u32, sa.addr));
    const this = ref(args, 0);
    const s = ref(args, 1);
    vm.heap.set(i32, try implFd(vm, s), try fdOffset(vm), nfd);
    vm.heap.setRef(s, try vm.fieldOffset(SI, "address", IA), ia);
    vm.heap.set(i32, s, try vm.fieldOffset(SI, "port", "I"), std.mem.bigToNative(u16, sa.port));
    vm.heap.set(i32, s, try vm.fieldOffset(SI, "localport", "I"), vm.heap.get(i32, this, try vm.fieldOffset(SI, "localport", "I")));
    return 0;
}

fn psAvailable(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    var n: i32 = 0;
    const rc = linux.ioctl(fd, linux.T.FIONREAD, @intFromPtr(&n));
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return retInt(n);
}

fn psClose(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const fdo = try implFd(vm, ref(args, 0));
    const fd = try fdOf(vm, fdo);
    if (fd >= 0) {
        vm.heap.set(i32, fdo, try fdOffset(vm), -1);
        _ = linux.close(fd);
    }
    return 0;
}

fn psShutdown(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    _ = linux.shutdown(fd, int(args, 1));
    return 0;
}

/// java.net.SocketOptions ids to (level, name).
fn sockOpt(cmd: i32) ?struct { level: i32, name: u32 } {
    return switch (cmd) {
        0x0001 => .{ .level = linux.IPPROTO.TCP, .name = linux.TCP.NODELAY },
        0x0003 => .{ .level = linux.IPPROTO.IP, .name = linux.IP.TOS },
        0x0004 => .{ .level = linux.SOL.SOCKET, .name = linux.SO.REUSEADDR },
        0x0008 => .{ .level = linux.SOL.SOCKET, .name = linux.SO.KEEPALIVE },
        0x0080 => .{ .level = linux.SOL.SOCKET, .name = linux.SO.LINGER },
        0x1001 => .{ .level = linux.SOL.SOCKET, .name = linux.SO.SNDBUF },
        0x1002 => .{ .level = linux.SOL.SOCKET, .name = linux.SO.RCVBUF },
        0x1003 => .{ .level = linux.SOL.SOCKET, .name = linux.SO.OOBINLINE },
        else => null,
    };
}

fn psSetOption(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    const cmd = int(args, 1);
    const on = args[2] != 0;
    const o = sockOpt(cmd) orelse return 0; // SO_TIMEOUT etc. live in Java
    const value_obj = ref(args, 3);
    var v: i32 = @intFromBool(on);
    if (value_obj != .null and vm.isSubclassOf(vm.heap.classOf(value_obj), try vm.loadOrThrow(t, try vm.intern("java/lang/Integer")))) {
        v = vm.heap.get(i32, value_obj, try vm.fieldOffset("java/lang/Integer", "value", "I"));
    }
    const rc = if (o.name == linux.SO.LINGER and o.level == linux.SOL.SOCKET) blk: {
        const l: Linger = .{ .onoff = @intFromBool(on), .linger = if (on) v else 0 };
        break :blk linux.setsockopt(fd, o.level, o.name, @ptrCast(&l), @sizeOf(Linger));
    } else linux.setsockopt(fd, o.level, o.name, @ptrCast(&v), 4);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return 0;
}

fn psGetOption(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    const cmd = int(args, 1);
    if (cmd == 0x000f) { // SO_BINDADDR: fill InetAddressContainer.addr
        const sa = try sockName(vm, t, fd, false);
        const ia = try newInet4(vm, t, null, std.mem.bigToNative(u32, sa.addr));
        vm.heap.setRef(ref(args, 2), try vm.fieldOffset("java/net/InetAddressContainer", "addr", IA), ia);
        return 0;
    }
    const o = sockOpt(cmd) orelse return retInt(-1);
    if (o.name == linux.SO.LINGER and o.level == linux.SOL.SOCKET) {
        var l: Linger = undefined;
        var len: linux.socklen_t = @sizeOf(Linger);
        const rc = linux.getsockopt(fd, o.level, o.name, @ptrCast(&l), &len);
        if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
        return retInt(if (l.onoff != 0) l.linger else -1);
    }
    var v: i32 = 0;
    var len: linux.socklen_t = 4;
    const rc = linux.getsockopt(fd, o.level, o.name, @ptrCast(&v), &len);
    if (linux.errno(rc) != .SUCCESS) return socketException(vm, t, linux.errno(rc));
    return retInt(v);
}

fn psSendUrgent(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try implFdVal(vm, t, ref(args, 0));
    const b: u8 = @truncate(args[1]);
    _ = linux.sendto(fd, @ptrCast(&b), 1, linux.MSG.OOB, null, 0);
    return 0;
}

/// SocketInputStream.socketRead0(fd, b, off, len, timeout)
fn socketRead0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 1);
    if (fd < 0) return vm.throw(t, "java/net/SocketException", "Socket closed");
    const off = int(args, 3);
    const len = int(args, 4);
    const timeout = int(args, 5);
    if (timeout > 0 and !try waitFd(vm, t, fd, linux.POLL.IN, timeout))
        return vm.throw(t, "java/net/SocketTimeoutException", "Read timed out");
    var buf: [64 * 1024]u8 = undefined;
    const want: usize = @min(buf.len, @as(usize, @intCast(@max(len, 0))));
    const n = while (true) {
        const rc = blocking(vm, t, linux.read, .{ fd, &buf, want });
        switch (linux.errno(rc)) {
            .SUCCESS => break rc,
            .INTR => continue,
            .CONNRESET, .PIPE => return vm.throw(t, "sun/net/ConnectionResetException", "Connection reset"),
            else => |e| return socketException(vm, t, e),
        }
    };
    if (n == 0) return retInt(-1);
    @memcpy(vm.heap.arrayData(u8, ref(args, 2))[@intCast(off)..][0..n], buf[0..n]);
    return n;
}

/// SocketOutputStream.socketWrite0(fd, b, off, len): copied out in chunks so
/// the write can block outside the VM.
fn socketWrite0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const fd = try argFd(vm, args, 1);
    if (fd < 0) return vm.throw(t, "java/net/SocketException", "Socket closed");
    var off: usize = @intCast(int(args, 3));
    var left: usize = @intCast(int(args, 4));
    var buf: [64 * 1024]u8 = undefined;
    while (left > 0) {
        const n = @min(left, buf.len);
        @memcpy(buf[0..n], vm.heap.arrayData(u8, ref(args, 2))[off..][0..n]);
        var done: usize = 0;
        while (done < n) {
            const rc = blocking(vm, t, linux.write, .{ fd, buf[done..].ptr, n - done });
            switch (linux.errno(rc)) {
                .SUCCESS => done += rc,
                .INTR => {},
                .PIPE, .CONNRESET => return vm.throw(t, "java/net/SocketException", "Broken pipe"),
                else => |e| return socketException(vm, t, e),
            }
        }
        off += n;
        left -= n;
    }
    return 0;
}
