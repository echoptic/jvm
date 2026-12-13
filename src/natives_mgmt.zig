//! java.lang.management natives (libmanagement): enough for
//! ManagementFactory.getPlatformMBeanServer() and the common MXBean getters.
//! There are no memory pools or managers to report: the heap is one region
//! with one collector, which the empty arrays below describe honestly
//! enough for JMX clients.
const std = @import("std");
const linux = std.os.linux;
const Vm = @import("Vm.zig");
const natives = @import("natives.zig");
const Thread = Vm.Thread;
const Error = Vm.Error;
const Entry = natives.Entry;
const retInt = natives.retInt;
const retRef = natives.retRef;
const zero = natives.returnZero;
const no = natives.returnFalse;
const noop = natives.noop;

const V = "sun/management/VMManagementImpl.";
const T = "sun/management/ThreadImpl.";
const O = "sun/management/OperatingSystemImpl.";
pub const entries = [_]Entry{
    .{ V ++ "getVersion0()Ljava/lang/String;", getVersion0 },
    .{ V ++ "initOptionalSupportFields()V", noop },
    .{ V ++ "isThreadContentionMonitoringEnabled()Z", no },
    .{ V ++ "isThreadCpuTimeEnabled()Z", no },
    .{ V ++ "isThreadAllocatedMemoryEnabled()Z", no },
    .{ V ++ "getTotalClassCount()J", classCount },
    .{ V ++ "getUnloadedClassCount()J", zero },
    .{ V ++ "getVerboseClass()Z", verboseClass },
    .{ V ++ "getVerboseGC()Z", verboseGc },
    .{ V ++ "getProcessId()I", getpid },
    .{ V ++ "getVmArguments0()[Ljava/lang/String;", emptyStrings },
    .{ V ++ "getStartupTime()J", startupTime },
    .{ V ++ "getUptime0()J", uptime },
    .{ V ++ "getAvailableProcessors()I", natives.returnOne },
    .{ V ++ "getTotalCompileTime()J", zero },
    .{ V ++ "getTotalThreadCount()J", natives.returnOne },
    .{ V ++ "getLiveThreadCount()I", natives.returnOne },
    .{ V ++ "getPeakThreadCount()I", natives.returnOne },
    .{ V ++ "getDaemonThreadCount()I", zero },
    .{ V ++ "getSafepointCount()J", gcCount },
    .{ V ++ "getTotalSafepointTime()J", zero },
    .{ V ++ "getSafepointSyncTime()J", zero },
    .{ V ++ "getTotalApplicationNonStoppedTime()J", uptime },
    .{ V ++ "getLoadedClassSize()J", zero },
    .{ V ++ "getUnloadedClassSize()J", zero },
    .{ V ++ "getClassLoadingTime()J", zero },
    .{ V ++ "getMethodDataSize()J", zero },
    .{ V ++ "getInitializedClassCount()J", classCount },
    .{ V ++ "getClassInitializationTime()J", zero },
    .{ V ++ "getClassVerificationTime()J", zero },

    .{ "sun/management/MemoryImpl.getMemoryPools0()[Ljava/lang/management/MemoryPoolMXBean;", emptyPools },
    .{ "sun/management/MemoryImpl.getMemoryManagers0()[Ljava/lang/management/MemoryManagerMXBean;", emptyManagers },
    .{ "sun/management/MemoryImpl.getMemoryUsage0(Z)Ljava/lang/management/MemoryUsage;", memoryUsage },
    .{ "sun/management/MemoryImpl.setVerboseGC(Z)V", setVerboseGc },
    .{ "sun/management/ClassLoadingImpl.setVerboseClass(Z)V", setVerboseClass },
    .{ "sun/management/GarbageCollectorImpl.getCollectionCount()J", gcCount },
    .{ "sun/management/GarbageCollectorImpl.getCollectionTime()J", zero },
    .{ "sun/management/GarbageCollectorImpl.setNotificationEnabled(Lcom/sun/management/GarbageCollectorMXBean;Z)V", noop },
    .{ "sun/management/MemoryManagerImpl.getMemoryPools0()[Ljava/lang/management/MemoryPoolMXBean;", emptyPools },

    .{ T ++ "getThreads()[Ljava/lang/Thread;", threads },
    .{ T ++ "getThreadTotalCpuTime0(J)J", cpuTime },
    .{ T ++ "getThreadUserCpuTime0(J)J", cpuTime },
    .{ T ++ "getThreadAllocatedMemory0(J)J", minusOne },
    .{ T ++ "getTotalThreadAllocatedMemory()J", minusOne },
    .{ T ++ "setThreadCpuTimeEnabled0(Z)V", noop },
    .{ T ++ "setThreadAllocatedMemoryEnabled0(Z)V", noop },
    .{ T ++ "setThreadContentionMonitoringEnabled0(Z)V", noop },
    .{ T ++ "findMonitorDeadlockedThreads0()[Ljava/lang/Thread;", natives.returnNull },
    .{ T ++ "findDeadlockedThreads0()[Ljava/lang/Thread;", natives.returnNull },
    .{ T ++ "resetPeakThreadCount0()V", noop },
    .{ T ++ "resetContentionTimes0(J)V", noop },

    .{ O ++ "initialize0()V", noop },
    .{ O ++ "getCommittedVirtualMemorySize0()J", committedVm },
    .{ O ++ "getFreePhysicalMemorySize0()J", freeMem },
    .{ O ++ "getTotalPhysicalMemorySize0()J", totalMem },
    .{ O ++ "getFreeSwapSpaceSize0()J", freeSwap },
    .{ O ++ "getTotalSwapSpaceSize0()J", totalSwap },
    .{ O ++ "getMaxFileDescriptorCount0()J", maxFds },
    .{ O ++ "getOpenFileDescriptorCount0()J", openFds },
    .{ O ++ "getProcessCpuTime0()J", cpuTime },
    .{ O ++ "getProcessCpuLoad0()D", minusOneDouble },
    .{ O ++ "getSystemCpuLoad0()D", minusOneDouble },
    .{ O ++ "getSingleCpuLoad0(I)D", minusOneDouble },
    .{ O ++ "getHostConfiguredCpuCount0()I", natives.returnOne },
    .{ O ++ "getHostOnlineCpuCount0()I", natives.returnOne },
    .{ O ++ "getHostTotalCpuTicks0()J", minusOne },

    .{ "jdk/internal/platform/CgroupMetrics.isUseContainerSupport()Z", no },
    .{ "sun/management/Flag.getAllFlagNames()[Ljava/lang/String;", emptyStrings },
    .{ "sun/management/Flag.getFlags([Ljava/lang/String;[Lsun/management/Flag;I)I", zero },
};

fn getVersion0(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return retRef(try vm.newString(t, "1.2"));
}

fn classCount(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return vm.classes.items.len;
}

fn verboseClass(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @intFromBool(vm.verbose_class);
}

fn verboseGc(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @intFromBool(vm.heap.verbose);
}

fn setVerboseGc(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    vm.heap.verbose = args[1] != 0;
    return 0;
}

fn setVerboseClass(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    vm.verbose_class = args[0] != 0;
    return 0;
}

fn getpid(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return retInt(linux.getpid());
}

fn nowMs(vm: *Vm) i64 {
    return @intCast(@divFloor(std.Io.Timestamp.now(vm.io, .real).toNanoseconds(), std.time.ns_per_ms));
}

fn startupTime(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @bitCast(vm.start_ms);
}

fn uptime(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @bitCast(nowMs(vm) - vm.start_ms);
}

fn gcCount(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return vm.heap.gc_count;
}

fn minusOne(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @bitCast(@as(i64, -1));
}

fn minusOneDouble(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return natives.retDouble(-1.0);
}

fn emptyArray(vm: *Vm, t: *Thread, name: []const u8) Error!u64 {
    const ac = vm.loadClassByName(name) catch return error.InternalError;
    return retRef(try vm.newArray(t, ac, 0));
}

fn emptyStrings(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return emptyArray(vm, t, "[Ljava/lang/String;");
}

fn emptyPools(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return emptyArray(vm, t, "[Ljava/lang/management/MemoryPoolMXBean;");
}

fn emptyManagers(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    return emptyArray(vm, t, "[Ljava/lang/management/MemoryManagerMXBean;");
}

/// getMemoryUsage0(heap): the Java heap, or nothing for non-heap.
fn memoryUsage(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const cid = try vm.loadOrThrow(t, try vm.intern("java/lang/management/MemoryUsage"));
    try vm.initClass(t, cid);
    const h = try vm.pushHandle(try vm.newObject(t, cid));
    defer vm.popHandles(h);
    const heap = args[1] != 0;
    const used: i64 = if (heap) @as(i64, vm.heap.top) * 4 else 0;
    const committed: i64 = if (heap) @max(used, @as(i64, vm.heap.soft_limit) * 4) else 0;
    const max: i64 = if (heap) @intCast(vm.heap.memory.len * 4) else -1;
    const ctor = vm.findDeclaredMethod(cid, vm.names.init, try vm.intern("(JJJJ)V")) orelse return error.InternalError;
    _ = try vm.call(t, ctor, &.{ .{ .ref = vm.handle(h) }, .{ .long = 0 }, .{ .long = used }, .{ .long = committed }, .{ .long = max } });
    return retRef(vm.handle(h));
}

fn threads(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    const ac = vm.loadClassByName("[Ljava/lang/Thread;") catch return error.InternalError;
    const arr = try vm.newArray(t, ac, 1);
    vm.heap.arrayData(u32, arr)[0] = @backingInt(t.java_thread);
    return retRef(arr);
}

fn cpuTime(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    var ts: linux.timespec = undefined;
    if (linux.errno(linux.clock_gettime(.PROCESS_CPUTIME_ID, &ts)) != .SUCCESS) return @bitCast(@as(i64, -1));
    return @bitCast(@as(i64, ts.sec) * std.time.ns_per_s + ts.nsec);
}

fn sysinfo() linux.Sysinfo {
    var info: linux.Sysinfo = std.mem.zeroes(linux.Sysinfo);
    _ = linux.sysinfo(&info);
    return info;
}

fn freeMem(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    const i = sysinfo();
    return @as(u64, i.freeram) * i.mem_unit;
}

fn totalMem(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    const i = sysinfo();
    return @as(u64, i.totalram) * i.mem_unit;
}

fn freeSwap(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    const i = sysinfo();
    return @as(u64, i.freeswap) * i.mem_unit;
}

fn totalSwap(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    const i = sysinfo();
    return @as(u64, i.totalswap) * i.mem_unit;
}

fn committedVm(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    // /proc/self/statm: size in pages first.
    var buf: [128]u8 = undefined;
    const text = std.Io.Dir.cwd().readFile(vm.io, "/proc/self/statm", &buf) catch return @bitCast(@as(i64, -1));
    const end = std.mem.findScalar(u8, text, ' ') orelse text.len;
    const pages = std.fmt.parseInt(u64, text[0..end], 10) catch return @bitCast(@as(i64, -1));
    return pages * 4096;
}

fn maxFds(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    var rl: linux.rlimit = undefined;
    if (linux.errno(linux.getrlimit(.NOFILE, &rl)) != .SUCCESS) return @bitCast(@as(i64, -1));
    return rl.cur;
}

fn openFds(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    var dir = std.Io.Dir.cwd().openDir(vm.io, "/proc/self/fd", .{ .iterate = true }) catch return @bitCast(@as(i64, -1));
    defer dir.close(vm.io);
    var it = dir.iterate();
    var n: u64 = 0;
    while (it.next(vm.io) catch null) |_| n += 1;
    return n -| 1; // the descriptor iterating
}
