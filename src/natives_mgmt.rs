//! java.lang.management natives: enough for the platform MBean server and
//! the common getters. There are no memory pools or managers to report.
use crate::natives::{Entry, NOOP, ONE, ZERO, string_array};
use crate::sys::now_ms;
use crate::vm::*;

macro_rules! v {
    ($s:literal) => {
        concat!("sun/management/VMManagementImpl.", $s)
    };
}
macro_rules! t {
    ($s:literal) => {
        concat!("sun/management/ThreadImpl.", $s)
    };
}
macro_rules! o {
    ($s:literal) => {
        concat!("sun/management/OperatingSystemImpl.", $s)
    };
}
const MINUS_ONE: NativeFn = |_, _| Ok((-1i64).v());
const UNKNOWN_LOAD: NativeFn = |_, _| Ok((-1.0f64).v());
const CLASSES: NativeFn = |_, _| Ok(vm().classes.len() as u64);
const UPTIME: NativeFn = |_, _| Ok((now_ms() - vm().start_ms).v());
const GC_COUNT: NativeFn = |_, _| Ok((vm().heap.minor_count + vm().heap.full_count) as u64);
const GC_TIME: NativeFn = |_, _| Ok((vm().heap.minor_ns + vm().heap.full_ns) / 1_000_000);
const LIVE_THREADS: NativeFn = |_, _| Ok(vm().threads.len() as u64);
const POOLS: NativeFn = |_, _| empty(b"[Ljava/lang/management/MemoryPoolMXBean;");
const STRINGS: NativeFn = |_, _| Ok(string_array::<&str>(&[])?.v());
const CPU_TIME: NativeFn = |_, _| unsafe {
    let mut ts: libc::timespec = std::mem::zeroed();
    libc::clock_gettime(libc::CLOCK_PROCESS_CPUTIME_ID, &mut ts);
    Ok((ts.tv_sec * 1_000_000_000 + ts.tv_nsec).v())
};

fn empty(class: &[u8]) -> R<u64> {
    Ok(new_array(boot_class(class)?, 0)?.v())
}
fn sysinfo(f: fn(&libc::sysinfo) -> u64) -> R<u64> {
    unsafe {
        let mut i: libc::sysinfo = std::mem::zeroed();
        libc::sysinfo(&mut i);
        Ok(f(&i) * i.mem_unit as u64)
    }
}

pub const ENTRIES: &[Entry] = &[
    (v!("getVersion0()Ljava/lang/String;"), |_, _| Ok(new_string(b"1.2")?.v())),
    (v!("initOptionalSupportFields()V"), NOOP),
    (v!("isThreadContentionMonitoringEnabled()Z"), ZERO),
    (v!("isThreadCpuTimeEnabled()Z"), ZERO),
    (v!("isThreadAllocatedMemoryEnabled()Z"), ZERO),
    (v!("getTotalClassCount()J"), CLASSES),
    (v!("getUnloadedClassCount()J"), ZERO),
    (v!("getVerboseClass()Z"), |_, _| Ok(vm().verbose_class.v())),
    (v!("getVerboseGC()Z"), |_, _| Ok(vm().heap.verbose.v())),
    (v!("getProcessId()I"), |_, _| Ok(std::process::id() as u64)),
    (v!("getVmArguments0()[Ljava/lang/String;"), STRINGS),
    (v!("getStartupTime()J"), |_, _| Ok(vm().start_ms.v())),
    (v!("getUptime0()J"), UPTIME),
    (v!("getAvailableProcessors()I"), ONE),
    (v!("getTotalCompileTime()J"), |_, _| Ok((vm().jit.stats.build_ns + vm().jit.stats.compile_ns) / 1_000_000)),
    (v!("getTotalThreadCount()J"), LIVE_THREADS),
    (v!("getLiveThreadCount()I"), LIVE_THREADS),
    (v!("getPeakThreadCount()I"), LIVE_THREADS),
    (v!("getDaemonThreadCount()I"), |_, _| Ok(vm().threads.iter().filter(|t| t.daemon).count() as u64)),
    (v!("getSafepointCount()J"), GC_COUNT),
    (v!("getTotalSafepointTime()J"), GC_TIME),
    (v!("getSafepointSyncTime()J"), ZERO),
    (v!("getTotalApplicationNonStoppedTime()J"), UPTIME),
    (v!("getLoadedClassSize()J"), ZERO),
    (v!("getUnloadedClassSize()J"), ZERO),
    (v!("getClassLoadingTime()J"), ZERO),
    (v!("getMethodDataSize()J"), ZERO),
    (v!("getInitializedClassCount()J"), CLASSES),
    (v!("getClassInitializationTime()J"), ZERO),
    (v!("getClassVerificationTime()J"), ZERO),
    ("sun/management/MemoryImpl.getMemoryPools0()[Ljava/lang/management/MemoryPoolMXBean;", POOLS),
    ("sun/management/MemoryImpl.getMemoryManagers0()[Ljava/lang/management/MemoryManagerMXBean;", |_, _| empty(b"[Ljava/lang/management/MemoryManagerMXBean;")),
    ("sun/management/MemoryImpl.getMemoryUsage0(Z)Ljava/lang/management/MemoryUsage;", |_, a| {
        // The Java heap, or nothing for the rest.
        let k = boot_class(b"java/lang/management/MemoryUsage")?;
        init_class(k)?;
        let x = handle(new_object(k)?);
        let h = &vm().heap;
        let [used, committed, max] = if a.z(1) { [h.used() as i64, h.committed() as i64, h.max_bytes() as i64] } else { [0, 0, -1] };
        call(declared(k, b"<init>", b"(JJJJ)V")?, &[x.get().v(), 0, used.v(), committed.v(), max.v()])?;
        Ok(x.get().v())
    }),
    ("sun/management/MemoryImpl.setVerboseGC(Z)V", |_, a| {
        vm().heap.verbose = a.z(1);
        Ok(0)
    }),
    ("sun/management/ClassLoadingImpl.setVerboseClass(Z)V", |_, a| {
        vm().verbose_class = a.z(0);
        Ok(0)
    }),
    ("sun/management/GarbageCollectorImpl.getCollectionCount()J", GC_COUNT),
    ("sun/management/GarbageCollectorImpl.getCollectionTime()J", GC_TIME),
    ("sun/management/GarbageCollectorImpl.setNotificationEnabled(Lcom/sun/management/GarbageCollectorMXBean;Z)V", NOOP),
    ("sun/management/MemoryManagerImpl.getMemoryPools0()[Ljava/lang/management/MemoryPoolMXBean;", POOLS),
    (t!("getThreads()[Ljava/lang/Thread;"), crate::threads::get_threads),
    (t!("getThreadTotalCpuTime0(J)J"), CPU_TIME),
    (t!("getThreadUserCpuTime0(J)J"), CPU_TIME),
    (t!("getThreadAllocatedMemory0(J)J"), MINUS_ONE),
    (t!("getTotalThreadAllocatedMemory()J"), MINUS_ONE),
    (t!("setThreadCpuTimeEnabled0(Z)V"), NOOP),
    (t!("setThreadAllocatedMemoryEnabled0(Z)V"), NOOP),
    (t!("setThreadContentionMonitoringEnabled0(Z)V"), NOOP),
    (t!("findMonitorDeadlockedThreads0()[Ljava/lang/Thread;"), ZERO),
    (t!("findDeadlockedThreads0()[Ljava/lang/Thread;"), ZERO),
    (t!("resetPeakThreadCount0()V"), NOOP),
    (t!("resetContentionTimes0(J)V"), NOOP),
    (o!("initialize0()V"), NOOP),
    (o!("getCommittedVirtualMemorySize0()J"), |_, _| {
        // The first number is the size in pages.
        let s = std::fs::read_to_string("/proc/self/statm").unwrap_or_default();
        Ok(s.split(' ').next().and_then(|n| n.parse::<i64>().ok()).map_or(-1, |n| n * 4096).v())
    }),
    (o!("getFreePhysicalMemorySize0()J"), |_, _| sysinfo(|i| i.freeram as u64)),
    (o!("getTotalPhysicalMemorySize0()J"), |_, _| sysinfo(|i| i.totalram as u64)),
    (o!("getFreeSwapSpaceSize0()J"), |_, _| sysinfo(|i| i.freeswap as u64)),
    (o!("getTotalSwapSpaceSize0()J"), |_, _| sysinfo(|i| i.totalswap as u64)),
    (o!("getMaxFileDescriptorCount0()J"), |_, _| Ok(unsafe { libc::sysconf(libc::_SC_OPEN_MAX) } as u64)),
    // Not counting the one used to look.
    (o!("getOpenFileDescriptorCount0()J"), |_, _| Ok(std::fs::read_dir("/proc/self/fd").map_or(-1, |d| d.count() as i64 - 1).v())),
    (o!("getProcessCpuTime0()J"), CPU_TIME),
    (o!("getProcessCpuLoad0()D"), UNKNOWN_LOAD),
    (o!("getSystemCpuLoad0()D"), UNKNOWN_LOAD),
    (o!("getSingleCpuLoad0(I)D"), UNKNOWN_LOAD),
    (o!("getHostConfiguredCpuCount0()I"), ONE),
    (o!("getHostOnlineCpuCount0()I"), ONE),
    (o!("getHostTotalCpuTicks0()J"), MINUS_ONE),
    ("jdk/internal/platform/CgroupMetrics.isUseContainerSupport()Z", ZERO),
    ("sun/management/Flag.getAllFlagNames()[Ljava/lang/String;", STRINGS),
    ("sun/management/Flag.getFlags([Ljava/lang/String;[Lsun/management/Flag;I)I", ZERO),
];
