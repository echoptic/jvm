//! Java threads: one OS thread each, serialized by one global VM lock.
//!
//! A thread holds the lock (`Gil`) whenever it runs bytecode or touches
//! the heap. It gives the lock up only at safepoints (time slice expired,
//! see `Ticker`) and around blocking operations (`Vm.enterBlocking`), always
//! with its frames synced. So a thread that does not hold the lock is always
//! at a safepoint, and the lock holder may collect garbage at any safepoint
//! of its own: there is no separate stop-the-world handshake.
//!
//! Monitors are not in object headers (the header has no room and needs
//! none): a side table maps an object to its `Monitor` while the monitor is
//! in use, and the GC re-keys it after moving objects and frees idle ones.
const std = @import("std");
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
const retRef = natives.retRef;

/// A fair ticket lock: threads get the VM in arrival order, so a thread
/// that yields really lets the others run.
pub const Gil = struct {
    next: std.atomic.Value(u32) = .init(0),
    serving: std.atomic.Value(u32) = .init(0),

    pub fn lock(g: *Gil, io: std.Io) void {
        const ticket = g.next.fetchAdd(1, .monotonic);
        while (true) {
            const s = g.serving.load(.acquire);
            if (s == ticket) return;
            io.futexWaitUncancelable(u32, &g.serving.raw, s);
        }
    }

    pub fn unlock(g: *Gil, io: std.Io) void {
        const now = g.serving.fetchAdd(1, .release) +% 1;
        // Wake only if a later ticket was handed out: an uncontended
        // release costs no system call.
        if (g.next.load(.monotonic) != now) io.futexWake(u32, &g.serving.raw, std.math.maxInt(u32));
    }

    /// Is some thread queued for the lock (besides the holder)?
    pub fn contended(g: *const Gil) bool {
        return g.next.load(.monotonic) -% g.serving.load(.monotonic) > 1;
    }
};

pub const Monitor = struct {
    owner: ?*Thread = null,
    count: u32 = 0,
    /// Threads blocked entering (or re-entering after wait).
    entering: std.ArrayList(*Thread) = .empty,
    /// Threads in Object.wait.
    waiting: std.ArrayList(*Thread) = .empty,
    /// Threads notified out of `waiting` that have not resumed yet. They are
    /// on neither list meanwhile, and the GC must not free the monitor under
    /// them (a fresh monitor for the object would then lose their wakeups).
    notified: u32 = 0,

    fn idle(m: *const Monitor) bool {
        return m.owner == null and m.entering.items.len == 0 and m.waiting.items.len == 0 and m.notified == 0;
    }
};

/// java.lang.Thread.threadStatus values (JVMTI thread state bits).
pub const Status = struct {
    pub const new: i32 = 0;
    pub const terminated: i32 = 2;
    pub const runnable: i32 = 0x0005;
    pub const blocked: i32 = 0x0401;
    pub const waiting: i32 = 0x0291; // alive | waiting | indefinitely | in Object.wait
    pub const timed_waiting: i32 = 0x02a1;
    pub const parked: i32 = 0x0291;
    pub const sleeping: i32 = 0x00a1;
};

// ------------------------------------------------------------- the lock

/// Take the VM for `t` (after blocking, or on a new thread's start).
pub fn acquire(vm: *Vm, t: *Thread) void {
    vm.gil.lock(vm.io);
    vm.cur = t;
    std.mem.swap(std.ArrayList(Ref), &vm.handles, &t.saved_handles);
}

/// Give the VM up; `t` must be at a safepoint.
pub fn release(vm: *Vm, t: *Thread) void {
    std.mem.swap(std.ArrayList(Ref), &vm.handles, &t.saved_handles);
    vm.gil.unlock(vm.io);
}

/// Let queued threads run (time slice over, or Thread.yield).
pub fn yieldVm(vm: *Vm, t: *Thread) void {
    if (!vm.gil.contended()) return;
    release(vm, t);
    acquire(vm, t);
}

/// Sets the safepoint `yield` request every time slice while other threads
/// wait for the VM. Started with the first extra thread.
const Ticker = struct {
    fn run(vm: *Vm) void {
        while (true) {
            vm.io.sleep(.fromMilliseconds(10), .awake) catch {};
            if (vm.gil.contended()) _ = vm.pending.fetchOr(Vm.Pending.yield, .monotonic);
        }
    }
};

/// Wait outside the VM until woken (`wake`) or until `deadline_ns` (awake
/// clock) passes. The caller registered `t` wherever wakers look for it
/// and reset `t.wake` under the lock first.
pub fn block(vm: *Vm, t: *Thread, deadline_ns: ?i96) void {
    release(vm, t);
    defer acquire(vm, t);
    while (t.wake.load(.acquire) == 0) {
        if (deadline_ns) |d| {
            const now = std.Io.Timestamp.now(vm.io, .awake).toNanoseconds();
            if (now >= d) return;
            const left: u64 = @intCast(d - now);
            vm.io.futexWaitTimeout(u32, &t.wake.raw, 0, .{ .duration = .{
                .raw = .fromNanoseconds(left),
                .clock = .awake,
            } }) catch {};
        } else {
            vm.io.futexWaitUncancelable(u32, &t.wake.raw, 0);
        }
    }
}

pub fn wake(vm: *Vm, t: *Thread) void {
    t.wake.store(1, .release);
    vm.io.futexWake(u32, &t.wake.raw, 1);
}

fn nowNs(vm: *Vm) i96 {
    return std.Io.Timestamp.now(vm.io, .awake).toNanoseconds();
}

fn setStatus(vm: *Vm, t: *Thread, status: i32) void {
    if (t.java_thread == .null) return;
    const off = vm.fieldOffset("java/lang/Thread", "threadStatus", "I") catch return;
    vm.heap.set(i32, t.java_thread, off, status);
}

// ------------------------------------------------------------- monitors

fn monitorFor(vm: *Vm, obj: Ref) Error!*Monitor {
    const gop = try vm.monitors.getOrPut(vm.gpa, obj.raw());
    if (!gop.found_existing) {
        const m = try vm.gpa.create(Monitor);
        m.* = .{};
        gop.value_ptr.* = m;
    }
    return gop.value_ptr.*;
}

fn removeThread(list: *std.ArrayList(*Thread), t: *Thread) bool {
    for (list.items, 0..) |x, i| if (x == t) {
        _ = list.orderedRemove(i);
        return true;
    };
    return false;
}

/// Acquire `m` for `t`, blocking while another thread owns it.
fn acquireMonitor(vm: *Vm, t: *Thread, m: *Monitor) Error!void {
    if (m.owner == null) {
        m.owner = t;
        m.count = 1;
        return;
    }
    try m.entering.append(vm.gpa, t);
    defer _ = removeThread(&m.entering, t);
    setStatus(vm, t, Status.blocked);
    defer setStatus(vm, t, Status.runnable);
    while (m.owner != null) {
        t.wake.store(0, .monotonic);
        block(vm, t, null);
    }
    m.owner = t;
    m.count = 1;
}

/// Unsafe.tryMonitorEnter: enter without blocking; false if owned elsewhere.
fn tryMonitorEnter(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const obj = ref(args, 1);
    if (obj == .null) return vm.throwNpe(t);
    const m = try monitorFor(vm, obj);
    if (m.owner == t) {
        m.count += 1;
        return 1;
    }
    if (m.owner != null) return 0;
    m.owner = t;
    m.count = 1;
    return 1;
}

/// Thread.dumpThreads(threads): the stack of each (empty if not alive).
fn dumpThreads(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const threads_h = try vm.pushHandle(ref(args, 0));
    defer vm.popHandles(threads_h);
    if (vm.handle(threads_h) == .null) return vm.throwNpe(t);
    const n = vm.heap.arrayLength(vm.handle(threads_h));
    const outer = vm.loadClassByName("[[Ljava/lang/StackTraceElement;") catch return error.InternalError;
    const inner = vm.loadClassByName("[Ljava/lang/StackTraceElement;") catch return error.InternalError;
    const res_h = try vm.pushHandle(try vm.newArray(t, outer, @intCast(n)));
    for (0..n) |i| {
        const jt: Ref = .from(vm.heap.arrayData(u32, vm.handle(threads_h))[i]);
        const target = try threadOf(vm, jt);
        var shown: u32 = 0;
        if (target) |x| {
            for (x.frames.items) |f| shown += @intFromBool(!vm.cold(f.method).hidden and f.method.poly == .none);
            // The caller's own stack starts below this native.
            if (x == t and shown > 0) shown -= 1;
        }
        const arr_h = try vm.pushHandle(try vm.newArray(t, inner, @intCast(shown)));
        if (target) |x| {
            var k = x.frames.items.len - @intFromBool(x == t);
            var j: u32 = 0;
            while (k > 0 and j < shown) {
                k -= 1;
                const f = x.frames.items[k];
                if (vm.cold(f.method).hidden or f.method.poly != .none) continue;
                const ste = try natives.newStackTraceElement(vm, t, f.method, f.pc);
                vm.heap.arraySetRef(vm.handle(arr_h), j, ste.raw());
                j += 1;
            }
        }
        vm.heap.arraySetRef(vm.handle(res_h), i, vm.handle(arr_h).raw());
        vm.popHandles(arr_h);
    }
    return retRef(vm.handle(res_h));
}

/// monitorenter on the object in `slot` (a GC root, re-read after blocking).
pub fn enter(vm: *Vm, t: *Thread, slot: *const u32) Error!void {
    const obj: Ref = .from(slot.*);
    if (obj == .null) return vm.throwNpe(t);
    const m = try monitorFor(vm, obj);
    if (m.owner == t) {
        m.count += 1;
        return;
    }
    return acquireMonitor(vm, t, m);
}

pub fn exit(vm: *Vm, t: *Thread, obj: Ref) Error!void {
    if (obj == .null) return vm.throwNpe(t);
    const m = vm.monitors.get(obj.raw()) orelse return illegalMonitorState(vm, t);
    if (m.owner != t) return illegalMonitorState(vm, t);
    m.count -= 1;
    if (m.count > 0) return;
    m.owner = null;
    if (m.entering.items.len > 0) wake(vm, m.entering.items[0]);
}

fn illegalMonitorState(vm: *Vm, t: *Thread) Error {
    return vm.throw(t, "java/lang/IllegalMonitorStateException", null);
}

fn ownedMonitor(vm: *Vm, t: *Thread, obj: Ref) Error!*Monitor {
    if (obj == .null) return vm.throwNpe(t);
    const m = vm.monitors.get(obj.raw()) orelse return illegalMonitorState(vm, t);
    if (m.owner != t) return illegalMonitorState(vm, t);
    return m;
}

fn interrupted(vm: *Vm, t: *Thread) Error {
    t.interrupted = false;
    return vm.throw(t, "java/lang/InterruptedException", null);
}

/// Object.wait(ms)
fn objectWait(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const ms: i64 = @bitCast(long(args, 1));
    if (ms < 0) return vm.throw(t, "java/lang/IllegalArgumentException", "timeout value is negative");
    const m = try ownedMonitor(vm, t, ref(args, 0));
    if (t.interrupted) return interrupted(vm, t);
    const saved = m.count;
    m.owner = null;
    m.count = 0;
    if (m.entering.items.len > 0) wake(vm, m.entering.items[0]);
    try m.waiting.append(vm.gpa, t);
    setStatus(vm, t, if (ms == 0) Status.waiting else Status.timed_waiting);
    t.wake.store(0, .monotonic);
    block(vm, t, if (ms == 0) null else nowNs(vm) + @as(i96, ms) * std.time.ns_per_ms);
    // Still listed: timed out, interrupted or woken spuriously. Otherwise a
    // notify took us off the list and counted us in `notified`.
    if (!removeThread(&m.waiting, t)) m.notified -= 1;
    setStatus(vm, t, Status.runnable);
    try acquireMonitor(vm, t, m);
    m.count = saved;
    if (t.interrupted) return interrupted(vm, t);
    return 0;
}

fn objectNotify(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const m = try ownedMonitor(vm, t, ref(args, 0));
    if (m.waiting.items.len > 0) {
        m.notified += 1;
        wake(vm, m.waiting.orderedRemove(0));
    }
    return 0;
}

fn objectNotifyAll(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const m = try ownedMonitor(vm, t, ref(args, 0));
    for (m.waiting.items) |w| wake(vm, w);
    m.notified += @intCast(m.waiting.items.len);
    m.waiting.clearRetainingCapacity();
    return 0;
}

/// After the GC's mark phase: drop monitors of dead objects and idle ones,
/// and re-key the rest by their objects' new addresses.
pub fn updateMonitors(vm: *Vm, fwd: anytype) void {
    var old = vm.monitors;
    vm.monitors = .empty;
    defer old.deinit(vm.gpa);
    var it = old.iterator();
    while (it.next()) |e| {
        const m = e.value_ptr.*;
        if (m.idle() or !fwd.isLive(e.key_ptr.*)) {
            m.entering.deinit(vm.gpa);
            m.waiting.deinit(vm.gpa);
            vm.gpa.destroy(m);
            continue;
        }
        // Cannot fail: the new table is no larger than the old one.
        vm.monitors.put(vm.gpa, fwd.forward(e.key_ptr.*), m) catch @panic("monitor table");
    }
}

// ------------------------------------------------------------- threads

fn threadField(vm: *Vm, name: []const u8, desc: []const u8) Error!u32 {
    return vm.fieldOffset("java/lang/Thread", name, desc);
}

/// The VM thread of a java.lang.Thread (its `eetop`), or null.
pub fn threadOf(vm: *Vm, jthread: Ref) Error!?*Thread {
    if (jthread == .null) return null;
    const p = vm.heap.get(u64, jthread, try threadField(vm, "eetop", "J"));
    return if (p == 0) null else @ptrFromInt(@as(usize, @intCast(p)));
}

/// Bind the VM thread `t` to java.lang.Thread `jthread`.
pub fn attach(vm: *Vm, t: *Thread, jthread: Ref) Error!void {
    t.java_thread = jthread;
    vm.heap.set(u64, jthread, try threadField(vm, "eetop", "J"), @intFromPtr(t));
    vm.heap.set(i32, jthread, try threadField(vm, "threadStatus", "I"), Status.runnable);
}

fn start0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const this = ref(args, 0);
    if (try threadOf(vm, this) != null) return vm.throw(t, "java/lang/IllegalThreadStateException", null);
    const nt = try vm.newThread();
    errdefer vm.destroyThread(nt);
    nt.daemon = vm.heap.get(u8, this, try threadField(vm, "daemon", "Z")) != 0;
    try attach(vm, nt, this);
    try vm.threads.append(vm.gpa, nt);
    if (vm.ticker == null) {
        vm.ticker = std.Thread.spawn(.{ .stack_size = 64 * 1024 }, Ticker.run, .{vm}) catch null;
    }
    const os = std.Thread.spawn(.{ .stack_size = thread_stack }, threadMain, .{ vm, nt }) catch {
        _ = vm.threads.pop();
        vm.heap.set(u64, ref(args, 0), try threadField(vm, "eetop", "J"), 0);
        return vm.throw(t, "java/lang/OutOfMemoryError", "unable to create new native thread");
    };
    os.detach();
    return 0;
}

/// Native stack of Java threads (reserved; pages are committed as used).
const thread_stack = 64 * 1024 * 1024;

fn threadMain(vm: *Vm, t: *Thread) void {
    t.setNativeStack(thread_stack);
    acquire(vm, t);
    runThread(vm, t) catch |err| std.debug.print("jvm8: thread died: {t}\n", .{err});
    // Terminated: join() and isAlive() see it once eetop is cleared and
    // waiters on the Thread object are notified.
    finish(vm, t) catch {};
    for (vm.threads.items, 0..) |x, i| if (x == t) {
        _ = vm.threads.swapRemove(i);
        break;
    };
    if (vm.main_waiter) |mw| wake(vm, mw);
    release(vm, t);
    vm.destroyThread(t);
}

fn runThread(vm: *Vm, t: *Thread) Error!void {
    _ = vm.callVirtual(t, t.java_thread, "run", "()V", &.{.{ .ref = t.java_thread }}) catch |err| switch (err) {
        error.JavaThrow => {
            const exc_h = try vm.pushHandle(t.exception);
            defer vm.popHandles(exc_h);
            t.exception = .null;
            _ = vm.callVirtual(t, t.java_thread, "dispatchUncaughtException", "(Ljava/lang/Throwable;)V", &.{
                .{ .ref = t.java_thread }, .{ .ref = vm.handle(exc_h) },
            }) catch {};
            t.exception = .null;
        },
        else => |e| return e,
    };
}

fn finish(vm: *Vm, t: *Thread) Error!void {
    const thread_class = vm.heap.classOf(t.java_thread);
    if (vm.findMethod(thread_class, try vm.intern("exit"), vm.names.void_desc)) |m| {
        _ = vm.call(t, m, &.{.{ .ref = t.java_thread }}) catch {};
        t.exception = .null;
    }
    const jt = t.java_thread;
    vm.heap.set(u64, jt, try threadField(vm, "eetop", "J"), 0);
    vm.heap.set(i32, jt, try threadField(vm, "threadStatus", "I"), Status.terminated);
    // notifyAll on the Thread object (Thread.join waits on it).
    const h = try vm.pushHandle(jt);
    defer vm.popHandles(h);
    try enter(vm, t, @ptrCast(&vm.handles.items[h]));
    if (vm.monitors.get(vm.handle(h).raw())) |m| {
        for (m.waiting.items) |w| wake(vm, w);
        m.notified += @intCast(m.waiting.items.len);
        m.waiting.clearRetainingCapacity();
    }
    try exit(vm, t, vm.handle(h));
}

/// Block the main thread until every non-daemon thread has ended (what the
/// launcher's DestroyJavaVM does).
pub fn waitForNonDaemon(vm: *Vm, t: *Thread) void {
    while (true) {
        var live = false;
        for (vm.threads.items) |x| if (x != t and !x.daemon) {
            live = true;
        };
        if (!live) return;
        vm.main_waiter = t;
        t.wake.store(0, .monotonic);
        block(vm, t, nowNs(vm) + 100 * std.time.ns_per_ms);
        vm.main_waiter = null;
    }
}

fn currentThread(_: *Vm, t: *Thread, _: []u32) Error!u64 {
    return retRef(t.java_thread);
}

fn isAlive(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return @intFromBool(try threadOf(vm, ref(args, 0)) != null);
}

fn holdsLock(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const obj = ref(args, 0);
    if (obj == .null) return vm.throwNpe(t);
    const m = vm.monitors.get(obj.raw()) orelse return 0;
    return @intFromBool(m.owner == t);
}

fn yield(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    yieldVm(vm, t);
    return 0;
}

fn sleep(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const ms: i64 = @bitCast(long(args, 0));
    if (ms < 0) return vm.throw(t, "java/lang/IllegalArgumentException", "timeout value is negative");
    if (t.interrupted) return interrupted(vm, t);
    if (ms == 0) {
        yieldVm(vm, t);
        return 0;
    }
    const deadline = nowNs(vm) + @as(i96, ms) * std.time.ns_per_ms;
    setStatus(vm, t, Status.sleeping);
    defer setStatus(vm, t, Status.runnable);
    while (nowNs(vm) < deadline) {
        t.wake.store(0, .monotonic);
        block(vm, t, deadline);
        if (t.interrupted) return interrupted(vm, t);
    }
    return 0;
}

fn interrupt0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const target = try threadOf(vm, ref(args, 0)) orelse return 0;
    target.interrupted = true;
    target.park_permit = true;
    wake(vm, target);
    return 0;
}

fn isInterrupted(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const target = try threadOf(vm, ref(args, 0)) orelse return 0;
    const was = target.interrupted;
    if (args[1] != 0) target.interrupted = false;
    return @intFromBool(was);
}

/// Unsafe.park(isAbsolute, time): absolute ms since the epoch, or relative ns
/// (0 = forever).
fn park(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    // args[0] is the Unsafe instance.
    const absolute = args[1] != 0;
    const time: i64 = @bitCast(long(args, 2));
    if (t.park_permit) {
        t.park_permit = false;
        return 0;
    }
    if (t.interrupted) return 0;
    const deadline: ?i96 = if (absolute) blk: {
        const now_ms = @divFloor(std.Io.Timestamp.now(vm.io, .real).toNanoseconds(), std.time.ns_per_ms);
        if (time <= now_ms) return 0;
        break :blk nowNs(vm) + (@as(i96, time) - now_ms) * std.time.ns_per_ms;
    } else if (time > 0) nowNs(vm) + time else if (time == 0) null else return 0;
    setStatus(vm, t, if (deadline == null) Status.parked else Status.timed_waiting);
    defer setStatus(vm, t, Status.runnable);
    t.wake.store(0, .monotonic);
    if (!t.park_permit) block(vm, t, deadline);
    t.park_permit = false;
    return 0;
}

fn unpark(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const target = try threadOf(vm, ref(args, 1)) orelse return 0;
    target.park_permit = true;
    wake(vm, target);
    return 0;
}

fn getThreads(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    const ac = vm.loadClassByName("[Ljava/lang/Thread;") catch return error.InternalError;
    const arr = try vm.newArray(t, ac, @intCast(vm.threads.items.len));
    for (vm.threads.items, 0..) |x, i| vm.heap.arraySetRef(arr, i, x.java_thread.raw());
    return retRef(arr);
}

// ------------------------------------------------------- sun.misc.Signal
//
// As on HotSpot: the C handler only records the signal and wakes the
// "Signal Dispatcher" thread, which takes the VM lock and calls
// Signal.dispatch(int) (that starts the Java handler in a new thread). This
// is how Ctrl+C and kill (Terminator's INT/TERM/HUP handlers) run shutdown
// hooks. SIGQUIT stays reserved for thread dumps.

const signal_names = [_]struct { []const u8, u5 }{
    .{ "HUP", 1 },   .{ "INT", 2 },   .{ "QUIT", 3 },  .{ "ILL", 4 },   .{ "TRAP", 5 },
    .{ "ABRT", 6 },  .{ "BUS", 7 },   .{ "FPE", 8 },   .{ "KILL", 9 },  .{ "USR1", 10 },
    .{ "SEGV", 11 }, .{ "USR2", 12 }, .{ "PIPE", 13 }, .{ "ALRM", 14 }, .{ "TERM", 15 },
    .{ "CHLD", 17 }, .{ "CONT", 18 }, .{ "STOP", 19 }, .{ "TSTP", 20 }, .{ "TTIN", 21 },
    .{ "TTOU", 22 }, .{ "URG", 23 },  .{ "XCPU", 24 }, .{ "XFSZ", 25 }, .{ "VTALRM", 26 },
    .{ "PROF", 27 }, .{ "WINCH", 28 }, .{ "IO", 29 },  .{ "PWR", 30 },  .{ "SYS", 31 },
};

fn signalFind(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const name = try vm.stringToUtf8(vm.gpa, ref(args, 0), false);
    defer vm.gpa.free(name);
    for (signal_names) |e| if (std.mem.eql(u8, e[0], name)) return e[1];
    return @as(u32, @bitCast(@as(i32, -1)));
}

fn onSignal(sig: std.os.linux.SIG) callconv(.c) void {
    const vm = Vm.current orelse return;
    _ = vm.signal_bits.fetchOr(@as(u32, 1) << @intCast(@intFromEnum(sig)), .release);
    vm.io.futexWake(u32, &vm.signal_bits.raw, 1);
}

/// handle0(sig, kind): kind 0 = default, 1 = ignore, 2 = Java handler.
/// Returns the previous kind, or -1 for a signal the VM keeps for itself.
fn signalHandle0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const minus_one: u64 = @bitCast(@as(i64, -1));
    const sig = int(args, 0);
    const kind = long(args, 1);
    const linux = std.os.linux;
    switch (sig) {
        1, 2, 10, 12, 13, 14, 15, 17, 18, 20...31 => {},
        else => return minus_one, // QUIT (thread dumps), KILL, STOP, fatal faults
    }
    if (kind < 0 or kind > 2) return minus_one; // NativeSignalHandler: unsupported
    const n: usize = @intCast(sig);
    if (kind == 2) try startSignalDispatcher(vm, t);
    var act: linux.Sigaction = .{
        .handler = .{ .handler = switch (kind) {
            0 => linux.SIG.DFL,
            1 => linux.SIG.IGN,
            else => onSignal,
        } },
        .mask = linux.sigemptyset(),
        .flags = linux.SA.RESTART,
    };
    _ = linux.sigaction(@enumFromInt(n), &act, null);
    const old = vm.signal_kinds[n];
    vm.signal_kinds[n] = @intCast(kind);
    return old;
}

fn signalRaise0(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const linux = std.os.linux;
    _ = linux.kill(linux.getpid(), @enumFromInt(int(args, 0)));
    return 0;
}

/// Create the daemon "Signal Dispatcher" thread (in the system group) once.
fn startSignalDispatcher(vm: *Vm, t: *Thread) Error!void {
    if (vm.signal_thread != null) return;
    const thread_class = try vm.loadOrThrow(t, try vm.intern("java/lang/Thread"));
    const obj = try vm.newObject(t, thread_class);
    const h = try vm.pushHandle(obj);
    defer vm.popHandles(h);
    const name = try vm.newString(t, "Signal Dispatcher");
    const ctor = vm.findDeclaredMethod(thread_class, vm.names.init, try vm.intern("(Ljava/lang/ThreadGroup;Ljava/lang/String;)V")).?;
    _ = try vm.call(t, ctor, &.{ .{ .ref = vm.handle(h) }, .{ .ref = vm.roots.system_group }, .{ .ref = name } });
    vm.heap.set(u8, vm.handle(h), try threadField(vm, "daemon", "Z"), 1);
    const nt = try vm.newThread();
    errdefer vm.destroyThread(nt);
    nt.daemon = true;
    try attach(vm, nt, vm.handle(h));
    try vm.threads.append(vm.gpa, nt);
    const os = std.Thread.spawn(.{ .stack_size = 1024 * 1024 }, signalDispatcherMain, .{ vm, nt }) catch {
        _ = vm.threads.pop();
        return vm.throw(t, "java/lang/OutOfMemoryError", "unable to create new native thread");
    };
    os.detach();
    vm.signal_thread = nt;
}

/// Runs without the VM lock until a signal arrives.
fn signalDispatcherMain(vm: *Vm, t: *Thread) void {
    while (true) {
        const bits = vm.signal_bits.swap(0, .acquire);
        if (bits == 0) {
            vm.io.futexWaitUncancelable(u32, &vm.signal_bits.raw, 0);
            continue;
        }
        acquire(vm, t);
        for (1..32) |sig| if (bits & (@as(u32, 1) << @intCast(sig)) != 0) {
            _ = vm.callStatic(t, "sun/misc/Signal", "dispatch", "(I)V", &.{.{ .int = @intCast(sig) }}) catch {};
            t.exception = .null;
        };
        release(vm, t);
    }
}

pub const entries = [_]Entry{
    .{ "sun/misc/Signal.findSignal(Ljava/lang/String;)I", signalFind },
    .{ "sun/misc/Signal.handle0(IJ)J", signalHandle0 },
    .{ "sun/misc/Signal.raise0(I)V", signalRaise0 },
    .{ "java/lang/Object.wait(J)V", objectWait },
    .{ "sun/misc/Unsafe.tryMonitorEnter(Ljava/lang/Object;)Z", tryMonitorEnter },
    .{ "java/lang/Thread.dumpThreads([Ljava/lang/Thread;)[[Ljava/lang/StackTraceElement;", dumpThreads },
    .{ "java/lang/Object.notify()V", objectNotify },
    .{ "java/lang/Object.notifyAll()V", objectNotifyAll },
    .{ "java/lang/Thread.currentThread()Ljava/lang/Thread;", currentThread },
    .{ "java/lang/Thread.start0()V", start0 },
    .{ "java/lang/Thread.isAlive()Z", isAlive },
    .{ "java/lang/Thread.holdsLock(Ljava/lang/Object;)Z", holdsLock },
    .{ "java/lang/Thread.yield()V", yield },
    .{ "java/lang/Thread.sleep(J)V", sleep },
    .{ "java/lang/Thread.interrupt0()V", interrupt0 },
    .{ "java/lang/Thread.isInterrupted(Z)Z", isInterrupted },
    .{ "java/lang/Thread.getThreads()[Ljava/lang/Thread;", getThreads },
    .{ "sun/misc/Unsafe.park(ZJ)V", park },
    .{ "sun/misc/Unsafe.unpark(Ljava/lang/Object;)V", unpark },
};
