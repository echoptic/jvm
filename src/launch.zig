//! VM startup shared by the `jvm8` executable and `libjvm.so`: option
//! parsing, class path / runtime setup, the HotSpot-style boot sequence,
//! running `main`, uncaught exception dispatch and shutdown.
const std = @import("std");
const Io = std.Io;
const Allocator = std.mem.Allocator;
const Vm = @import("Vm.zig");
const interp = @import("interp.zig");
const types = @import("types.zig");
const Ref = types.Ref;

pub const Config = struct {
    vm: Vm.Options = .{},
    class_path: []const u8 = ".",
    /// -jar: `class_path` is the jar, whose manifest names the main class.
    jar: bool = false,
    rt_path: ?[]const u8 = null,
    verbose_gc: bool = false,
    verify_gc: bool = false,
    verbose_class: bool = false,
    prof: bool = false,
    /// -Dkey=value pairs, applied after the built-in properties.
    props: std.ArrayList([2][]const u8) = .empty,

    pub const OptionError = error{ BadOption, OutOfMemory };

    /// Handle one JVM option (-Xmx, -D, -verbose:...). Returns false if the
    /// option is not a JVM option this VM knows.
    pub fn apply(cfg: *Config, arena: Allocator, opt: []const u8) OptionError!bool {
        if (std.mem.startsWith(u8, opt, "-Xmx")) {
            cfg.vm.max_heap = parseSize(opt[4..]) orelse return error.BadOption;
        } else if (std.mem.startsWith(u8, opt, "-Xms")) {
            cfg.vm.initial_heap = parseSize(opt[4..]) orelse return error.BadOption;
        } else if (std.mem.startsWith(u8, opt, "-Xss")) {
            // Bytes, as for HotSpot; one slot is 4 bytes.
            const bytes = parseSize(opt[4..]) orelse return error.BadOption;
            cfg.vm.stack_slots = @intCast(@min(bytes / 4, std.math.maxInt(u32)));
        } else if (std.mem.startsWith(u8, opt, "-Xmn")) {
            cfg.vm.nursery = parseSize(opt[4..]) orelse return error.BadOption;
        } else if (std.mem.eql(u8, opt, "-XX:-UseGenerationalGC")) {
            cfg.vm.nursery = 0;
        } else if (std.mem.eql(u8, opt, "-XX:+UseGenerationalGC")) {
            cfg.vm.nursery = null;
        } else if (std.mem.eql(u8, opt, "-XX:+VerifyBeforeGC")) {
            cfg.verify_gc = true;
        } else if (std.mem.eql(u8, opt, "-verbose:gc")) {
            cfg.verbose_gc = true;
        } else if (std.mem.eql(u8, opt, "-verbose:class")) {
            cfg.verbose_class = true;
        } else if (std.mem.eql(u8, opt, "-Xprof")) {
            cfg.prof = true;
        } else if (std.mem.startsWith(u8, opt, "-Xbootclasspath:")) {
            cfg.rt_path = opt["-Xbootclasspath:".len..];
        } else if (std.mem.startsWith(u8, opt, "-D")) {
            const kv = opt[2..];
            const eq = std.mem.findScalar(u8, kv, '=');
            const key = if (eq) |e| kv[0..e] else kv;
            const value = if (eq) |e| kv[e + 1 ..] else "";
            if (std.mem.eql(u8, key, "java.class.path")) {
                cfg.class_path = value;
            } else if (std.mem.eql(u8, key, "sun.boot.class.path")) {
                cfg.rt_path = value;
            } else {
                try cfg.props.append(arena, .{ key, value });
            }
        } else return false;
        return true;
    }
};

fn parseSize(s: []const u8) ?usize {
    if (s.len == 0) return null;
    const mult: usize = switch (std.ascii.toLower(s[s.len - 1])) {
        'k' => 1 << 10,
        'm' => 1 << 20,
        'g' => 1 << 30,
        else => 1,
    };
    const digits = if (mult == 1) s else s[0 .. s.len - 1];
    return (std.fmt.parseInt(usize, digits, 10) catch return null) * mult;
}

/// Create a VM for `cfg`. `rt` is the boot class path: the Java 8
/// runtime jar, possibly with more ':'-separated entries. The application
/// class path is loaded by the JDK's own AppClassLoader.
pub fn createVm(gpa: Allocator, meta: Allocator, io: Io, cfg: *const Config, rt_arg: []const u8) !*Vm {
    const rt = try bootClassPath(meta, io, rt_arg);
    const vm = try Vm.create(gpa, meta, io, cfg.vm);
    errdefer vm.destroy();
    vm.heap.verbose = cfg.verbose_gc;
    vm.heap.verify = cfg.verify_gc;
    vm.verbose_class = cfg.verbose_class;
    if (cfg.prof) @import("prof.zig").start(vm);
    vm.main_class_path = cfg.class_path;
    vm.boot_class_path = rt;
    vm.user_props = cfg.props.items;
    vm.installSignalHandlers();
    vm.start_ms = @intCast(@divFloor(std.Io.Timestamp.now(io, .real).toNanoseconds(), std.time.ns_per_ms));
    const first = if (std.mem.findScalar(u8, rt, ':')) |c| rt[0..c] else rt;
    // A JRE keeps rt.jar in <java.home>/lib.
    vm.java_home = std.fs.path.dirname(std.fs.path.dirname(first) orelse ".") orelse ".";
    vm.ext_dirs = try std.fs.path.join(meta, &.{ vm.java_home, "lib", "ext" });
    vm.class_path.addPath(rt) catch |err| {
        std.debug.print("Error: cannot open Java 8 runtime '{s}': {t}\n", .{ rt, err });
        return error.NoRuntime;
    };
    return vm;
}

/// A lone `.../lib/rt.jar` stands for the JRE's whole boot class path, as
/// HotSpot builds it from java.home: the jars of lib/ that exist, in order.
fn bootClassPath(arena: Allocator, io: Io, rt: []const u8) ![]const u8 {
    if (std.mem.findScalar(u8, rt, ':') != null or !std.mem.eql(u8, std.fs.path.basename(rt), "rt.jar")) return rt;
    const lib = std.fs.path.dirname(rt) orelse ".";
    var out: std.ArrayList(u8) = .empty;
    for ([_][]const u8{ "resources.jar", "rt.jar", "sunrsasign.jar", "jsse.jar", "jce.jar", "charsets.jar", "jfr.jar" }) |name| {
        const path = try std.fs.path.join(arena, &.{ lib, name });
        if (!std.mem.eql(u8, name, "rt.jar")) {
            std.Io.Dir.cwd().access(io, path, .{}) catch continue;
        }
        if (out.items.len > 0) try out.append(arena, ':');
        try out.appendSlice(arena, path);
    }
    return out.items;
}

/// Create the initial thread and run System.initializeSystemClass, the
/// same steps HotSpot performs before handing control to the launcher.
pub fn boot(vm: *Vm) Vm.Error!void {
    const t = &vm.thread;
    for ([_][]const u8{ "java/lang/Object", "java/lang/String", "java/lang/Class", "[C", "java/lang/Throwable" }) |name| {
        _ = try vm.loadOrThrow(t, try vm.intern(name));
    }
    vm.wk.class = vm.findLoaded(0, vm.names.class).?;
    for ([_][]const u8{ "java/lang/Object", "java/lang/String", "java/lang/System", "java/lang/Class" }) |name| {
        try vm.initClass(t, try vm.loadOrThrow(t, try vm.intern(name)));
    }

    const thread_group = try vm.loadOrThrow(t, try vm.intern("java/lang/ThreadGroup"));
    const thread = try vm.loadOrThrow(t, try vm.intern("java/lang/Thread"));
    try vm.initClass(t, thread_group);
    try vm.initClass(t, thread);

    // The "system" group (private no-arg constructor).
    vm.roots.system_group = try vm.newObject(t, thread_group);
    _ = try vm.call(t, vm.findDeclaredMethod(thread_group, vm.names.init, vm.names.void_desc).?, &.{.{ .ref = vm.roots.system_group }});

    // The main Thread object must exist before any Java code asks for
    // Thread.currentThread(), including its own constructor.
    try @import("threads.zig").attach(vm, t, try vm.newObject(t, thread));
    vm.heap.set(u32, t.java_thread, try vm.fieldOffset("java/lang/Thread", "priority", "I"), 5);
    vm.heap.setRef(t.java_thread, try vm.fieldOffset("java/lang/Thread", "group", "Ljava/lang/ThreadGroup;"), vm.roots.system_group);

    vm.roots.main_group = try vm.newObject(t, thread_group);
    const tg_ctor = vm.findDeclaredMethod(thread_group, vm.names.init, try vm.intern("(Ljava/lang/ThreadGroup;Ljava/lang/String;)V")).?;
    const main_name = try vm.newString(t, "main");
    _ = try vm.call(t, tg_ctor, &.{ .{ .ref = vm.roots.main_group }, .{ .ref = vm.roots.system_group }, .{ .ref = main_name } });

    const t_ctor = vm.findDeclaredMethod(thread, vm.names.init, try vm.intern("(Ljava/lang/ThreadGroup;Ljava/lang/String;)V")).?;
    const main_name2 = try vm.newString(t, "main");
    _ = try vm.call(t, t_ctor, &.{ .{ .ref = t.java_thread }, .{ .ref = vm.roots.main_group }, .{ .ref = main_name2 } });

    _ = try vm.callStatic(t, "java/lang/System", "initializeSystemClass", "()V", &.{});

    // Preallocate the error thrown when the heap is exhausted.
    const oom = try vm.loadOrThrow(t, try vm.intern("java/lang/OutOfMemoryError"));
    try vm.initClass(t, oom);
    const obj = try vm.newObject(t, oom);
    const h = try vm.pushHandle(obj);
    defer vm.popHandles(h);
    const msg = try vm.newString(t, "Java heap space");
    _ = try vm.call(t, vm.findMethod(oom, vm.names.init, vm.names.string_ctor_desc).?, &.{ .{ .ref = vm.handle(h) }, .{ .ref = msg } });
    vm.roots.oom_error = vm.handle(h);
}

/// Run `main(String[])` of `main_class` ("pkg.Main"), or of the main class
/// of jar file `main_class` when `jar`, the way the java launcher does:
/// LauncherHelper.checkAndLoadMain loads it through the system class
/// loader and reports a missing class or `main` itself.
/// Returns the process exit status.
pub fn runMain(vm: *Vm, main_class: []const u8, jar: bool, program_args: []const []const u8) Vm.Error!u8 {
    const t = &vm.thread;
    const result: Vm.Error!void = blk: {
        const what = vm.newString(t, main_class) catch |e| break :blk e;
        const LM_CLASS = 1;
        const LM_JAR = 2;
        const cls: Ref = .from(@truncate(vm.callStatic(t, "sun/launcher/LauncherHelper", "checkAndLoadMain", "(ZILjava/lang/String;)Ljava/lang/Class;", &.{
            .{ .int = 1 }, .{ .int = if (jar) LM_JAR else LM_CLASS }, .{ .ref = what },
        }) catch |e| break :blk e));
        const cid = vm.classFromMirror(cls);
        const m = vm.findDeclaredMethod(cid, vm.names.main, vm.names.main_desc) orelse break :blk error.InternalError;

        const sa = vm.loadClassByName("[Ljava/lang/String;") catch break :blk error.InternalError;
        const arr = vm.newArray(t, sa, @intCast(program_args.len)) catch |e| break :blk e;
        const h = vm.pushHandle(arr) catch |e| break :blk e;
        defer vm.popHandles(h);
        for (program_args, 0..) |a, k| {
            const s = vm.newString(t, a) catch |e| break :blk e;
            vm.heap.arraySetRef(vm.handle(h), k, s.raw());
        }
        vm.initClass(t, cid) catch |e| break :blk e;
        _ = vm.call(t, m, &.{.{ .ref = vm.handle(h) }}) catch |e| break :blk e;
    };
    var status: u8 = 0;
    result catch |err| switch (err) {
        error.JavaThrow => {
            try dispatchUncaught(vm);
            status = 1;
        },
        else => |e| return e,
    };
    // Like the launcher's DestroyJavaVM: the VM lives on while non-daemon
    // threads run.
    @import("threads.zig").waitForNonDaemon(vm, t);
    return status;
}

/// Hand the pending exception to the current thread's uncaught exception
/// handler, which prints `Exception in thread "main" ...` and the trace.
pub fn dispatchUncaught(vm: *Vm) Vm.Error!void {
    const t = &vm.thread;
    if (t.exception == .null) return;
    const exc = try vm.pushHandle(t.exception);
    defer vm.popHandles(exc);
    t.exception = .null;
    _ = vm.callVirtual(t, t.java_thread, "dispatchUncaughtException", "(Ljava/lang/Throwable;)V", &.{
        .{ .ref = t.java_thread }, .{ .ref = vm.handle(exc) },
    }) catch |err| switch (err) {
        error.JavaThrow => t.exception = .null,
        else => |e| return e,
    };
}

/// Run shutdown hooks and flush System.out/err (what DestroyJavaVM does).
pub fn shutdown(vm: *Vm) void {
    const t = &vm.thread;
    t.exception = .null;
    _ = vm.callStatic(t, "java/lang/Shutdown", "shutdown", "()V", &.{}) catch {};
    for ([_][]const u8{ "out", "err" }) |name| {
        const s: Ref = .from(vm.getStatic(t, "java/lang/System", name, "Ljava/io/PrintStream;") catch continue);
        if (s != .null) _ = vm.callVirtual(t, s, "flush", "()V", &.{.{ .ref = s }}) catch {};
    }
    t.exception = .null;
}

/// Print a VM-internal failure (an exception escaping boot, or a Zig error).
pub fn reportFatal(vm: *Vm, what: []const u8, err: anyerror) void {
    if (err == error.JavaThrow and vm.thread.exception != .null) {
        const exc = vm.thread.exception;
        std.debug.print("{s}: uncaught {f}", .{ what, interp.dotted(vm, vm.heap.classOf(exc)) });
        const msg_off = vm.fieldOffset("java/lang/Throwable", "detailMessage", "Ljava/lang/String;") catch 0;
        if (msg_off != 0) {
            const msg = vm.heap.getRef(exc, msg_off);
            if (msg != .null) {
                if (vm.stringToUtf8(vm.gpa, msg, false)) |text| {
                    defer vm.gpa.free(text);
                    std.debug.print(": {s}", .{text});
                } else |_| {}
            }
        }
        std.debug.print("\n", .{});
        const bt = vm.heap.getRef(exc, vm.wk.throwable_backtrace);
        if (bt != .null) {
            const data = vm.heap.arrayData(u32, bt);
            var k: usize = 0;
            while (k + 1 < data.len) : (k += 2) {
                const m = vm.methods.items[data[k]];
                std.debug.print("\tat {s}.{s} (line {d})\n", .{ vm.str(vm.class(m.class).name), vm.str(m.name), vm.lineFor(m, data[k + 1]) });
            }
        }
    } else {
        std.debug.print("{s}: {t}\n", .{ what, err });
    }
}

pub fn printMemoryReport(vm: *Vm, meta_bytes: usize) void {
    std.debug.print(
        \\[memory: heap {d}K live+garbage after {d} minor + {d} full GCs | {d} classes, {d} methods, metadata {d}K |
        \\ string pool {d}K | {d} java.lang.String literals interned]
        \\[GC time: minor {d} ms, full {d} ms]
        \\
    , .{
        vm.heap.top * 4 / 1024, vm.heap.minor_count, vm.heap.gc_count,
        vm.classes.items.len,   vm.methods.items.len,
        meta_bytes / 1024,      vm.strings.bytesUsed() / 1024,
        vm.interned.items.len,
        vm.heap.minor_ns / 1_000_000, vm.heap.full_ns / 1_000_000,
    });
}
