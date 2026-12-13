//! The `jvm8` command line launcher (a static executable).
const std = @import("std");
const launch = @import("launch.zig");

/// No per-thread alternate signal stack: std's default is a 256 KB
/// thread-local, zero-filled at every thread start and resident in each of
/// a server's dozens of threads. Native stack overflow is caught by the
/// interpreter's own guard instead (see `Thread.native_limit`).
pub const std_options: std.Options = .{ .signal_stack_size = null };

const usage =
    \\Usage: jvm8 [options] <main-class> [args...]
    \\       jvm8 [options] -jar <jarfile> [args...]
    \\
    \\Options:
    \\  -cp, -classpath <path>  ':'-separated directories and jars (default: .)
    \\  -rt <path>              rt.jar of a Java 8 runtime (default: <exe>/../../jre/lib/rt.jar)
    \\  -D<name>=<value>        set a system property
    \\  -Xmx<size>              maximum heap, e.g. 64m, 1g (default 256m)
    \\  -Xms<size>              heap size that triggers the first GC (default 8m)
    \\  -Xss<size>              interpreter stack size in bytes
    \\  -verbose:gc             report every collection and a final memory summary
    \\  -verbose:class          report every loaded class
    \\
;

pub fn main(init: std.process.Init) !u8 {
    const gpa = init.gpa;
    const io = init.io;
    const arena = init.arena.allocator();
    const args = try init.minimal.args.toSlice(arena);

    var cfg: launch.Config = .{};
    var i: usize = 1;
    while (i < args.len and args[i].len > 0 and args[i][0] == '-') : (i += 1) {
        const a = args[i];
        if (std.mem.eql(u8, a, "-cp") or std.mem.eql(u8, a, "-classpath")) {
            i += 1;
            if (i >= args.len) return fail(usage);
            cfg.class_path = args[i];
        } else if (std.mem.eql(u8, a, "-jar")) {
            // Like java: the jar is the whole class path; options end here.
            i += 1;
            if (i >= args.len) return fail(usage);
            cfg.jar = true;
            cfg.class_path = args[i];
            break;
        } else if (std.mem.eql(u8, a, "-rt")) {
            i += 1;
            if (i >= args.len) return fail(usage);
            cfg.rt_path = args[i];
        } else if (std.mem.eql(u8, a, "-h") or std.mem.eql(u8, a, "-help") or std.mem.eql(u8, a, "--help")) {
            std.debug.print("{s}", .{usage});
            return 0;
        } else if (!(cfg.apply(arena, a) catch return fail("bad option value\n"))) {
            std.debug.print("unknown option {s}\n", .{a});
            return fail(usage);
        }
    }
    if (i >= args.len) return fail(usage);
    // The VM runs on its own thread: the process's main stack is limited
    // by `ulimit -s`, and nested interpreter entries (class loading through
    // Java class loaders, initializers, reflection) need a deep native stack.
    var status: u8 = 1;
    const vm_thread = std.Thread.spawn(.{ .stack_size = main_stack }, runVm, .{ gpa, io, arena, &cfg, args[i..], &status }) catch
        return fail("cannot create the main thread\n");
    vm_thread.join();
    return status;
}

/// Reserved native stack of the Java main thread; committed only as used.
const main_stack = 1024 * 1024 * 1024;

fn runVm(gpa: std.mem.Allocator, io: std.Io, arena: std.mem.Allocator, cfg_in: *launch.Config, rest: []const [:0]const u8, out: *u8) void {
    out.* = runVmInner(gpa, io, arena, cfg_in, rest) catch 1;
}

fn runVmInner(gpa: std.mem.Allocator, io: std.Io, arena: std.mem.Allocator, cfg_in: *launch.Config, rest: []const [:0]const u8) !u8 {
    const cfg = cfg_in.*;
    const main_class = rest[0];
    const program_args = rest[1..];

    const rt = cfg.rt_path orelse blk: {
        const exe_dir = std.process.executableDirPathAlloc(io, arena) catch break :blk "jre/lib/rt.jar";
        break :blk try std.fs.path.join(arena, &.{ exe_dir, "..", "..", "jre", "lib", "rt.jar" });
    };

    // Class metadata is never freed individually: keep it in an arena so it
    // carries no per-allocation overhead.
    var meta_arena: std.heap.ArenaAllocator = .init(gpa);
    defer meta_arena.deinit();

    const vm = launch.createVm(gpa, meta_arena.allocator(), io, &cfg, rt) catch return 1;
    defer vm.destroy();
    vm.thread.setNativeStack(main_stack);

    launch.boot(vm) catch |err| {
        launch.reportFatal(vm, "VM initialization failed", err);
        return 1;
    };
    const status = launch.runMain(vm, main_class, cfg.jar, program_args) catch |err| {
        launch.reportFatal(vm, "fatal error", err);
        return 1;
    };
    launch.shutdown(vm);
    @import("prof.zig").report(vm);
    if (cfg.verbose_gc) launch.printMemoryReport(vm, meta_arena.queryCapacity());
    // Daemon threads may still run: end the process without tearing the VM
    // down under them, as HotSpot does.
    if (vm.ticker != null or vm.threads.items.len > 1) std.process.exit(vm.exit_status orelse status);
    return vm.exit_status orelse status;
}

fn fail(msg: []const u8) u8 {
    std.debug.print("{s}", .{msg});
    return 1;
}

test {
    _ = @import("StringPool.zig");
    _ = @import("classfile.zig");
    _ = @import("types.zig");
    _ = @import("inflate.zig");
    _ = @import("natives_zip.zig");
}
