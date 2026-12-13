//! -Xprof: a sampling profiler for Java methods. A sampler thread raises
//! `Pending.sample` every millisecond; the next safepoint (a backward
//! branch, call or allocation) charges the running thread's top method
//! ("self") and every distinct method on its stack ("total"). The report is
//! printed when the VM exits.
const std = @import("std");
const Vm = @import("Vm.zig");
const Method = Vm.Method;

const Counts = struct { self: u32 = 0, total: u32 = 0 };

pub const Profile = struct {
    counts: std.AutoHashMapUnmanaged(*Method, Counts) = .empty,
    samples: u32 = 0,
    sampler: ?std.Thread = null,
};

pub fn start(vm: *Vm) void {
    const p = vm.gpa.create(Profile) catch return;
    p.* = .{};
    vm.prof = p;
    p.sampler = std.Thread.spawn(.{ .stack_size = 64 * 1024 }, run, .{vm}) catch null;
    if (p.sampler) |th| th.detach();
}

fn run(vm: *Vm) void {
    while (true) {
        vm.io.sleep(.fromMilliseconds(1), .awake) catch {};
        _ = vm.pending.fetchOr(Vm.Pending.sample, .monotonic);
    }
}

/// At a safepoint, holding the VM lock.
pub fn sample(vm: *Vm, t: *Vm.Thread) void {
    const p = vm.prof orelse return;
    const frames = t.frames.items;
    if (frames.len == 0) return;
    p.samples += 1;
    for (frames, 0..) |f, i| {
        // Count each method once per sample however deep it recurses.
        const seen = for (frames[i + 1 ..]) |g| {
            if (g.method == f.method) break true;
        } else false;
        const gop = p.counts.getOrPut(vm.gpa, f.method) catch return;
        if (!gop.found_existing) gop.value_ptr.* = .{};
        if (!seen) gop.value_ptr.total += 1;
        if (i == frames.len - 1) gop.value_ptr.self += 1;
    }
}

pub fn report(vm: *Vm) void {
    const p = vm.prof orelse return;
    const Row = struct { m: *Method, c: Counts };
    var rows: std.ArrayList(Row) = .empty;
    defer rows.deinit(vm.gpa);
    var it = p.counts.iterator();
    while (it.next()) |e| rows.append(vm.gpa, .{ .m = e.key_ptr.*, .c = e.value_ptr.* }) catch return;
    const n: f64 = @floatFromInt(@max(p.samples, 1));
    inline for (.{ "self", "total" }) |field| {
        std.mem.sort(Row, rows.items, {}, struct {
            fn lt(_: void, a: Row, b: Row) bool {
                return @field(a.c, field) > @field(b.c, field);
            }
        }.lt);
        std.debug.print("\n-Xprof: {d} samples, top methods by {s} time\n", .{ p.samples, field });
        for (rows.items[0..@min(rows.items.len, 40)]) |r| {
            std.debug.print("{d:6.1}% {d:6.1}%  {s}.{s}{s}\n", .{
                @as(f64, @floatFromInt(r.c.self)) * 100 / n,
                @as(f64, @floatFromInt(r.c.total)) * 100 / n,
                vm.str(vm.class(r.m.class).name), vm.str(r.m.name), vm.str(r.m.desc),
            });
        }
    }
}
