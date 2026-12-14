//! invokedynamic, as used by Java 8 javac: lambdas and method references
//! bootstrapped through java.lang.invoke.LambdaMetafactory.
//!
//! Instead of running the real metafactory (which spins classes with ASM
//! through the MethodHandle machinery), the VM builds a tiny synthetic class
//! per call site: it implements the functional interface, holds the captured
//! values as packed instance fields, and its single interface method is a
//! native trampoline that calls the implementation method, boxing/unboxing
//! where the erased interface signature and the implementation differ.
const std = @import("std");
const Vm = @import("Vm.zig");
const types = @import("types.zig");
const interp = @import("interp.zig");
const natives = @import("natives.zig");
const Ref = types.Ref;
const ClassId = types.ClassId;
const Kind = types.Kind;
const Thread = Vm.Thread;
const Error = Vm.Error;
const StringPool = @import("StringPool.zig");
const Str = StringPool.Str;

/// Reference kinds (JVMS §5.4.3.5).
const RefKind = enum(u8) {
    get_field = 1,
    get_static = 2,
    put_field = 3,
    put_static = 4,
    invoke_virtual = 5,
    invoke_static = 6,
    invoke_special = 7,
    new_invoke_special = 8,
    invoke_interface = 9,
    _,
};

pub const Lambda = struct {
    impl: *Vm.Method,
    kind: RefKind,
    /// Descriptor of the interface method as implemented (erased SAM type).
    sam_desc: Str,
    captured: []const Captured,
};

const Captured = struct { kind: Kind, offset: u32 };

/// Executes invokedynamic at a call site whose operands end at `sp`.
/// Returns the new stack pointer.
pub fn invokeDynamic(vm: *Vm, t: *Thread, cls: *Vm.Class, idx: u16, sp: u32) Error!u32 {
    const cp = &cls.cp;
    const lambda_class: ClassId = if (cp.tag(idx) == .class_resolved)
        .from(cp.data(idx))
    else blk: {
        const id = try link(vm, t, cls, idx);
        // Reuse the "resolved class" tag: an indy entry's payload becomes
        // the synthetic class id once linked.
        cp.set(idx, .class_resolved, id.raw());
        break :blk id;
    };
    const info = vm.lambdas.get(lambda_class).?;
    var nslots: u32 = 0;
    for (info.captured) |c| nslots += c.kind.slots();
    const base = sp - nslots;
    const obj = try vm.newObject(t, lambda_class);
    var slot = base;
    for (info.captured) |c| {
        switch (c.kind) {
            .long, .double => {
                vm.heap.set(u64, obj, c.offset, interp.getLong(t, slot));
                slot += 2;
            },
            else => {
                vm.heap.set(u32, obj, c.offset, t.slots[slot]);
                if (c.kind == .ref) vm.heap.barrier(obj, .from(t.slots[slot]));
                slot += 1;
            },
        }
    }
    t.slots[base] = obj.raw();
    t.tags[base] = 1;
    return base + 1;
}

fn link(vm: *Vm, t: *Thread, cls: *Vm.Class, idx: u16) Error!ClassId {
    const cp = &cls.cp;
    const bsm_index = cp.hi16(idx);
    const nat = cp.lo16(idx);
    const sam_name = cp.utf8(cp.hi16(nat));
    const factory_desc = vm.str(cp.utf8(cp.lo16(nat)));
    if (bsm_index >= cls.bootstrap_methods.len) return error.InternalError;
    const bsm = cls.bootstrap_methods[bsm_index];

    // The bootstrap method must be LambdaMetafactory.metafactory/altMetafactory.
    const bsm_ref = cp.lo16(bsm.method_ref);
    const bsm_member = try vm.memberInfo(cls, bsm_ref);
    const bsm_owner = vm.str(bsm_member.owner_name);
    if (!std.mem.eql(u8, bsm_owner, "java/lang/invoke/LambdaMetafactory") or bsm.args.len < 3) {
        return vm.throwFmt(t, "java/lang/BootstrapMethodError", "unsupported bootstrap method {s}.{s}", .{ bsm_owner, vm.str(bsm_member.name) });
    }
    const sam_desc: Str = @fromBackingInt(@intCast(cp.data(bsm.args[0]))); // MethodType
    const impl_handle = bsm.args[1]; // MethodHandle
    const kind: RefKind = @fromBackingInt(@intCast(@as(u8, @truncate(cp.data(impl_handle) >> 16))));
    const impl = try vm.resolveMethod(t, cls, @truncate(cp.data(impl_handle)));

    // Resolving the call site's MethodType/MethodHandle constants loads
    // every class their descriptors name (JVMS §5.4.3.5), in this order.
    // Code depends on it: a class can be loaded here, before a class-file
    // transformer that needs it runs.
    try loadDescClasses(vm, t, cls.loader, factory_desc);
    try loadDescClasses(vm, t, cls.loader, vm.str(sam_desc));
    try loadDescClasses(vm, t, cls.loader, vm.str(impl.desc));
    if (cp.tag(bsm.args[2]) == .method_type) {
        try loadDescClasses(vm, t, cls.loader, vm.str(@fromBackingInt(@intCast(cp.data(bsm.args[2])))));
    }

    // Interface type is the factory's return type.
    const ret_start = std.mem.findScalar(u8, factory_desc, ')').? + 1;
    const iface_desc = factory_desc[ret_start..];
    const iface = try vm.classForDesc(t, cls.loader, iface_desc);

    // Captured arguments become packed fields.
    var captured: std.ArrayList(Captured) = .empty;
    var refs: std.ArrayList(u16) = .empty;
    defer refs.deinit(vm.gpa);
    const object = vm.class(vm.wk.object);
    var offset: u32 = object.object_bytes;
    var i: usize = 1;
    while (factory_desc[i] != ')') {
        const k: Kind = .fromDesc(factory_desc[i]);
        offset = std.mem.alignForward(u32, offset, @min(@as(u32, k.bytes()), 4));
        try captured.append(vm.arena, .{ .kind = k, .offset = offset });
        if (k == .ref) try refs.append(vm.gpa, @intCast(offset));
        offset += k.bytes();
        i = Vm.skipType(factory_desc, i);
    }

    var name_buf: [512]u8 = undefined;
    vm.lambda_counter += 1;
    const name = std.fmt.bufPrint(&name_buf, "{s}$$Lambda${d}", .{ vm.str(cls.name), vm.lambda_counter }) catch return error.InternalError;

    // altMetafactory(..., int flags, [int n, Class... markers], [int n, MethodType... bridges])
    var iface_list: std.ArrayList(ClassId) = .empty;
    defer iface_list.deinit(vm.gpa);
    try iface_list.append(vm.gpa, iface);
    var descs: std.ArrayList(Str) = .empty;
    defer descs.deinit(vm.gpa);
    try descs.append(vm.gpa, sam_desc);
    if (std.mem.eql(u8, vm.str(bsm_member.name), "altMetafactory") and bsm.args.len > 3) {
        const flags = cp.data(bsm.args[3]);
        var a: usize = 4;
        if (flags & 1 != 0) try iface_list.append(vm.gpa, vm.loadClass(vm.names.serializable) catch return error.InternalError);
        if (flags & 2 != 0) {
            const n = cp.data(bsm.args[a]);
            a += 1;
            for (bsm.args[a..][0..n]) |ci| {
                const m = try vm.resolveClass(t, cls, ci);
                if (std.mem.indexOfScalar(ClassId, iface_list.items, m) == null) try iface_list.append(vm.gpa, m);
            }
            a += n;
        }
        if (flags & 4 != 0) {
            const n = cp.data(bsm.args[a]);
            a += 1;
            for (bsm.args[a..][0..n]) |mi| {
                const d: Str = @fromBackingInt(@intCast(cp.data(mi)));
                if (std.mem.indexOfScalar(Str, descs.items, d) == null) try descs.append(vm.gpa, d);
            }
        }
    }

    const c = try vm.arena.create(Vm.Class);
    const ifaces = try vm.arena.dupe(ClassId, iface_list.items);
    // Bridges share the trampoline, which decodes arguments by `sam_desc`:
    // javac only emits bridges that differ in erased reference types.
    const methods = try vm.arena.alloc(Vm.Method, descs.items.len);
    for (methods, descs.items, 0..) |*mm, d, k| {
        const sig = Vm.parseSignature(vm.str(d));
        mm.* = .{
            .name = sam_name,
            .desc = d,
            .flags = .{ .public = true, .native = true },
            .ret = sig.ret,
            .class = undefined,
            .id = @fromBackingInt(@intCast(@as(u32, @intCast(vm.methods.items.len + k)))),
            .arg_slots = sig.arg_slots + 1,
            .native = trampoline,
        };
    }
    c.* = .{
        .name = try vm.intern(name),
        .id = undefined,
        .super = vm.wk.object,
        .flags = .{ .public = true, .final = true, .synthetic = true },
        .state = .initialized,
        .kind = .instance,
        .interfaces = ifaces,
        .methods = methods,
        .object_bytes = offset,
        .object_words = (offset + 3) / 4,
        .ref_offsets = try vm.arena.dupe(u16, refs.items),
        .vtable = object.vtable,
        .loader = cls.loader,
        .source_file = cls.source_file,
    };
    try vm.linkInterfaces(c);
    const id = try vm.registerClass(c);
    for (methods) |*mm| {
        mm.class = id;
        try vm.methods.append(vm.gpa, mm);
    }
    try vm.lambdas.put(vm.gpa, id, .{
        .impl = impl,
        .kind = kind,
        .sam_desc = sam_desc,
        .captured = captured.items,
    });
    return id;
}

/// Wrapper classes are initialized up front so boxing/unboxing in the
/// trampoline cannot run class initializers mid-way.
fn trampoline(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const this: Ref = .from(args[0]);
    const info = vm.lambdas.get(vm.heap.classOf(this)).?;
    const impl = info.impl;
    const impl_desc = vm.str(impl.desc);
    const sam_desc = vm.str(info.sam_desc);

    // Gather source values: captured fields then interface arguments.
    const Src = struct { kind: Kind, bits: u64 };
    var srcs: std.ArrayList(Src) = .empty;
    defer srcs.deinit(vm.gpa);
    for (info.captured) |c| {
        const bits: u64 = switch (c.kind) {
            .long, .double => vm.heap.get(u64, this, c.offset),
            else => vm.heap.get(u32, this, c.offset),
        };
        try srcs.append(vm.gpa, .{ .kind = c.kind, .bits = bits });
    }
    var slot: usize = 1;
    var i: usize = 1;
    while (sam_desc[i] != ')') {
        const k: Kind = .fromDesc(sam_desc[i]);
        const bits: u64 = if (k.slots() == 2) (@as(u64, args[slot + 1]) << 32) | args[slot] else args[slot];
        try srcs.append(vm.gpa, .{ .kind = k, .bits = bits });
        slot += k.slots();
        i = Vm.skipType(sam_desc, i);
    }

    // Target parameter kinds: receiver (for instance impls) + declared params.
    var targets: std.ArrayList(Kind) = .empty;
    defer targets.deinit(vm.gpa);
    const has_receiver = !impl.flags.static and info.kind != .new_invoke_special;
    if (has_receiver) try targets.append(vm.gpa, .ref);
    i = 1;
    while (impl_desc[i] != ')') {
        try targets.append(vm.gpa, .fromDesc(impl_desc[i]));
        i = Vm.skipType(impl_desc, i);
    }
    if (targets.items.len != srcs.items.len) return vm.throw(t, "java/lang/IncompatibleClassChangeError", "lambda arity mismatch");

    // Boxing calls valueOf (Java code, may GC): box first, keep in handles.
    const h0: u32 = @intCast(vm.handles.items.len);
    defer vm.popHandles(h0);
    for (srcs.items) |s| {
        _ = try vm.pushHandle(if (s.kind == .ref) .from(@truncate(s.bits)) else .null);
    }
    for (srcs.items, targets.items, 0..) |s, tk, k| {
        if (s.kind != .ref and tk == .ref) {
            const boxed = try natives.boxValue(vm, t, s.kind, s.bits);
            vm.handles.items[h0 + k] = boxed;
        }
    }

    var call_args: std.ArrayList(Vm.Arg) = .empty;
    defer call_args.deinit(vm.gpa);
    var new_obj_h: ?u32 = null;
    if (info.kind == .new_invoke_special) {
        try vm.initClass(t, impl.class);
        new_obj_h = try vm.pushHandle(try vm.newObject(t, impl.class));
        try call_args.append(vm.gpa, .{ .ref = vm.handle(new_obj_h.?) });
    }
    for (srcs.items, targets.items, 0..) |s, tk, k| {
        const arg: Vm.Arg = if (tk == .ref)
            .{ .ref = vm.handles.items[h0 + k] }
        else if (s.kind == .ref) blk: {
            // Unbox by the value's own wrapper type, then widen (Integer
            // into a double parameter is allowed).
            const uk, const bits = try natives.unboxAny(vm, t, vm.handles.items[h0 + k]);
            break :blk primitiveArg(tk, widenPrimitive(uk, tk, bits));
        } else
            primitiveArg(tk, widenPrimitive(s.kind, tk, s.bits));
        try call_args.append(vm.gpa, arg);
    }

    var target = impl;
    switch (info.kind) {
        .invoke_static => try vm.initClass(t, impl.class),
        .invoke_virtual, .invoke_interface => {
            const recv = call_args.items[0].ref;
            if (recv == .null) return vm.throwNpe(t);
            target = try vm.selectVirtual(vm.heap.classOf(recv), impl);
        },
        .invoke_special, .new_invoke_special => {},
        else => return vm.throw(t, "java/lang/UnsupportedOperationException", "field method handle in lambda"),
    }
    const result = try vm.call(t, target, call_args.items);
    if (new_obj_h) |h| return vm.handle(h).raw();

    // Adapt the result to the interface's return kind.
    const ret = sig_ret(sam_desc);
    if (ret == .void) return 0;
    if (ret == .ref and target.ret != .ref) return (try natives.boxValue(vm, t, target.ret, result)).raw();
    if (ret != .ref and target.ret == .ref) {
        const uk, const bits = try natives.unboxAny(vm, t, .from(@truncate(result)));
        return widenPrimitive(uk, ret, bits);
    }
    return widenPrimitive(target.ret, ret, result);
}

/// Load the classes named in method descriptor `desc_in`.
fn loadDescClasses(vm: *Vm, t: *Thread, loader: u32, desc_in: []const u8) Error!void {
    // Loading interns names, which can move the string pool `desc_in` is in.
    const desc = try vm.gpa.dupe(u8, desc_in);
    defer vm.gpa.free(desc);
    var i: usize = 1;
    while (i < desc.len) {
        if (desc[i] == ')') {
            i += 1;
            continue;
        }
        const end = Vm.skipType(desc, i);
        var j = i;
        while (desc[j] == '[') j += 1;
        if (desc[j] == 'L') _ = try vm.classForDesc(t, loader, desc[i..end]);
        i = end;
    }
}

fn sig_ret(desc: []const u8) Kind {
    return Vm.parseSignature(desc).ret;
}

/// Primitive widening conversions allowed by LambdaMetafactory.
fn widenPrimitive(from: Kind, to: Kind, bits: u64) u64 {
    if (from == to) return bits;
    const as_i64: i64 = switch (from) {
        .long => @bitCast(bits),
        .float, .double => 0,
        else => @as(i32, @bitCast(@as(u32, @truncate(bits)))),
    };
    const as_f64: f64 = switch (from) {
        .float => @as(f32, @bitCast(@as(u32, @truncate(bits)))),
        .double => @bitCast(bits),
        else => @floatFromInt(as_i64),
    };
    return switch (to) {
        .long => @bitCast(as_i64),
        .float => @as(u32, @bitCast(@as(f32, @floatCast(as_f64)))),
        .double => @bitCast(as_f64),
        else => bits,
    };
}

fn primitiveArg(k: Kind, bits: u64) Vm.Arg {
    return switch (k) {
        .long => .{ .long = @bitCast(bits) },
        .double => .{ .double = @bitCast(bits) },
        .float => .{ .float = @bitCast(@as(u32, @truncate(bits))) },
        else => .{ .int = @bitCast(@as(u32, @truncate(bits))) },
    };
}

fn argBits(a: Vm.Arg) u64 {
    return switch (a) {
        .int => |v| @as(u32, @bitCast(v)),
        .float => |v| @as(u32, @bitCast(v)),
        .long => |v| @bitCast(v),
        .double => |v| @bitCast(v),
        .ref => |v| v.raw(),
    };
}
