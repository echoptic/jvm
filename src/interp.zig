//! The bytecode interpreter.
//!
//! All frames share one array of u32 slots. Long and double occupy two
//! slots (low word first), exactly as the JVMS models them. A callee's locals
//! start at the caller's outgoing arguments, so calls copy nothing.
//! A parallel tag array (a byte per slot) marks which slots hold references
//! so the moving GC can find and update every root precisely.
//!
//! Garbage collection happens only at safepoints (allocation and invoke
//! instructions), so any Zig code between safepoints may hold raw `Ref`s.
const std = @import("std");
const Vm = @import("Vm.zig");
const types = @import("types.zig");
const Ref = types.Ref;
const Kind = types.Kind;
const Thread = Vm.Thread;
const Method = Vm.Method;
const Frame = Vm.Frame;
const Error = Vm.Error;
const Heap = @import("Heap.zig");
const threads = @import("threads.zig");

// ------------------------------------------------------------ slot helpers

// `t` is a *Thread, or the interpreter's `Regs` (the same two slices held
// in locals, so that they stay in registers).

pub inline fn putLong(t: anytype, i: u32, v: u64) void {
    t.slots[i] = @truncate(v);
    t.slots[i + 1] = @truncate(v >> 32);
    t.tags[i] = 0;
    t.tags[i + 1] = 0;
}

pub inline fn getLong(t: anytype, i: u32) u64 {
    return (@as(u64, t.slots[i + 1]) << 32) | t.slots[i];
}

inline fn putInt(t: anytype, i: u32, v: u32) void {
    t.slots[i] = v;
    t.tags[i] = 0;
}

inline fn putRef(t: anytype, i: u32, r: Ref) void {
    t.slots[i] = r.raw();
    t.tags[i] = 1;
}

inline fn copySlot(t: anytype, dst: u32, src: u32) void {
    t.slots[dst] = t.slots[src];
    t.tags[dst] = t.tags[src];
}

const Regs = struct {
    slots: [*]u32,
    tags: [*]u8,
};

inline fn readI16(code: []const u8, at: u32) i16 {
    return std.mem.readInt(i16, code[at..][0..2], .big);
}
inline fn readU16(code: []const u8, at: u32) u16 {
    return std.mem.readInt(u16, code[at..][0..2], .big);
}
inline fn readI32(code: []const u8, at: u32) i32 {
    return std.mem.readInt(i32, code[at..][0..4], .big);
}

inline fn readI16p(p: [*]const u8) i16 {
    return std.mem.readInt(i16, p[0..2], .big);
}
inline fn readU16p(p: [*]const u8) u16 {
    return std.mem.readInt(u16, p[0..2], .big);
}
inline fn readI32p(p: [*]const u8) i32 {
    return std.mem.readInt(i32, p[0..4], .big);
}
/// The bytecode index of `ip` within `code`.
inline fn pcOf(code: []const u8, ip: [*]const u8) u32 {
    return @intCast(ip - code.ptr);
}
/// A branch: `ip` moved by a signed offset.
inline fn jump(ip: [*]u8, off: i32) [*]u8 {
    return @ptrFromInt(@intFromPtr(ip) +% @as(usize, @bitCast(@as(isize, off))));
}

inline fn f32of(v: u32) f32 {
    return @bitCast(v);
}
inline fn f64of(v: u64) f64 {
    return @bitCast(v);
}
inline fn bits32(v: f32) u32 {
    return @bitCast(v);
}
inline fn bits64(v: f64) u64 {
    return @bitCast(v);
}
inline fn i32of(v: u32) i32 {
    return @bitCast(v);
}
inline fn u32of(v: i32) u32 {
    return @bitCast(v);
}

fn floatToInt(comptime I: type, x: f64) I {
    if (std.math.isNan(x)) return 0;
    if (x >= @as(f64, @floatFromInt(std.math.maxInt(I)))) return std.math.maxInt(I);
    if (x <= @as(f64, @floatFromInt(std.math.minInt(I)))) return std.math.minInt(I);
    return @intFromFloat(x);
}

fn fcmp(a: f64, b: f64, nan_result: i32) i32 {
    if (std.math.isNan(a) or std.math.isNan(b)) return nan_result;
    if (a < b) return -1;
    if (a > b) return 1;
    return 0;
}

// ------------------------------------------------------------ frames

/// pushFrame's common case, inlined into the call path: room on the slot
/// stack and in the frame list, not synchronized.
inline fn pushFrameFast(vm: *Vm, t: *Thread, m: *Method, locals: u32, ret: [*]u8) Error!void {
    const need = @as(u64, locals) + m.max_locals + m.max_stack + 4;
    if (need > t.slots.len - Thread.stack_reserve or t.frames.items.len == t.frames.capacity or m.flags.synchronized)
        return pushFrameRet(vm, t, m, locals, ret);
    // Locals past the arguments may hold stale reference tags; there are
    // usually only a few, so a plain loop beats a memset call.
    var i = locals + m.arg_slots;
    while (i < locals + m.max_locals) : (i += 1) t.tags[i] = 0;
    t.frames.appendAssumeCapacity(.{ .method = m, .pc = 0, .locals = locals, .sp = locals + m.max_locals, .ret = ret });
}

fn pushFrameRet(vm: *Vm, t: *Thread, m: *Method, locals: u32, ret: [*]u8) Error!void {
    try pushFrame(vm, t, m, locals);
    t.frames.items[t.frames.items.len - 1].ret = ret;
}

fn pushFrame(vm: *Vm, t: *Thread, m: *Method, locals: u32) Error!void {
    const need = @as(u64, locals) + m.max_locals + m.max_stack + 4;
    // The last `stack_reserve` slots are only usable while constructing the
    // StackOverflowError itself (HotSpot's "yellow zone").
    const limit = if (t.in_overflow) t.slots.len else t.slots.len - Thread.stack_reserve;
    if (need > limit) {
        if (t.in_overflow) return error.InternalError;
        t.in_overflow = true;
        defer t.in_overflow = false;
        return vm.throw(t, "java/lang/StackOverflowError", null);
    }
    // Locals past the arguments may hold stale reference tags.
    @memset(t.tags[locals + m.arg_slots .. locals + m.max_locals], 0);
    if (t.frames.items.len == t.frames.capacity) try t.frames.ensureUnusedCapacity(vm.gpa, 1);
    t.frames.appendAssumeCapacity(.{ .method = m, .pc = 0, .locals = locals, .sp = locals + m.max_locals });
    if (m.flags.synchronized) try lockFrame(vm, t, m, locals);
}

/// Enter the monitor of a synchronized method: `this`, or the class mirror.
fn lockFrame(vm: *Vm, t: *Thread, m: *Method, locals: u32) Error!void {
    const f = &t.frames.items[t.frames.items.len - 1];
    f.lock = if (m.flags.static) try vm.mirror(t, m.class) else .from(t.slots[locals]);
    // The frame list does not grow while this thread blocks in enter.
    try threads.enter(vm, t, @ptrCast(&t.frames.items[t.frames.items.len - 1].lock));
}

/// Store a method result at slot `at` according to its return kind.
inline fn pushResult(t: anytype, at: u32, ret: Kind, v: u64) void {
    switch (ret) {
        .void => {},
        .long, .double => putLong(t, at, v),
        .ref => putRef(t, at, .from(@truncate(v))),
        else => putInt(t, at, @truncate(v)),
    }
}

fn callNative(vm: *Vm, t: *Thread, m: *Method, base: u32) Error!u64 {
    const native = m.native orelse {
        return vm.throwFmt(t, "java/lang/UnsatisfiedLinkError", "{s}.{s}{s}", .{
            vm.str(vm.class(m.class).name), vm.str(m.name), vm.str(m.desc),
        });
    };
    try t.frames.append(vm.gpa, .{ .method = m, .pc = 0, .locals = base, .sp = base + m.arg_slots });
    defer _ = t.frames.pop();
    if (m.flags.synchronized) {
        lockFrame(vm, t, m, base) catch |e| {
            t.frames.items[t.frames.items.len - 1].lock = .null;
            return e;
        };
    }
    defer if (m.flags.synchronized) {
        const lock = t.frames.items[t.frames.items.len - 1].lock;
        if (lock != .null) {
            const exc = t.exception;
            threads.exit(vm, t, lock) catch {};
            t.exception = exc;
        }
    };
    return native(vm, t, t.slots[base..][0..m.arg_slots]);
}

/// Run `m` whose arguments are already in slots `base..`. Used by `Vm.call`.
pub fn invokeFromNative(vm: *Vm, t: *Thread, m: *Method, base: u32) Error!u64 {
    if (m.native != null or m.flags.native) return callNative(vm, t, m, base);
    if (m.flags.abstract) return vm.throwFmt(t, "java/lang/AbstractMethodError", "{s}", .{vm.str(m.name)});
    // Each nested `run` costs native stack (class initializers, reflection,
    // class loading by Java loaders): fail like deep Java recursion does.
    if (@frameAddress() < t.native_limit and !t.in_overflow) {
        t.in_overflow = true;
        defer t.in_overflow = false;
        return vm.throw(t, "java/lang/StackOverflowError", null);
    }
    const depth = t.frames.items.len;
    // A placeholder frame marks where Zig re-entered so that `run` stops
    // here and the slots above `base` stay protected.
    try pushFrame(vm, t, m, base);
    run(vm, t, depth) catch |err| {
        t.frames.shrinkRetainingCapacity(depth);
        return err;
    };
    return switch (m.ret) {
        .void => 0,
        .long, .double => getLong(t, base),
        else => t.slots[base],
    };
}

/// Execute until the frame stack drops back to `base_depth`.
pub fn run(vm: *Vm, t: *Thread, base_depth: usize) Error!void {
    while (t.frames.items.len > base_depth) {
        interpret(vm, t, base_depth) catch |err| switch (err) {
            error.JavaThrow => if (!try unwind(vm, t, base_depth)) return error.JavaThrow,
            else => return err,
        };
    }
}

/// Find a handler for `t.exception`, popping frames down to `base_depth`.
fn unwind(vm: *Vm, t: *Thread, base_depth: usize) Error!bool {
    const exc = t.exception;
    std.debug.assert(exc != .null);
    const exc_class = vm.heap.classOf(exc);
    while (t.frames.items.len > base_depth) {
        const f = &t.frames.items[t.frames.items.len - 1];
        const m = f.method;
        for (vm.cold(m).handlers) |h| {
            if (f.pc < h.start_pc or f.pc >= h.end_pc) continue;
            if (h.catch_type != 0) {
                const cls = vm.class(m.class);
                // Resolving may run Java code (a class loader) and so move
                // the exception: keep it in a handle meanwhile.
                const exc_h = try vm.pushHandle(t.exception);
                defer vm.popHandles(exc_h);
                const resolved = vm.resolveClass(t, cls, h.catch_type);
                t.exception = vm.handle(exc_h);
                const catch_class = resolved catch continue;
                if (!vm.isAssignable(exc_class, catch_class)) continue;
            }
            const f2 = &t.frames.items[t.frames.items.len - 1];
            f2.pc = h.handler_pc;
            f2.sp = f2.locals + m.max_locals;
            putRef(t, f2.sp, t.exception);
            f2.sp += 1;
            t.exception = .null;
            return true;
        }
        const popped = t.frames.pop().?;
        if (popped.lock != .null) {
            // Unlocking cannot fail for a balanced synchronized method; keep
            // the exception being propagated either way.
            const exc_h = try vm.pushHandle(t.exception);
            defer vm.popHandles(exc_h);
            threads.exit(vm, t, popped.lock) catch {};
            t.exception = vm.handle(exc_h);
        }
    }
    return false;
}

const InvokeKind = enum { virtual, special, static, interface };

/// Quickened field access. Opcodes 0xcb..0xfd are unused in Java 8 class
/// files (HotSpot uses them the same way). Once getfield/putfield resolves,
/// it is rewritten in place to one of these, with the field's byte offset
/// (little endian) replacing the constant pool index. Threads run under
/// the VM lock, so the 3-byte rewrite is never seen half done.
const Quick = struct {
    const get_i32 = 0xcb;
    const get_ref = 0xcc;
    const get_i64 = 0xcd;
    const get_i8 = 0xce;
    const get_u16 = 0xcf;
    const get_i16 = 0xd0;
    const put_i32 = 0xd1;
    const put_i64 = 0xd2;
    const put_u8 = 0xd3;
    const put_bool = 0xd4;
    const put_u16 = 0xd5;
    /// aload_0 fused with the quickened getfield after it (that getfield's
    /// opcode + 0x0b); the getfield itself stays in place for jumps to it.
    const a0_get_i32 = 0xd6;
    const a0_get_i16 = 0xdb;
    const a0_fuse = 0x0b;
    /// putfield of a reference (with the write barrier).
    const put_ref = 0xdc;
    /// Resolved invokes; the operand is an index into the class's inline
    /// caches (`Class.ics`), little endian.
    const invokevirtual = 0xdd;
    const invokespecial = 0xde;
    const invokestatic = 0xdf;
    const invokeinterface = 0xe0;
    /// Statics of initialized classes; the operand indexes the class's
    /// `quick_statics`, little endian.
    const getstatic_i32 = 0xe1;
    const getstatic_ref = 0xe2;
    const getstatic_i64 = 0xe3;
    const putstatic_i32 = 0xe4;
    const putstatic_i64 = 0xe5;
    /// ldc/ldc_w of an int or float, or of a resolved string.
    const ldc_i32 = 0xe6;
    const ldc_w_i32 = 0xe7;
    const ldc_str = 0xe8;
    const ldc_w_str = 0xe9;
    /// Of a resolved class; the operand indexes the class's `casts`.
    const checkcast = 0xea;
    const instanceof = 0xeb;
    /// Of an initialized class.
    const new = 0xec;
    /// lookupswitch with its operands in native byte order (its binary
    /// search reads many keys; tableswitch reads three words, and the same
    /// rewrite of it measured no faster).
    const lookupswitch = 0xed;
    /// Not in code: the dispatch target that performs a call.
    const call = 0xfe;

    fn get(k: Kind) u8 {
        return switch (k) {
            .boolean, .byte => get_i8,
            .char => get_u16,
            .short => get_i16,
            .int, .float => get_i32,
            .long, .double => get_i64,
            .ref => get_ref,
            .void => unreachable,
        };
    }

    fn put(k: Kind) u8 {
        return switch (k) {
            .boolean => put_bool,
            .byte => put_u8,
            .char, .short => put_u16,
            .int, .float => put_i32,
            .ref => put_ref,
            .long, .double => put_i64,
            .void => unreachable,
        };
    }

    /// Rewrite the instruction at `pc`; false if the offset does not fit.
    fn rewrite(code: []u8, pc: u32, op: u8, off: u32) bool {
        if (off > 0xffff) return false;
        std.mem.writeInt(u16, code[pc + 1 ..][0..2], @intCast(off), .little);
        code[pc] = op;
        return true;
    }

    inline fn offset(code: []const u8, pc: u32) u32 {
        return std.mem.readInt(u16, code[pc + 1 ..][0..2], .little);
    }

    inline fn offsetp(ip: [*]const u8) u32 {
        return std.mem.readInt(u16, ip[1..3], .little);
    }
};

/// Recognize bodies that `invoke*` can run without a frame. A getter or
/// setter is recognized once its field instruction has been quickened (by
/// a first, normal call), so classification never loads classes; until
/// then it stays `.unknown` and is looked at again on the next call.
fn classify(m: *Method) Method.Shape {
    const c = m.code;
    if (m.native != null or m.flags.native) return .native;
    if (m.flags.abstract) return .abstract;
    if (m.flags.synchronized or c.len == 0) return .normal;
    if (c.len == 1 and c[0] == 0xb1) return .empty; // return
    // A constant: iconst_m1..5 / bipush / sipush / aconst_null, then xreturn.
    if (c.len >= 2 and c.len <= 4 and m.ret != .long and m.ret != .double) {
        const ret = c[c.len - 1];
        const int_ret = ret == 0xac and m.ret != .ref;
        switch (c[0]) {
            0x02...0x08 => if (c.len == 2 and int_ret) {
                m.shape_off = @bitCast(@as(i16, @as(i8, @intCast(c[0])) - 3));
                return .constant;
            },
            0x10 => if (c.len == 3 and int_ret) {
                m.shape_off = @bitCast(@as(i16, @as(i8, @bitCast(c[1]))));
                return .constant;
            },
            0x11 => if (c.len == 4 and int_ret) {
                m.shape_off = std.mem.readInt(u16, c[1..3], .big);
                return .constant;
            },
            0x01 => if (c.len == 2 and ret == 0xb0) {
                m.shape_op = 1;
                return .constant;
            },
            0x2a => if (c.len == 2 and ret == 0xb0 and !m.flags.static) return .this,
            else => {},
        }
    }
    // Getters and setters: instance methods on `this`, and static
    // accessors (access$NNN) on their first argument, whose null case
    // runs the real method.
    const a0 = c.len > 0 and (c[0] == 0x2a or (c[0] >= Quick.a0_get_i32 and c[0] <= Quick.a0_get_i16));
    if (c.len < 5 or !a0 or (m.flags.static and m.arg_slots == 0)) return .normal;
    const ret_ok = c.len == 5 and switch (c[1]) { // getfield; xreturn
        Quick.get_i32, Quick.get_i8, Quick.get_u16, Quick.get_i16 => c[4] == 0xac or c[4] == 0xae,
        Quick.get_i64 => c[4] == 0xad or c[4] == 0xaf,
        Quick.get_ref => c[4] == 0xb0,
        0xb4 => return .unknown,
        else => false,
    };
    if (ret_ok) {
        m.shape_op = c[1];
        m.shape_off = @intCast(Quick.offset(c, 1));
        return .getter;
    }
    // aload_0; xload_1; putfield; return
    if (c.len == 6 and c[5] == 0xb1) {
        const load_ok = switch (c[2]) {
            Quick.put_i32 => c[1] == 0x1b or c[1] == 0x22, // iload_1, fload_1
            Quick.put_ref => c[1] == 0x2b, // aload_1
            Quick.put_u8, Quick.put_bool, Quick.put_u16 => c[1] == 0x1b,
            Quick.put_i64 => c[1] == 0x1f or c[1] == 0x27, // lload_1, dload_1
            0xb5 => return .unknown,
            else => false,
        };
        if (load_ok) {
            m.shape_op = c[2];
            m.shape_off = @intCast(Quick.offset(c, 2));
            return .setter;
        }
    }
    return .normal;
}

fn invokeLength(op: u8) u32 {
    return if (op == 0xb9 or op == 0xba or op == Quick.invokeinterface) 5 else 3;
}

/// Rewrite the invoke at `ip` to its quick form `op` with a new inline
/// cache entry; left alone once the class has 65536 of them.
fn quickenInvoke(vm: *Vm, cls: *Vm.Class, ip: [*]u8, op: u8, method: *Method, target: *Method, class: types.ClassId) Error!void {
    if (cls.ics.items.len > 0xffff) return;
    const idx: u16 = @intCast(cls.ics.items.len);
    try cls.ics.append(vm.gpa, .{ .method = method, .target = target, .class = class, .arg_slots = method.arg_slots });
    std.mem.writeInt(u16, ip[1..3], idx, .little);
    ip[0] = op;
}

/// Interpret the top frame until it calls, returns, or throws.
fn interpret(vm: *Vm, t: *Thread, base_depth: usize) Error!void {
    // `inline` prongs are instantiated per opcode.
    @setEvalBranchQuota(10_000);
    // The current frame's registers. Calls and returns between interpreted
    // methods switch them in place instead of leaving this function.
    var fi = t.frames.items.len - 1;
    var m = t.frames.items[fi].method;
    var cls = vm.class(m.class);
    var code = m.code;
    var lp = t.frames.items[fi].locals;
    var ip: [*]u8 = code.ptr + t.frames.items[fi].pc;
    var sp = t.frames.items[fi].sp;
    const s = t.slots;
    const rg: Regs = .{ .slots = t.slots.ptr, .tags = t.tags.ptr };
    const heap = &vm.heap;
    // The operands of `Quick.call`.
    var call_target: *Method = undefined;
    var call_base: u32 = undefined;
    var call_len: u32 = undefined;

    // Persist pc/sp before anything that may run Java code (class init,
    // exception construction, natives) or unwind.
    const sync = struct {
        inline fn f(tt: *Thread, idx: usize, p: u32, q: u32) void {
            tt.frames.items[idx].pc = p;
            tt.frames.items[idx].sp = q;
        }
    }.f;

    dispatch: switch (ip[0]) {
        0x00 => { // nop
            ip += 1;
            continue :dispatch ip[0];
        },
        0x01 => { // aconst_null
            putRef(rg, sp, .null);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x02...0x08 => |op| { // iconst_m1..iconst_5
            putInt(rg, sp, u32of(@as(i32, op) - 3));
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x09, 0x0a => |op| { // lconst_0/1
            putLong(rg, sp, op - 0x09);
            sp += 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x0b...0x0d => |op| { // fconst_0..2
            putInt(rg, sp, bits32(@floatFromInt(op - 0x0b)));
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x0e, 0x0f => |op| { // dconst_0/1
            putLong(rg, sp, bits64(@floatFromInt(op - 0x0e)));
            sp += 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x10 => { // bipush
            putInt(rg, sp, u32of(@as(i8, @bitCast(ip[1]))));
            sp += 1;
            ip += 2;
            continue :dispatch ip[0];
        },
        0x11 => { // sipush
            putInt(rg, sp, u32of(readI16p(ip + 1)));
            sp += 1;
            ip += 3;
            continue :dispatch ip[0];
        },
        0x12, 0x13 => |op| { // ldc, ldc_w
            const idx: u16 = if (op == 0x12) ip[1] else readU16p(ip + 1);
            sync(t, fi, pcOf(code, ip), sp);
            switch (cls.cp.tag(idx)) {
                .integer, .float => {
                    ip[0] = if (op == 0x12) Quick.ldc_i32 else Quick.ldc_w_i32;
                    continue :dispatch ip[0];
                },
                .string, .string_resolved => {
                    _ = try vm.resolveString(cls, idx);
                    ip[0] = if (op == 0x12) Quick.ldc_str else Quick.ldc_w_str;
                    continue :dispatch ip[0];
                },
                .class, .class_resolved => {
                    const cid = try vm.resolveClass(t, cls, idx);
                    putRef(rg, sp, try vm.mirror(t, cid));
                },
                .method_type, .method_handle, .object_resolved => putRef(rg, sp, try @import("invoke.zig").ldcObject(vm, t, cls, idx)),
                else => return error.InternalError,
            }
            sp += 1;
            ip += if (op == 0x12) 2 else 3;
            continue :dispatch ip[0];
        },
        // ---- quickened ldc/ldc_w of an int, float or resolved string
        inline Quick.ldc_i32, Quick.ldc_w_i32, Quick.ldc_str, Quick.ldc_w_str => |op| {
            const short = op == Quick.ldc_i32 or op == Quick.ldc_str;
            const idx: u16 = if (short) ip[1] else readU16p(ip + 1);
            if (op == Quick.ldc_i32 or op == Quick.ldc_w_i32)
                putInt(rg, sp, cls.cp.data(idx))
            else
                putRef(rg, sp, vm.interned.items[cls.cp.data(idx)]);
            sp += 1;
            ip += if (short) 2 else 3;
            continue :dispatch ip[0];
        },
        0x14 => { // ldc2_w
            const idx = readU16p(ip + 1);
            putLong(rg, sp, cls.cp.long(idx));
            sp += 2;
            ip += 3;
            continue :dispatch ip[0];
        },
        0x15, 0x17 => { // iload, fload
            putInt(rg, sp, s[lp + ip[1]]);
            sp += 1;
            ip += 2;
            continue :dispatch ip[0];
        },
        0x16, 0x18 => { // lload, dload
            const i = lp + ip[1];
            putLong(rg, sp, getLong(rg, i));
            sp += 2;
            ip += 2;
            continue :dispatch ip[0];
        },
        0x19 => { // aload
            copySlot(rg, sp, lp + ip[1]);
            sp += 1;
            ip += 2;
            continue :dispatch ip[0];
        },
        inline 0x1a...0x1d => |op| { // iload_n
            putInt(rg, sp, s[lp + op - 0x1a]);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x1e...0x21 => |op| { // lload_n
            putLong(rg, sp, getLong(rg, lp + op - 0x1e));
            sp += 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x22...0x25 => |op| { // fload_n
            putInt(rg, sp, s[lp + op - 0x22]);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x26...0x29 => |op| { // dload_n
            putLong(rg, sp, getLong(rg, lp + op - 0x26));
            sp += 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x2a => { // aload_0: fuse with a quickened getfield after it
            const next = ip[1];
            if (next >= Quick.get_i32 and next <= Quick.get_i16) {
                ip[0] = next + Quick.a0_fuse;
                continue :dispatch ip[0];
            }
            copySlot(rg, sp, lp);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x2b...0x2d => |op| { // aload_n
            copySlot(rg, sp, lp + op - 0x2a);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x2e...0x35 => |op| { // xaload
            const arr: Ref = .from(s[sp - 2]);
            const index = i32of(s[sp - 1]);
            const i: u32 = @bitCast(index);
            // pc/sp are persisted only on the exception paths (and before
            // aastore's type check, which may throw).
            if (arr == .null or i >= @as(u32, @bitCast(heap.arrayLength(arr)))) {
                sync(t, fi, pcOf(code, ip), sp);
                if (arr == .null) return vm.throwNpe(t);
                return vm.throwFmt(t, "java/lang/ArrayIndexOutOfBoundsException", "{d}", .{index});
            }
            sp -= 2;
            switch (op) {
                0x2e, 0x30 => putInt(rg, sp, heap.arrayData(u32, arr)[i]),
                0x2f, 0x31 => {
                    putLong(rg, sp, heap.arrayData(u64, arr)[i]);
                    sp += 1;
                },
                0x32 => putRef(rg, sp, .from(heap.arrayData(u32, arr)[i])),
                0x33 => putInt(rg, sp, u32of(heap.arrayData(i8, arr)[i])),
                0x34 => putInt(rg, sp, heap.arrayData(u16, arr)[i]),
                0x35 => putInt(rg, sp, u32of(heap.arrayData(i16, arr)[i])),
                else => unreachable,
            }
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x36, 0x38 => { // istore, fstore
            sp -= 1;
            putInt(rg, lp + ip[1], s[sp]);
            ip += 2;
            continue :dispatch ip[0];
        },
        0x37, 0x39 => { // lstore, dstore
            sp -= 2;
            putLong(rg, lp + ip[1], getLong(rg, sp));
            ip += 2;
            continue :dispatch ip[0];
        },
        0x3a => { // astore (also stores jsr return addresses, so copy the tag)
            sp -= 1;
            copySlot(rg, lp + ip[1], sp);
            ip += 2;
            continue :dispatch ip[0];
        },
        inline 0x3b...0x3e => |op| { // istore_n
            sp -= 1;
            putInt(rg, lp + op - 0x3b, s[sp]);
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x3f...0x42 => |op| { // lstore_n
            sp -= 2;
            putLong(rg, lp + op - 0x3f, getLong(rg, sp));
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x43...0x46 => |op| { // fstore_n
            sp -= 1;
            putInt(rg, lp + op - 0x43, s[sp]);
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x47...0x4a => |op| { // dstore_n
            sp -= 2;
            putLong(rg, lp + op - 0x47, getLong(rg, sp));
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x4b...0x4e => |op| { // astore_n
            sp -= 1;
            copySlot(rg, lp + op - 0x4b, sp);
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x4f...0x56 => |op| { // xastore
            const wide = op == 0x50 or op == 0x52;
            const vslots: u32 = if (wide) 2 else 1;
            const arr: Ref = .from(s[sp - vslots - 2]);
            const index = i32of(s[sp - vslots - 1]);
            const i: u32 = @bitCast(index);
            // pc/sp are persisted only on the exception paths (and before
            // aastore's type check, which may throw).
            if (arr == .null or i >= @as(u32, @bitCast(heap.arrayLength(arr)))) {
                sync(t, fi, pcOf(code, ip), sp);
                if (arr == .null) return vm.throwNpe(t);
                return vm.throwFmt(t, "java/lang/ArrayIndexOutOfBoundsException", "{d}", .{index});
            }
            const v = s[sp - 1];
            switch (op) {
                0x4f, 0x51 => heap.arrayData(u32, arr)[i] = v,
                0x50, 0x52 => heap.arrayData(u64, arr)[i] = getLong(rg, sp - 2),
                0x53 => {
                    const val: Ref = .from(v);
                    if (val != .null) {
                        sync(t, fi, pcOf(code, ip), sp);
                        const elem_class = vm.class(heap.classOf(arr)).component;
                        if (!vm.isAssignable(heap.classOf(val), elem_class))
                            return vm.throwFmt(t, "java/lang/ArrayStoreException", "{f}", .{dotted(vm, heap.classOf(val))});
                    }
                    heap.arraySetRef(arr, i, v);
                },
                // JVMS 8 bastore truncates to a byte for boolean[] too (the
                // `& 1` for boolean[] arrived in Java 9), as HotSpot 8 does.
                0x54 => heap.arrayData(u8, arr)[i] = @truncate(v),
                0x55, 0x56 => heap.arrayData(u16, arr)[i] = @truncate(v),
                else => unreachable,
            }
            sp -= vslots + 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x57 => { // pop
            sp -= 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x58 => { // pop2
            sp -= 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x59 => { // dup
            copySlot(rg, sp, sp - 1);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x5a => { // dup_x1: ..b a -> ..a b a
            copySlot(rg, sp, sp - 1);
            copySlot(rg, sp - 1, sp - 2);
            copySlot(rg, sp - 2, sp);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x5b => { // dup_x2: ..c b a -> ..a c b a
            copySlot(rg, sp, sp - 1);
            copySlot(rg, sp - 1, sp - 2);
            copySlot(rg, sp - 2, sp - 3);
            copySlot(rg, sp - 3, sp);
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x5c => { // dup2
            copySlot(rg, sp, sp - 2);
            copySlot(rg, sp + 1, sp - 1);
            sp += 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x5d => { // dup2_x1: ..c b a -> ..b a c b a
            copySlot(rg, sp + 1, sp - 1);
            copySlot(rg, sp, sp - 2);
            copySlot(rg, sp - 1, sp - 3);
            copySlot(rg, sp - 3, sp);
            copySlot(rg, sp - 2, sp + 1);
            sp += 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x5e => { // dup2_x2: ..d c b a -> ..b a d c b a
            copySlot(rg, sp + 1, sp - 1);
            copySlot(rg, sp, sp - 2);
            copySlot(rg, sp - 1, sp - 3);
            copySlot(rg, sp - 2, sp - 4);
            copySlot(rg, sp - 4, sp);
            copySlot(rg, sp - 3, sp + 1);
            sp += 2;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x5f => { // swap
            copySlot(rg, sp, sp - 1);
            copySlot(rg, sp - 1, sp - 2);
            copySlot(rg, sp - 2, sp);
            ip += 1;
            continue :dispatch ip[0];
        },
        // ---- int arithmetic
        inline 0x60, 0x64, 0x68, 0x7e, 0x80, 0x82, 0x78, 0x7a, 0x7c => |op| {
            const b = i32of(s[sp - 1]);
            const a = i32of(s[sp - 2]);
            const sh: u5 = @truncate(@as(u32, @bitCast(b)));
            const r: i32 = switch (op) {
                0x60 => a +% b,
                0x64 => a -% b,
                0x68 => a *% b,
                0x7e => a & b,
                0x80 => a | b,
                0x82 => a ^ b,
                0x78 => @bitCast(@as(u32, @bitCast(a)) << sh),
                0x7a => a >> sh,
                0x7c => @bitCast(@as(u32, @bitCast(a)) >> sh),
                else => unreachable,
            };
            sp -= 1;
            s[sp - 1] = u32of(r);
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x6c, 0x70 => |op| { // idiv, irem
            const b = i32of(s[sp - 1]);
            const a = i32of(s[sp - 2]);
            if (b == 0) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throw(t, "java/lang/ArithmeticException", "/ by zero");
            }
            const r: i32 = if (b == -1)
                (if (op == 0x6c) 0 -% a else 0)
            else if (op == 0x6c) @divTrunc(a, b) else @rem(a, b);
            sp -= 1;
            s[sp - 1] = u32of(r);
            ip += 1;
            continue :dispatch ip[0];
        },
        0x74 => { // ineg
            s[sp - 1] = u32of(0 -% i32of(s[sp - 1]));
            ip += 1;
            continue :dispatch ip[0];
        },
        // ---- long arithmetic
        inline 0x61, 0x65, 0x69, 0x7f, 0x81, 0x83 => |op| {
            const b: i64 = @bitCast(getLong(rg, sp - 2));
            const a: i64 = @bitCast(getLong(rg, sp - 4));
            const r: i64 = switch (op) {
                0x61 => a +% b,
                0x65 => a -% b,
                0x69 => a *% b,
                0x7f => a & b,
                0x81 => a | b,
                0x83 => a ^ b,
                else => unreachable,
            };
            sp -= 2;
            putLong(rg, sp - 2, @bitCast(r));
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x6d, 0x71 => |op| { // ldiv, lrem
            const b: i64 = @bitCast(getLong(rg, sp - 2));
            const a: i64 = @bitCast(getLong(rg, sp - 4));
            if (b == 0) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throw(t, "java/lang/ArithmeticException", "/ by zero");
            }
            const r: i64 = if (b == -1)
                (if (op == 0x6d) 0 -% a else 0)
            else if (op == 0x6d) @divTrunc(a, b) else @rem(a, b);
            sp -= 2;
            putLong(rg, sp - 2, @bitCast(r));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x75 => { // lneg
            const a: i64 = @bitCast(getLong(rg, sp - 2));
            putLong(rg, sp - 2, @bitCast(0 -% a));
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x79, 0x7b, 0x7d => |op| { // lshl, lshr, lushr (shift count is an int)
            const sh: u6 = @truncate(s[sp - 1]);
            const a = getLong(rg, sp - 3);
            const r: u64 = switch (op) {
                0x79 => a << sh,
                0x7b => @bitCast(@as(i64, @bitCast(a)) >> sh),
                0x7d => a >> sh,
                else => unreachable,
            };
            sp -= 1;
            putLong(rg, sp - 2, r);
            ip += 1;
            continue :dispatch ip[0];
        },
        // ---- float arithmetic
        inline 0x62, 0x66, 0x6a, 0x6e, 0x72 => |op| {
            const b = f32of(s[sp - 1]);
            const a = f32of(s[sp - 2]);
            const r: f32 = switch (op) {
                0x62 => a + b,
                0x66 => a - b,
                0x6a => a * b,
                0x6e => a / b,
                0x72 => @rem(a, b),
                else => unreachable,
            };
            sp -= 1;
            s[sp - 1] = bits32(r);
            ip += 1;
            continue :dispatch ip[0];
        },
        0x76 => { // fneg
            s[sp - 1] = bits32(-f32of(s[sp - 1]));
            ip += 1;
            continue :dispatch ip[0];
        },
        // ---- double arithmetic
        inline 0x63, 0x67, 0x6b, 0x6f, 0x73 => |op| {
            const b = f64of(getLong(rg, sp - 2));
            const a = f64of(getLong(rg, sp - 4));
            const r: f64 = switch (op) {
                0x63 => a + b,
                0x67 => a - b,
                0x6b => a * b,
                0x6f => a / b,
                0x73 => @rem(a, b),
                else => unreachable,
            };
            sp -= 2;
            putLong(rg, sp - 2, bits64(r));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x77 => { // dneg
            putLong(rg, sp - 2, bits64(-f64of(getLong(rg, sp - 2))));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x84 => { // iinc
            const i = lp + ip[1];
            s[i] = u32of(i32of(s[i]) +% @as(i8, @bitCast(ip[2])));
            ip += 3;
            continue :dispatch ip[0];
        },
        // ---- conversions
        0x85 => { // i2l
            putLong(rg, sp - 1, @bitCast(@as(i64, i32of(s[sp - 1]))));
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x86 => { // i2f
            s[sp - 1] = bits32(@floatFromInt(i32of(s[sp - 1])));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x87 => { // i2d
            putLong(rg, sp - 1, bits64(@floatFromInt(i32of(s[sp - 1]))));
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x88 => { // l2i
            sp -= 1;
            putInt(rg, sp - 1, s[sp - 1]); // low word
            ip += 1;
            continue :dispatch ip[0];
        },
        0x89 => { // l2f
            const v: i64 = @bitCast(getLong(rg, sp - 2));
            sp -= 1;
            putInt(rg, sp - 1, bits32(@floatFromInt(v)));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x8a => { // l2d
            const v: i64 = @bitCast(getLong(rg, sp - 2));
            putLong(rg, sp - 2, bits64(@floatFromInt(v)));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x8b => { // f2i
            s[sp - 1] = u32of(floatToInt(i32, f32of(s[sp - 1])));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x8c => { // f2l
            putLong(rg, sp - 1, @bitCast(floatToInt(i64, f32of(s[sp - 1]))));
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x8d => { // f2d
            putLong(rg, sp - 1, bits64(f32of(s[sp - 1])));
            sp += 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0x8e => { // d2i
            const v = f64of(getLong(rg, sp - 2));
            sp -= 1;
            putInt(rg, sp - 1, u32of(floatToInt(i32, v)));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x8f => { // d2l
            putLong(rg, sp - 2, @bitCast(floatToInt(i64, f64of(getLong(rg, sp - 2)))));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x90 => { // d2f
            const v = f64of(getLong(rg, sp - 2));
            sp -= 1;
            putInt(rg, sp - 1, bits32(@floatCast(v)));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x91 => { // i2b
            s[sp - 1] = u32of(@as(i8, @truncate(i32of(s[sp - 1]))));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x92 => { // i2c
            s[sp - 1] = @as(u16, @truncate(s[sp - 1]));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x93 => { // i2s
            s[sp - 1] = u32of(@as(i16, @truncate(i32of(s[sp - 1]))));
            ip += 1;
            continue :dispatch ip[0];
        },
        0x94 => { // lcmp
            const b: i64 = @bitCast(getLong(rg, sp - 2));
            const a: i64 = @bitCast(getLong(rg, sp - 4));
            sp -= 3;
            putInt(rg, sp - 1, u32of(if (a < b) -1 else if (a > b) @as(i32, 1) else 0));
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x95, 0x96 => |op| { // fcmpl, fcmpg
            const b = f32of(s[sp - 1]);
            const a = f32of(s[sp - 2]);
            sp -= 1;
            s[sp - 1] = u32of(fcmp(a, b, if (op == 0x95) -1 else 1));
            ip += 1;
            continue :dispatch ip[0];
        },
        inline 0x97, 0x98 => |op| { // dcmpl, dcmpg
            const b = f64of(getLong(rg, sp - 2));
            const a = f64of(getLong(rg, sp - 4));
            sp -= 3;
            putInt(rg, sp - 1, u32of(fcmp(a, b, if (op == 0x97) -1 else 1)));
            ip += 1;
            continue :dispatch ip[0];
        },
        // ---- branches
        inline 0x99...0x9e => |op| { // if<cond>
            sp -= 1;
            const v = i32of(s[sp]);
            const taken = switch (op) {
                0x99 => v == 0,
                0x9a => v != 0,
                0x9b => v < 0,
                0x9c => v >= 0,
                0x9d => v > 0,
                0x9e => v <= 0,
                else => unreachable,
            };
            if (taken) {
                const off = readI16p(ip + 1);
                ip = jump(ip, off);
                if (off < 0 and vm.branchPending()) {
                    sync(t, fi, pcOf(code, ip), sp);
                    try vm.safepoint(t);
                }
            } else ip += 3;
            continue :dispatch ip[0];
        },
        inline 0x9f...0xa4 => |op| { // if_icmp<cond>
            sp -= 2;
            const a = i32of(s[sp]);
            const b = i32of(s[sp + 1]);
            const taken = switch (op) {
                0x9f => a == b,
                0xa0 => a != b,
                0xa1 => a < b,
                0xa2 => a >= b,
                0xa3 => a > b,
                0xa4 => a <= b,
                else => unreachable,
            };
            if (taken) {
                const off = readI16p(ip + 1);
                ip = jump(ip, off);
                if (off < 0 and vm.branchPending()) {
                    sync(t, fi, pcOf(code, ip), sp);
                    try vm.safepoint(t);
                }
            } else ip += 3;
            continue :dispatch ip[0];
        },
        inline 0xa5, 0xa6 => |op| { // if_acmpeq/ne
            sp -= 2;
            const eq = s[sp] == s[sp + 1];
            const taken = if (op == 0xa5) eq else !eq;
            if (taken) {
                const off = readI16p(ip + 1);
                ip = jump(ip, off);
                if (off < 0 and vm.branchPending()) {
                    sync(t, fi, pcOf(code, ip), sp);
                    try vm.safepoint(t);
                }
            } else ip += 3;
            continue :dispatch ip[0];
        },
        inline 0xc6, 0xc7 => |op| { // ifnull, ifnonnull
            sp -= 1;
            const is_null = s[sp] == 0;
            const taken = if (op == 0xc6) is_null else !is_null;
            if (taken) {
                const off = readI16p(ip + 1);
                ip = jump(ip, off);
                if (off < 0 and vm.branchPending()) {
                    sync(t, fi, pcOf(code, ip), sp);
                    try vm.safepoint(t);
                }
            } else ip += 3;
            continue :dispatch ip[0];
        },
        0xa7 => { // goto
            const off = readI16p(ip + 1);
            ip = jump(ip, off);
            if (off < 0 and vm.branchPending()) {
                sync(t, fi, pcOf(code, ip), sp);
                try vm.safepoint(t);
            }
            continue :dispatch ip[0];
        },
        0xc8 => { // goto_w
            const off = readI32p(ip + 1);
            ip = jump(ip, off);
            if (off < 0 and vm.branchPending()) {
                sync(t, fi, pcOf(code, ip), sp);
                try vm.safepoint(t);
            }
            continue :dispatch ip[0];
        },
        0xa8, 0xc9 => |op| { // jsr, jsr_w
            const len: u32 = if (op == 0xa8) 3 else 5;
            putInt(rg, sp, pcOf(code, ip) + len);
            sp += 1;
            const off: i32 = if (op == 0xa8) readI16p(ip + 1) else readI32p(ip + 1);
            ip = jump(ip, off);
            continue :dispatch ip[0];
        },
        0xa9 => { // ret
            ip = code.ptr + s[lp + ip[1]];
            continue :dispatch ip[0];
        },
        0xaa => { // tableswitch
            const base = (pcOf(code, ip) + 4) & ~@as(u32, 3);
            const default = readI32(code, base);
            const low = readI32(code, base + 4);
            const high = readI32(code, base + 8);
            sp -= 1;
            const v = i32of(s[sp]);
            const off = if (v < low or v > high) default else readI32(code, base + 12 + 4 * @as(u32, @intCast(v - low)));
            ip = jump(ip, off);
            continue :dispatch ip[0];
        },
        0xab => { // lookupswitch: rewrite the operands to native byte order
            const base = (pcOf(code, ip) + 4) & ~@as(u32, 3);
            const words = 2 + 2 * @as(u32, @bitCast(readI32(code, base + 4)));
            for (0..words) |k| {
                const at = base + 4 * @as(u32, @intCast(k));
                std.mem.writeInt(i32, code[at..][0..4], readI32(code, at), .little);
            }
            ip[0] = Quick.lookupswitch;
            continue :dispatch ip[0];
        },
        Quick.lookupswitch => { // default, npairs, (key, offset)* (native order)
            const t32: [*]align(1) const i32 = @ptrCast(code.ptr + ((pcOf(code, ip) + 4) & ~@as(u32, 3)));
            sp -= 1;
            const v = i32of(s[sp]);
            // Keys are sorted: binary search.
            var lo: u32 = 0;
            var hi: u32 = @bitCast(t32[1]);
            var off = t32[0];
            while (lo < hi) {
                const mid = (lo + hi) / 2;
                const key = t32[2 + 2 * mid];
                if (key == v) {
                    off = t32[3 + 2 * mid];
                    break;
                } else if (key < v) lo = mid + 1 else hi = mid;
            }
            ip = jump(ip, off);
            continue :dispatch ip[0];
        },
        // ---- returns
        inline 0xac...0xb1 => |op| {
            const ret_slots: u32 = switch (op) {
                0xad, 0xaf => 2,
                0xb1 => 0,
                else => 1,
            };
            // Move the result to where the caller's arguments started.
            var k: u32 = 0;
            while (k < ret_slots) : (k += 1) copySlot(rg, lp + k, sp - ret_slots + k);
            if (t.frames.items[fi].lock != .null) {
                sync(t, fi, pcOf(code, ip), sp);
                try threads.exit(vm, t, t.frames.items[fi].lock);
            }
            const ret = t.frames.items[fi].ret;
            t.frames.items.len = fi;
            if (fi <= base_depth) return;
            fi -= 1;
            const caller = &t.frames.items[fi];
            caller.sp = lp + ret_slots;
            m = caller.method;
            cls = vm.class(m.class);
            code = m.code;
            lp = caller.locals;
            ip = ret;
            sp = caller.sp;
            continue :dispatch ip[0];
        },
        // ---- fields
        0xb2, 0xb3 => |op| { // getstatic, putstatic
            sync(t, fi, pcOf(code, ip), sp);
            const f = try vm.resolveField(t, cls, readU16p(ip + 1));
            if (f.class != m.class) try vm.initClass(t, f.class);
            const st = vm.class(f.class).statics;
            // Once the class is initialized, the quick forms address the
            // static's slot directly.
            if ((f.class == m.class or vm.class(f.class).state == .initialized) and cls.quick_statics.items.len <= 0xffff) {
                const q: u8 = if (op == 0xb2) switch (f.kind) {
                    .long, .double => Quick.getstatic_i64,
                    .ref => Quick.getstatic_ref,
                    else => Quick.getstatic_i32,
                } else switch (f.kind) {
                    .long, .double => Quick.putstatic_i64,
                    else => Quick.putstatic_i32,
                };
                const idx: u16 = @intCast(cls.quick_statics.items.len);
                try cls.quick_statics.append(vm.gpa, st.ptr + f.offset);
                std.mem.writeInt(u16, ip[1..3], idx, .little);
                ip[0] = q;
                continue :dispatch ip[0];
            }
            if (op == 0xb2) {
                switch (f.kind) {
                    .long, .double => {
                        putLong(rg, sp, (@as(u64, st[f.offset + 1]) << 32) | st[f.offset]);
                        sp += 2;
                    },
                    .ref => {
                        putRef(rg, sp, .from(st[f.offset]));
                        sp += 1;
                    },
                    else => {
                        putInt(rg, sp, st[f.offset]);
                        sp += 1;
                    },
                }
            } else {
                switch (f.kind) {
                    .long, .double => {
                        sp -= 2;
                        st[f.offset] = s[sp];
                        st[f.offset + 1] = s[sp + 1];
                    },
                    else => {
                        sp -= 1;
                        st[f.offset] = s[sp];
                    },
                }
            }
            ip += 3;
            continue :dispatch ip[0];
        },
        // ---- quickened getstatic/putstatic: the operand indexes
        // `cls.quick_statics`
        Quick.getstatic_i32 => {
            putInt(rg, sp, cls.quick_statics.items[Quick.offsetp(ip)][0]);
            sp += 1;
            ip += 3;
            continue :dispatch ip[0];
        },
        Quick.getstatic_ref => {
            putRef(rg, sp, .from(cls.quick_statics.items[Quick.offsetp(ip)][0]));
            sp += 1;
            ip += 3;
            continue :dispatch ip[0];
        },
        Quick.getstatic_i64 => {
            const p = cls.quick_statics.items[Quick.offsetp(ip)];
            putLong(rg, sp, (@as(u64, p[1]) << 32) | p[0]);
            sp += 2;
            ip += 3;
            continue :dispatch ip[0];
        },
        Quick.putstatic_i32 => {
            sp -= 1;
            cls.quick_statics.items[Quick.offsetp(ip)][0] = s[sp];
            ip += 3;
            continue :dispatch ip[0];
        },
        Quick.putstatic_i64 => {
            const p = cls.quick_statics.items[Quick.offsetp(ip)];
            sp -= 2;
            p[0] = s[sp];
            p[1] = s[sp + 1];
            ip += 3;
            continue :dispatch ip[0];
        },
        0xb4 => { // getfield
            sync(t, fi, pcOf(code, ip), sp);
            const f = try vm.resolveField(t, cls, readU16p(ip + 1));
            if (Quick.rewrite(code, pcOf(code, ip), Quick.get(f.kind), f.offset)) continue :dispatch ip[0];
            const obj: Ref = .from(s[sp - 1]);
            if (obj == .null) return vm.throwNpe(t);
            sp -= 1;
            switch (f.kind) {
                .boolean, .byte => putInt(rg, sp, u32of(heap.get(i8, obj, f.offset))),
                .char => putInt(rg, sp, heap.get(u16, obj, f.offset)),
                .short => putInt(rg, sp, u32of(heap.get(i16, obj, f.offset))),
                .int, .float => putInt(rg, sp, heap.get(u32, obj, f.offset)),
                .long, .double => {
                    putLong(rg, sp, heap.get(u64, obj, f.offset));
                    sp += 1;
                },
                .ref => putRef(rg, sp, heap.getRef(obj, f.offset)),
                .void => unreachable,
            }
            sp += 1;
            ip += 3;
            continue :dispatch ip[0];
        },
        0xb5 => { // putfield
            sync(t, fi, pcOf(code, ip), sp);
            const f = try vm.resolveField(t, cls, readU16p(ip + 1));
            if (Quick.rewrite(code, pcOf(code, ip), Quick.put(f.kind), f.offset)) continue :dispatch ip[0];
            const vslots = f.kind.slots();
            const obj: Ref = .from(s[sp - vslots - 1]);
            if (obj == .null) return vm.throwNpe(t);
            const v = s[sp - vslots];
            switch (f.kind) {
                .boolean => heap.set(u8, obj, f.offset, @as(u8, @truncate(v)) & 1),
                .byte => heap.set(u8, obj, f.offset, @truncate(v)),
                .char, .short => heap.set(u16, obj, f.offset, @truncate(v)),
                .int, .float => heap.set(u32, obj, f.offset, v),
                .ref => heap.setRef(obj, f.offset, .from(v)),
                .long, .double => heap.set(u64, obj, f.offset, getLong(rg, sp - 2)),
                .void => unreachable,
            }
            sp -= vslots + 1;
            ip += 3;
            continue :dispatch ip[0];
        },
        // ---- invocation
        0xb6, 0xb7, 0xb8, 0xb9 => |op| {
            sync(t, fi, pcOf(code, ip), sp);
            var target = try vm.resolveMethod(t, cls, readU16p(ip + 1));
            const base = sp - target.arg_slots;
            if (target.poly != .none) {
                // MethodHandle.invokeExact etc.: continue as a call of the
                // method the handle stands for (never quickened).
                call_target = try @import("invoke.zig").polyTarget(vm, t, target, base);
                call_base = base;
                call_len = invokeLength(op);
                continue :dispatch Quick.call;
            }
            switch (op) {
                0xb8 => { // invokestatic
                    if (!target.flags.static) return vm.throwFmt(t, "java/lang/IncompatibleClassChangeError", "{s}", .{vm.str(target.name)});
                    if (target.class != m.class) try vm.initClass(t, target.class);
                    // The quick form skips the initialization check, so
                    // only once <clinit> has finished (not while it runs),
                    // or for the method's own class, which is never checked.
                    if (target.class == m.class or vm.class(target.class).state == .initialized)
                        try quickenInvoke(vm, cls, ip, Quick.invokestatic, target, target, .none);
                },
                0xb7 => { // invokespecial
                    if (s[base] == 0) return vm.throwNpe(t);
                    const declared = target;
                    if (target.name != vm.names.init and cls.flags.synchronized and
                        target.class != m.class and cls.super != .none and
                        vm.isSubclassOf(m.class, target.class) and !vm.class(target.class).isInterface())
                    {
                        target = vm.findMethod(cls.super, target.name, target.desc) orelse target;
                    }
                    try quickenInvoke(vm, cls, ip, Quick.invokespecial, declared, target, .none);
                },
                else => { // invokevirtual, invokeinterface
                    const recv: Ref = .from(s[base]);
                    if (recv == .null) return vm.throwNpe(t);
                    const rc = heap.classOf(recv);
                    const declared = target;
                    if (!target.flags.private) target = try vm.selectVirtual(rc, target);
                    // Private and final methods have one implementation.
                    const direct = declared.flags.private or declared.flags.final or vm.class(declared.class).flags.final;
                    try quickenInvoke(vm, cls, ip, if (op == 0xb9) Quick.invokeinterface else Quick.invokevirtual, declared, target, if (direct) .none else rc);
                },
            }
            call_target = target;
            call_base = base;
            call_len = invokeLength(op);
            continue :dispatch Quick.call;
        },
        // ---- quickened invokes: the operand indexes `cls.ics`
        inline Quick.invokevirtual, Quick.invokeinterface => |op| {
            const ic = &cls.ics.items[Quick.offsetp(ip)];
            const base = sp - ic.arg_slots;
            const recv: Ref = .from(s[base]);
            if (recv == .null) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throwNpe(t);
            }
            const rc = heap.classOf(recv);
            if (ic.class != rc and ic.class != .none) {
                // Missed: re-select and cache the new receiver class.
                ic.target = try vm.selectVirtual(rc, ic.method);
                ic.class = rc;
            }
            call_target = ic.target;
            call_base = base;
            call_len = if (op == Quick.invokeinterface) 5 else 3;
            continue :dispatch Quick.call;
        },
        inline Quick.invokespecial, Quick.invokestatic => |op| {
            const ic = &cls.ics.items[Quick.offsetp(ip)];
            const base = sp - ic.arg_slots;
            if (op == Quick.invokespecial and s[base] == 0) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throwNpe(t);
            }
            call_target = ic.target;
            call_base = base;
            call_len = 3;
            continue :dispatch Quick.call;
        },
        // Not an opcode: the call itself, of `call_target` with arguments
        // from `call_base`; the invoke instruction is still at `ip`.
        Quick.call => {
            const target = call_target;
            const base = call_base;
            sync(t, fi, pcOf(code, ip), sp);
            if (vm.safepointPending()) try vm.safepoint(t);
            var shape = target.shape;
            if (shape == .unknown) {
                shape = classify(target);
                target.shape = shape;
            }
            // Trivial bodies run here without a frame. They cannot throw:
            // the receiver was null-checked by the invoke.
            switch (shape) {
                .unknown, .normal => {},
                .native => {
                    const r = try callNative(vm, t, target, base);
                    pushResult(rg, base, target.ret, r);
                    sp = base + target.ret.slots();
                    ip += call_len;
                    continue :dispatch ip[0];
                },
                .abstract => return vm.throwFmt(t, "java/lang/AbstractMethodError", "{s}.{s}", .{ vm.str(vm.class(target.class).name), vm.str(target.name) }),
                .empty => {
                    sp = base;
                    ip += call_len;
                    continue :dispatch ip[0];
                },
                .constant => {
                    if (target.shape_op == 0) putInt(rg, base, u32of(@as(i16, @bitCast(target.shape_off)))) else putRef(rg, base, .null);
                    sp = base + 1;
                    ip += call_len;
                    continue :dispatch ip[0];
                },
                .this => {
                    sp = base + 1;
                    ip += call_len;
                    continue :dispatch ip[0];
                },
                .getter => if (s[base] != 0) {
                    const obj: Ref = .from(s[base]);
                    const off: u32 = target.shape_off;
                    sp = base + 1;
                    switch (target.shape_op) {
                        Quick.get_i32 => putInt(rg, base, heap.get(u32, obj, off)),
                        Quick.get_ref => putRef(rg, base, heap.getRef(obj, off)),
                        Quick.get_i64 => {
                            putLong(rg, base, heap.get(u64, obj, off));
                            sp += 1;
                        },
                        Quick.get_i8 => putInt(rg, base, u32of(heap.get(i8, obj, off))),
                        Quick.get_u16 => putInt(rg, base, heap.get(u16, obj, off)),
                        Quick.get_i16 => putInt(rg, base, u32of(heap.get(i16, obj, off))),
                        else => unreachable,
                    }
                    ip += call_len;
                    continue :dispatch ip[0];
                },
                .setter => if (s[base] != 0) {
                    const obj: Ref = .from(s[base]);
                    const off: u32 = target.shape_off;
                    const v = s[base + 1];
                    switch (target.shape_op) {
                        Quick.put_i32 => heap.set(u32, obj, off, v),
                        Quick.put_ref => heap.setRef(obj, off, .from(v)),
                        Quick.put_u8 => heap.set(u8, obj, off, @truncate(v)),
                        Quick.put_bool => heap.set(u8, obj, off, @as(u8, @truncate(v)) & 1),
                        Quick.put_u16 => heap.set(u16, obj, off, @truncate(v)),
                        Quick.put_i64 => heap.set(u64, obj, off, getLong(rg, base + 1)),
                        else => unreachable,
                    }
                    sp = base;
                    ip += call_len;
                    continue :dispatch ip[0];
                },
            }
            try pushFrameFast(vm, t, target, base, ip + call_len);
            fi = t.frames.items.len - 1;
            m = target;
            cls = vm.class(m.class);
            code = m.code;
            lp = base;
            ip = code.ptr;
            sp = base + m.max_locals;
            continue :dispatch ip[0];
        },
        0xba => { // invokedynamic
            sync(t, fi, pcOf(code, ip), sp);
            if (vm.safepointPending()) try vm.safepoint(t);
            const indy = @import("indy.zig");
            const r = try indy.invokeDynamic(vm, t, cls, readU16p(ip + 1), sp);
            sp = r;
            ip += 5;
            continue :dispatch ip[0];
        },
        // ---- objects
        0xbb => { // new
            sync(t, fi, pcOf(code, ip), sp);
            if (vm.safepointPending()) try vm.safepoint(t);
            const cid = try vm.resolveClass(t, cls, readU16p(ip + 1));
            const c = vm.class(cid);
            if (c.flags.abstract or c.flags.interface) return vm.throwFmt(t, "java/lang/InstantiationError", "{s}", .{vm.str(c.name)});
            try vm.initClass(t, cid);
            // The quick form skips the checks, once <clinit> has finished.
            if (c.state == .initialized) ip[0] = Quick.new;
            putRef(rg, sp, try allocObject(vm, t, cid));
            sp += 1;
            ip += 3;
            continue :dispatch ip[0];
        },
        Quick.new => {
            sync(t, fi, pcOf(code, ip), sp);
            if (vm.safepointPending()) try vm.safepoint(t);
            putRef(rg, sp, try allocObject(vm, t, .from(cls.cp.data(readU16p(ip + 1)))));
            sp += 1;
            ip += 3;
            continue :dispatch ip[0];
        },
        0xbc => { // newarray
            sync(t, fi, pcOf(code, ip), sp);
            if (vm.safepointPending()) try vm.safepoint(t);
            const kind = Kind.fromAtype(ip[1]) orelse return error.InternalError;
            const len = i32of(s[sp - 1]);
            const arr = try vm.newPrimitiveArray(t, kind, len);
            putRef(rg, sp - 1, arr);
            ip += 2;
            continue :dispatch ip[0];
        },
        0xbd => { // anewarray
            sync(t, fi, pcOf(code, ip), sp);
            if (vm.safepointPending()) try vm.safepoint(t);
            const comp = try vm.resolveClass(t, cls, readU16p(ip + 1));
            const ac = vm.arrayClassOf(comp) catch return error.InternalError;
            const arr = try vm.newArray(t, ac, i32of(s[sp - 1]));
            putRef(rg, sp - 1, arr);
            ip += 3;
            continue :dispatch ip[0];
        },
        0xbe => { // arraylength
            const arr: Ref = .from(s[sp - 1]);
            if (arr == .null) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throwNpe(t);
            }
            putInt(rg, sp - 1, heap.arrayLength(arr));
            ip += 1;
            continue :dispatch ip[0];
        },
        0xbf => { // athrow
            sync(t, fi, pcOf(code, ip), sp);
            const exc: Ref = .from(s[sp - 1]);
            if (exc == .null) return vm.throwNpe(t);
            t.exception = exc;
            return error.JavaThrow;
        },
        0xc0, 0xc1 => |op| { // checkcast, instanceof
            const obj: Ref = .from(s[sp - 1]);
            if (obj == .null) {
                if (op == 0xc1) putInt(rg, sp - 1, 0);
                ip += 3;
                continue :dispatch ip[0];
            }
            sync(t, fi, pcOf(code, ip), sp);
            const target = try vm.resolveClass(t, cls, readU16p(ip + 1));
            if (cls.casts.items.len <= 0xffff) {
                const idx: u16 = @intCast(cls.casts.items.len);
                try cls.casts.append(vm.gpa, .{ .target = target, .last = target });
                std.mem.writeInt(u16, ip[1..3], idx, .little);
                ip[0] = if (op == 0xc0) Quick.checkcast else Quick.instanceof;
                continue :dispatch ip[0];
            }
            const ok = vm.isAssignable(heap.classOf(obj), target);
            if (op == 0xc1) {
                putInt(rg, sp - 1, @intFromBool(ok));
            } else if (!ok) {
                return vm.throwFmt(t, "java/lang/ClassCastException", "{f} cannot be cast to {f}", .{
                    dotted(vm, heap.classOf(obj)), dotted(vm, target),
                });
            }
            ip += 3;
            continue :dispatch ip[0];
        },
        // ---- checkcast/instanceof of a resolved class
        inline Quick.checkcast, Quick.instanceof => |op| {
            const obj: Ref = .from(s[sp - 1]);
            if (obj == .null) {
                if (op == Quick.instanceof) putInt(rg, sp - 1, 0);
                ip += 3;
                continue :dispatch ip[0];
            }
            const cc = &cls.casts.items[Quick.offsetp(ip)];
            const target = cc.target;
            const rc = heap.classOf(obj);
            // `last` is the class that passed last time (or the target).
            const ok = rc == cc.last or vm.isAssignable(rc, target);
            if (ok) cc.last = rc;
            if (op == Quick.instanceof) {
                putInt(rg, sp - 1, @intFromBool(ok));
            } else if (!ok) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throwFmt(t, "java/lang/ClassCastException", "{f} cannot be cast to {f}", .{
                    dotted(vm, heap.classOf(obj)), dotted(vm, target),
                });
            }
            ip += 3;
            continue :dispatch ip[0];
        },
        0xc2 => { // monitorenter: may block, so the object stays on the stack meanwhile
            sync(t, fi, pcOf(code, ip), sp);
            try threads.enter(vm, t, &s[sp - 1]);
            sp -= 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0xc3 => { // monitorexit
            sync(t, fi, pcOf(code, ip), sp);
            try threads.exit(vm, t, .from(s[sp - 1]));
            sp -= 1;
            ip += 1;
            continue :dispatch ip[0];
        },
        0xc4 => { // wide
            const op = ip[1];
            const idx = lp + readU16p(ip + 2);
            switch (op) {
                0x15, 0x17 => {
                    putInt(rg, sp, s[idx]);
                    sp += 1;
                },
                0x16, 0x18 => {
                    putLong(rg, sp, getLong(rg, idx));
                    sp += 2;
                },
                0x19 => {
                    copySlot(rg, sp, idx);
                    sp += 1;
                },
                0x36, 0x38 => {
                    sp -= 1;
                    putInt(rg, idx, s[sp]);
                },
                0x37, 0x39 => {
                    sp -= 2;
                    putLong(rg, idx, getLong(rg, sp));
                },
                0x3a => {
                    sp -= 1;
                    copySlot(rg, idx, sp);
                },
                0x84 => {
                    s[idx] = u32of(i32of(s[idx]) +% readI16p(ip + 4));
                    ip += 6;
                    continue :dispatch ip[0];
                },
                0xa9 => {
                    ip = code.ptr + s[idx];
                    continue :dispatch ip[0];
                },
                else => return error.InternalError,
            }
            ip += 4;
            continue :dispatch ip[0];
        },
        0xc5 => { // multianewarray
            sync(t, fi, pcOf(code, ip), sp);
            if (vm.safepointPending()) try vm.safepoint(t);
            const ac = try vm.resolveClass(t, cls, readU16p(ip + 1));
            const dims = ip[3];
            const counts = s[sp - dims .. sp];
            for (counts) |cnt| if (i32of(cnt) < 0)
                return vm.throwFmt(t, "java/lang/NegativeArraySizeException", "{d}", .{i32of(cnt)});
            const arr = try multiArray(vm, t, ac, counts);
            sp -= dims;
            putRef(rg, sp, arr);
            sp += 1;
            ip += 4;
            continue :dispatch ip[0];
        },
        // ---- quickened getfield: objectref -> value
        inline Quick.get_i32, Quick.get_ref, Quick.get_i64, Quick.get_i8, Quick.get_u16, Quick.get_i16 => |op| {
            const obj: Ref = .from(s[sp - 1]);
            if (obj == .null) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throwNpe(t);
            }
            const off = Quick.offsetp(ip);
            switch (op) {
                Quick.get_i32 => putInt(rg, sp - 1, heap.get(u32, obj, off)),
                Quick.get_ref => putRef(rg, sp - 1, heap.getRef(obj, off)),
                Quick.get_i64 => {
                    putLong(rg, sp - 1, heap.get(u64, obj, off));
                    sp += 1;
                },
                Quick.get_i8 => putInt(rg, sp - 1, u32of(heap.get(i8, obj, off))),
                Quick.get_u16 => putInt(rg, sp - 1, heap.get(u16, obj, off)),
                Quick.get_i16 => putInt(rg, sp - 1, u32of(heap.get(i16, obj, off))),
                else => unreachable,
            }
            ip += 3;
            continue :dispatch ip[0];
        },
        // ---- aload_0 + quickened getfield
        inline Quick.a0_get_i32...Quick.a0_get_i16 => |op| {
            const obj: Ref = .from(s[lp]);
            if (obj == .null) { // run them apart: the getfield throws at its own pc
                copySlot(rg, sp, lp);
                sp += 1;
                ip += 1;
                continue :dispatch ip[0];
            }
            const off = Quick.offsetp(ip + 1);
            switch (op - Quick.a0_fuse) {
                Quick.get_i32 => putInt(rg, sp, heap.get(u32, obj, off)),
                Quick.get_ref => putRef(rg, sp, heap.getRef(obj, off)),
                Quick.get_i64 => {
                    putLong(rg, sp, heap.get(u64, obj, off));
                    sp += 1;
                },
                Quick.get_i8 => putInt(rg, sp, u32of(heap.get(i8, obj, off))),
                Quick.get_u16 => putInt(rg, sp, heap.get(u16, obj, off)),
                Quick.get_i16 => putInt(rg, sp, u32of(heap.get(i16, obj, off))),
                else => unreachable,
            }
            sp += 1;
            ip += 4;
            continue :dispatch ip[0];
        },
        // ---- quickened putfield: objectref, value ->
        inline Quick.put_i32, Quick.put_ref, Quick.put_u8, Quick.put_bool, Quick.put_u16 => |op| {
            const obj: Ref = .from(s[sp - 2]);
            if (obj == .null) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throwNpe(t);
            }
            const off = Quick.offsetp(ip);
            const v = s[sp - 1];
            switch (op) {
                Quick.put_i32 => heap.set(u32, obj, off, v),
                Quick.put_ref => heap.setRef(obj, off, .from(v)),
                Quick.put_u8 => heap.set(u8, obj, off, @truncate(v)),
                Quick.put_bool => heap.set(u8, obj, off, @as(u8, @truncate(v)) & 1),
                Quick.put_u16 => heap.set(u16, obj, off, @truncate(v)),
                else => unreachable,
            }
            sp -= 2;
            ip += 3;
            continue :dispatch ip[0];
        },
        Quick.put_i64 => {
            const obj: Ref = .from(s[sp - 3]);
            if (obj == .null) {
                sync(t, fi, pcOf(code, ip), sp);
                return vm.throwNpe(t);
            }
            heap.set(u64, obj, Quick.offsetp(ip), getLong(rg, sp - 2));
            sp -= 3;
            ip += 3;
            continue :dispatch ip[0];
        },
        // Every byte value has a prong, so dispatch needs no range check.
        0xca, 0xee...0xfd, 0xff => |op| {
            sync(t, fi, pcOf(code, ip), sp);
            return vm.throwFmt(t, "java/lang/VerifyError", "bad opcode 0x{x} in {s}.{s}", .{ op, vm.str(cls.name), vm.str(m.name) });
        },
    }
}

/// Allocate at a safepoint: collect and retry once if the heap is full.
fn allocObject(vm: *Vm, t: *Thread, cid: types.ClassId) Error!Ref {
    if (vm.heap.top + vm.class(cid).object_words > vm.heap.memory.len) try vm.collectGarbage();
    return vm.newObject(t, cid);
}

fn multiArray(vm: *Vm, t: *Thread, ac: types.ClassId, counts: []const u32) Error!Ref {
    const len = i32of(counts[0]);
    const arr = try vm.newArray(t, ac, len);
    if (counts.len > 1) {
        const comp = vm.class(ac).component;
        // Allocation never triggers GC, so `arr` stays valid.
        for (0..@intCast(len)) |i| {
            const sub = try multiArray(vm, t, comp, counts[1..]);
            vm.heap.arraySetRef(arr, i, sub.raw());
        }
    }
    return arr;
}

/// Formats a class name as "java.lang.String" (`{f}` format).
pub fn dotted(vm: *const Vm, cid: types.ClassId) DottedName {
    return .{ .name = vm.str(vm.class(cid).name) };
}

pub const DottedName = struct {
    name: []const u8,
    pub fn format(d: DottedName, w: *std.Io.Writer) std.Io.Writer.Error!void {
        for (d.name) |c| try w.writeByte(if (c == '/') '.' else c);
    }
};
