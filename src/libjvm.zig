//! `libjvm.so`: the JNI invocation API and the JNI 1.8 function table, so
//! that an OpenJDK 8 `java` launcher can run this VM in place of HotSpot:
//!
//!     java -XXaltjvm=/path/to/jvm8/zig-out/lib -cp classes Main
//!
//! The VM is single-threaded: there is one Java thread, and JNI calls must
//! come from the thread that created the VM (the launcher's main thread).
//!
//! JNI references are indices, never addresses, because the GC moves
//! objects: local references live in `Vm.jni_locals`, global ones in
//! `Vm.jni_globals`, and both lists are GC roots. A `jobject` is
//! `(index + 1) * 2`, plus 1 for a global. `jmethodID` is a `*Method` and
//! `jfieldID` a `*Field`; class metadata never moves.
const std = @import("std");

/// No per-thread alternate signal stack: std's default is a 256 KB
/// thread-local, zero-filled at every thread start and resident in each of
/// a server's dozens of threads. Native stack overflow is caught by the
/// interpreter's own guard instead (see `Thread.native_limit`).
pub const std_options: std.Options = .{ .signal_stack_size = null };
const builtin = @import("builtin");
const Vm = @import("Vm.zig");
const launch = @import("launch.zig");
const types = @import("types.zig");
const Ref = types.Ref;
const ClassId = types.ClassId;
const Kind = types.Kind;
const Method = Vm.Method;
const Field = Vm.Field;

// ------------------------------------------------------------- C types

const jint = i32;
const jsize = i32;
const jboolean = u8;
const jobject = ?*anyopaque;
const jmethodID = ?*Method;
const jfieldID = ?*Field;
const Env = ?*anyopaque;
const JavaVM = ?*anyopaque;

const jvalue = extern union { z: u8, b: i8, c: u16, s: i16, i: i32, j: i64, f: f32, d: f64, l: jobject };

const JavaVMOption = extern struct { optionString: [*:0]const u8, extraInfo: ?*anyopaque };
const JavaVMInitArgs = extern struct {
    version: jint,
    nOptions: jint,
    options: [*]const JavaVMOption,
    ignoreUnrecognized: jboolean,
};
/// The JDK 1.1 argument block; the launcher reads `javaStackSize` from it
/// to size the thread it runs `main` on.
const JDK1_1InitArgs = extern struct {
    version: jint,
    properties: ?*anyopaque,
    checkSource: jint,
    nativeStackSize: jint,
    javaStackSize: jint,
};

const JNI_OK = 0;
const JNI_ERR = -1;
const JNI_EDETACHED = -2;
const JNI_EVERSION = -3;
const JNI_EEXIST = -5;
const JNI_EINVAL = -6;
const JNI_VERSION_1_1 = 0x00010001;
const JNI_VERSION_1_8 = 0x00010008;
const JNI_COMMIT = 1;
const JNI_ABORT = 2;

/// A C `va_list` parameter: x86-64 passes the array type as a pointer.
const VaListParam = if (builtin.cpu.arch == .x86_64) *std.lang.VaList else std.lang.VaList;

// ------------------------------------------------------------- VM state

const State = struct {
    threaded: std.Io.Threaded,
    arena: std.heap.ArenaAllocator,
    meta: std.heap.ArenaAllocator,
    cfg: launch.Config,
    vm: *Vm,
    /// `jni_locals` lengths at each PushLocalFrame.
    local_frames: std.ArrayList(u32) = .empty,
};

var state: ?*State = null;
/// A `JNIEnv*` points at a variable holding the function table pointer;
/// likewise `JavaVM*`.
var env_storage: *const anyopaque = &native_table;
var vm_storage: *const anyopaque = &invoke_table;

inline fn theVm() *Vm {
    return state.?.vm;
}

fn envPtr() Env {
    return @ptrCast(&env_storage);
}

// ------------------------------------------------------------- references

fn decode(obj: jobject) Ref {
    const v = @intFromPtr(obj);
    if (v == 0) return .null;
    const vm = theVm();
    const index = v / 2 - 1;
    return if (v & 1 != 0) vm.jni_globals.items[index] else vm.jni_locals.items[index];
}

fn newLocal(r: Ref) jobject {
    if (r == .null) return null;
    const vm = theVm();
    vm.jni_locals.append(vm.gpa, r) catch return outOfMemory();
    return @ptrFromInt(vm.jni_locals.items.len * 2);
}

fn classId(clazz: jobject) ClassId {
    return theVm().classFromMirror(decode(clazz));
}

fn classLocal(vm: *Vm, cid: ClassId) Vm.Error!jobject {
    return newLocal(try vm.mirror(&vm.thread, cid));
}

fn outOfMemory() jobject {
    fail(error.OutOfMemory);
    return null;
}

/// Leave a Zig error as the pending Java exception.
fn fail(err: Vm.Error) void {
    const vm = theVm();
    switch (err) {
        error.JavaThrow => {},
        error.OutOfMemory => {
            if (vm.roots.oom_error == .null) fatal("out of memory");
            vm.thread.exception = vm.roots.oom_error;
        },
        error.InternalError => fatal("internal error"),
    }
}

fn fatal(msg: []const u8) noreturn {
    std.debug.print("jvm8: fatal error: {s}\n", .{msg});
    std.process.abort();
}

fn zero(comptime R: type) R {
    return if (R == void) {} else std.mem.zeroes(R);
}

// ------------------------------------------------------------- C memory

/// Buffers handed to C (GetStringUTFChars, Get<T>ArrayElements...) carry
/// their size in a 16-byte prefix so they can be freed and copied back.
fn cAlloc(len: usize) ?[*]u8 {
    const vm = theVm();
    const mem = vm.gpa.alignedAlloc(u8, .@"16", len + 16) catch return null;
    std.mem.writeInt(usize, mem[0..8], len, .little);
    return mem.ptr + 16;
}

fn cLen(p: [*]const u8) usize {
    return std.mem.readInt(usize, (p - 16)[0..8], .little);
}

fn cFree(p: ?*const anyopaque) void {
    const bytes: [*]const u8 = @ptrCast(p orelse return);
    const base: [*]align(16) u8 = @ptrCast(@alignCast(@constCast(bytes - 16)));
    theVm().gpa.free(base[0 .. cLen(bytes) + 16]);
}

// ------------------------------------------------------------- arguments

/// Reads the arguments of a Call*Method from C varargs (after default
/// argument promotion) or from a `jvalue` array.
const VaSource = struct {
    ap: *std.lang.VaList,

    fn int(s: VaSource) i32 {
        return vaInt(s.ap);
    }
    fn long(s: VaSource) i64 {
        return vaLong(s.ap);
    }
    fn float(s: VaSource) f32 {
        return @floatCast(vaDouble(s.ap));
    }
    fn double(s: VaSource) f64 {
        return vaDouble(s.ap);
    }
    fn ref(s: VaSource) Ref {
        return decode(vaPointer(s.ap));
    }
};

// `@cVaArg` is only allowed in C calling convention functions.
fn vaInt(ap: *std.lang.VaList) callconv(.c) c_int {
    return @cVaArg(ap, c_int);
}
fn vaLong(ap: *std.lang.VaList) callconv(.c) i64 {
    return @cVaArg(ap, i64);
}
fn vaDouble(ap: *std.lang.VaList) callconv(.c) f64 {
    return @cVaArg(ap, f64);
}
fn vaPointer(ap: *std.lang.VaList) callconv(.c) jobject {
    return @cVaArg(ap, jobject);
}

const ArraySource = struct {
    args: ?[*]const jvalue,
    i: usize = 0,

    fn next(s: *ArraySource) jvalue {
        defer s.i += 1;
        return s.args.?[s.i];
    }
    fn int(s: *ArraySource) i32 {
        return s.next().i;
    }
    fn long(s: *ArraySource) i64 {
        return s.next().j;
    }
    fn float(s: *ArraySource) f32 {
        return s.next().f;
    }
    fn double(s: *ArraySource) f64 {
        return s.next().d;
    }
    fn ref(s: *ArraySource) Ref {
        return decode(s.next().l);
    }
};

/// Decode the arguments of `m` into `buf`. No allocation happens here, so
/// the decoded references stay valid until `Vm.call` stores them as roots.
fn collectArgs(vm: *Vm, m: *Method, recv: ?Ref, src: anytype, buf: *[256]Vm.Arg) []Vm.Arg {
    var n: usize = 0;
    if (recv) |r| {
        buf[0] = .{ .ref = r };
        n = 1;
    }
    const d = vm.str(m.desc);
    var i: usize = 1;
    while (d[i] != ')') : (n += 1) {
        const c = d[i];
        buf[n] = switch (c) {
            'L', '[' => .{ .ref = src.ref() },
            'J' => .{ .long = src.long() },
            'D' => .{ .double = src.double() },
            'F' => .{ .float = src.float() },
            'Z' => .{ .int = if (@TypeOf(src) == *ArraySource) src.next().z else @as(u8, @truncate(@as(u32, @bitCast(src.int())))) },
            'B' => .{ .int = if (@TypeOf(src) == *ArraySource) src.next().b else @as(i8, @truncate(src.int())) },
            'C' => .{ .int = if (@TypeOf(src) == *ArraySource) src.next().c else @as(u16, @truncate(@as(u32, @bitCast(src.int())))) },
            'S' => .{ .int = if (@TypeOf(src) == *ArraySource) src.next().s else @as(i16, @truncate(src.int())) },
            else => .{ .int = src.int() },
        };
        i = Vm.skipType(d, i);
    }
    return buf[0..n];
}

fn fromRaw(comptime R: type, raw: u64) R {
    return switch (R) {
        void => {},
        jobject => newLocal(.from(@truncate(raw))),
        jboolean => @truncate(raw),
        i8 => @bitCast(@as(u8, @truncate(raw))),
        u16 => @truncate(raw),
        i16 => @bitCast(@as(u16, @truncate(raw))),
        i32 => @bitCast(@as(u32, @truncate(raw))),
        i64 => @bitCast(raw),
        f32 => @bitCast(@as(u32, @truncate(raw))),
        f64 => @bitCast(raw),
        else => @compileError("bad JNI type"),
    };
}

const Mode = enum { virtual, nonvirtual, static };

fn callImpl(comptime R: type, comptime mode: Mode, target: jobject, mid: jmethodID, src: anytype) R {
    const vm = theVm();
    const t = &vm.thread;
    const m0 = mid orelse return zero(R);
    var buf: [256]Vm.Arg = undefined;
    const result: Vm.Error!u64 = blk: {
        var m = m0;
        var recv: ?Ref = null;
        if (mode == .static) {
            vm.initClass(t, m.class) catch |e| break :blk e;
        } else {
            const r = decode(target);
            if (r == .null) break :blk vm.throwNpe(t);
            if (mode == .virtual) m = vm.selectVirtual(vm.heap.classOf(r), m) catch |e| break :blk e;
            recv = decode(target);
        }
        break :blk vm.call(t, m, collectArgs(vm, m0, recv, src, &buf));
    };
    const raw = result catch |e| {
        fail(e);
        return zero(R);
    };
    return fromRaw(R, raw);
}

fn newObjectImpl(clazz: jobject, mid: jmethodID, src: anytype) jobject {
    const vm = theVm();
    const t = &vm.thread;
    const m = mid orelse return null;
    const cid = classId(clazz);
    const obj: Vm.Error!Ref = blk: {
        vm.initClass(t, cid) catch |e| break :blk e;
        const r = vm.newObject(t, cid) catch |e| break :blk e;
        const h = vm.pushHandle(r) catch |e| break :blk e;
        defer vm.popHandles(h);
        var buf: [256]Vm.Arg = undefined;
        _ = vm.call(t, m, collectArgs(vm, m, vm.handle(h), src, &buf)) catch |e| break :blk e;
        break :blk vm.handle(h);
    };
    return newLocal(obj catch |e| {
        fail(e);
        return null;
    });
}

/// Call<T>Method, CallNonvirtual<T>Method and CallStatic<T>Method in their
/// varargs, va_list and jvalue[] forms.
fn Calls(comptime R: type) type {
    return struct {
        fn virtual(_: Env, obj: jobject, mid: jmethodID, ...) callconv(.c) R {
            var ap = @cVaStart();
            defer @cVaEnd(&ap);
            return callImpl(R, .virtual, obj, mid, VaSource{ .ap = &ap });
        }
        fn virtualV(_: Env, obj: jobject, mid: jmethodID, args: VaListParam) callconv(.c) R {
            var ap = args;
            return callImpl(R, .virtual, obj, mid, VaSource{ .ap = vaPtr(&ap) });
        }
        fn virtualA(_: Env, obj: jobject, mid: jmethodID, args: ?[*]const jvalue) callconv(.c) R {
            var src: ArraySource = .{ .args = args };
            return callImpl(R, .virtual, obj, mid, &src);
        }
        fn nonvirtual(_: Env, obj: jobject, _: jobject, mid: jmethodID, ...) callconv(.c) R {
            var ap = @cVaStart();
            defer @cVaEnd(&ap);
            return callImpl(R, .nonvirtual, obj, mid, VaSource{ .ap = &ap });
        }
        fn nonvirtualV(_: Env, obj: jobject, _: jobject, mid: jmethodID, args: VaListParam) callconv(.c) R {
            var ap = args;
            return callImpl(R, .nonvirtual, obj, mid, VaSource{ .ap = vaPtr(&ap) });
        }
        fn nonvirtualA(_: Env, obj: jobject, _: jobject, mid: jmethodID, args: ?[*]const jvalue) callconv(.c) R {
            var src: ArraySource = .{ .args = args };
            return callImpl(R, .nonvirtual, obj, mid, &src);
        }
        fn static(_: Env, _: jobject, mid: jmethodID, ...) callconv(.c) R {
            var ap = @cVaStart();
            defer @cVaEnd(&ap);
            return callImpl(R, .static, null, mid, VaSource{ .ap = &ap });
        }
        fn staticV(_: Env, _: jobject, mid: jmethodID, args: VaListParam) callconv(.c) R {
            var ap = args;
            return callImpl(R, .static, null, mid, VaSource{ .ap = vaPtr(&ap) });
        }
        fn staticA(_: Env, _: jobject, mid: jmethodID, args: ?[*]const jvalue) callconv(.c) R {
            var src: ArraySource = .{ .args = args };
            return callImpl(R, .static, null, mid, &src);
        }
    };
}

fn vaPtr(p: *VaListParam) *std.lang.VaList {
    return if (VaListParam == std.lang.VaList) p else p.*;
}

// ------------------------------------------------------------- fields

fn toSlot(comptime R: type, v: R) u32 {
    return switch (R) {
        jboolean, u16 => v,
        i8, i16, i32 => @bitCast(@as(i32, v)),
        f32 => @bitCast(v),
        else => @compileError("bad field type"),
    };
}

fn fromSlot(comptime R: type, s: u32) R {
    return switch (R) {
        jboolean, u16, i8, i16 => @bitCast(@as(@Int(.unsigned, @bitSizeOf(R)), @truncate(s))),
        i32, f32 => @bitCast(s),
        else => @compileError("bad field type"),
    };
}

fn Fields(comptime R: type) type {
    return struct {
        fn get(_: Env, obj: jobject, fid: jfieldID) callconv(.c) R {
            const vm = theVm();
            const r = decode(obj);
            if (r == .null) {
                fail(vm.throwNpe(&vm.thread));
                return zero(R);
            }
            const f = fid.?;
            return if (R == jobject) newLocal(vm.heap.getRef(r, f.offset)) else vm.heap.get(R, r, f.offset);
        }
        fn set(_: Env, obj: jobject, fid: jfieldID, v: R) callconv(.c) void {
            const vm = theVm();
            const r = decode(obj);
            if (r == .null) return fail(vm.throwNpe(&vm.thread));
            const f = fid.?;
            if (R == jobject) vm.heap.setRef(r, f.offset, decode(v)) else vm.heap.set(R, r, f.offset, v);
        }
        fn getStatic(_: Env, _: jobject, fid: jfieldID) callconv(.c) R {
            const vm = theVm();
            const f = fid.?;
            const st = vm.class(f.class).statics;
            return switch (R) {
                jobject => newLocal(.from(st[f.offset])),
                i64, f64 => @bitCast((@as(u64, st[f.offset + 1]) << 32) | st[f.offset]),
                else => fromSlot(R, st[f.offset]),
            };
        }
        fn setStatic(_: Env, _: jobject, fid: jfieldID, v: R) callconv(.c) void {
            const vm = theVm();
            const f = fid.?;
            const st = vm.class(f.class).statics;
            switch (R) {
                jobject => st[f.offset] = decode(v).raw(),
                i64, f64 => {
                    const bits: u64 = @bitCast(v);
                    st[f.offset] = @truncate(bits);
                    st[f.offset + 1] = @truncate(bits >> 32);
                },
                else => st[f.offset] = toSlot(R, v),
            }
        }
    };
}

// ------------------------------------------------------------- arrays

fn checkRange(vm: *Vm, arr: Ref, start: jsize, len: jsize) bool {
    const t = &vm.thread;
    if (arr == .null) {
        fail(vm.throwNpe(t));
        return false;
    }
    const n = vm.heap.arrayLength(arr);
    if (start < 0 or len < 0 or @as(u64, @intCast(start)) + @as(u64, @intCast(len)) > n) {
        fail(vm.throwFmt(t, "java/lang/ArrayIndexOutOfBoundsException", "Array region {d}..{d} out of bounds for length {d}", .{ start, @as(i64, start) + len, n }));
        return false;
    }
    return true;
}

fn Arrays(comptime R: type, comptime kind: Kind) type {
    return struct {
        fn new(_: Env, len: jsize) callconv(.c) jobject {
            const vm = theVm();
            return newLocal(vm.newPrimitiveArray(&vm.thread, kind, len) catch |e| {
                fail(e);
                return null;
            });
        }
        fn getRegion(_: Env, arr: jobject, start: jsize, len: jsize, buf: [*]R) callconv(.c) void {
            const vm = theVm();
            const r = decode(arr);
            if (!checkRange(vm, r, start, len)) return;
            const src = vm.heap.arrayData(R, r)[@intCast(start)..][0..@intCast(len)];
            for (buf[0..@intCast(len)], src) |*d, s| d.* = s;
        }
        fn setRegion(_: Env, arr: jobject, start: jsize, len: jsize, buf: [*]const R) callconv(.c) void {
            const vm = theVm();
            const r = decode(arr);
            if (!checkRange(vm, r, start, len)) return;
            const dst = vm.heap.arrayData(R, r)[@intCast(start)..][0..@intCast(len)];
            for (dst, buf[0..@intCast(len)]) |*d, s| d.* = s;
        }
        fn getElements(_: Env, arr: jobject, is_copy: ?*jboolean) callconv(.c) ?[*]R {
            return @ptrCast(@alignCast(getCritical(null, arr, is_copy)));
        }
        fn releaseElements(_: Env, arr: jobject, elems: ?[*]R, mode: jint) callconv(.c) void {
            releaseCritical(null, arr, elems, mode);
        }
    };
}

/// Primitive array contents as a C copy (the heap moves, so no pinning).
fn getCritical(_: Env, arr: jobject, is_copy: ?*jboolean) callconv(.c) ?*anyopaque {
    const vm = theVm();
    const r = decode(arr);
    if (r == .null) {
        fail(vm.throwNpe(&vm.thread));
        return null;
    }
    const data = arrayBytes(vm, r);
    const p = cAlloc(data.len) orelse return outOfMemory();
    @memcpy(p[0..data.len], data);
    if (is_copy) |c| c.* = 1;
    return p;
}

fn releaseCritical(_: Env, arr: jobject, elems: ?*anyopaque, mode: jint) callconv(.c) void {
    const vm = theVm();
    const p: [*]u8 = @ptrCast(elems orelse return);
    const r = decode(arr);
    if (mode != JNI_ABORT and r != .null) {
        const data = arrayBytes(vm, r);
        @memcpy(data, p[0..@min(data.len, cLen(p))]);
    }
    if (mode != JNI_COMMIT) cFree(p);
}

fn arrayBytes(vm: *Vm, r: Ref) []u8 {
    const c = vm.class(vm.heap.classOf(r));
    const len = vm.heap.arrayLength(r) * @as(usize, c.elem.bytes());
    return (vm.heap.bytes(r) + 8)[0..len];
}

// ------------------------------------------------------------- functions

const Fns = struct {
    pub fn GetVersion(_: Env) callconv(.c) jint {
        return JNI_VERSION_1_8;
    }

    pub fn DefineClass(_: Env, _: ?[*:0]const u8, _: jobject, _: ?[*]const u8, _: jsize) callconv(.c) jobject {
        const vm = theVm();
        fail(vm.throw(&vm.thread, "java/lang/UnsupportedOperationException", "JNI DefineClass"));
        return null;
    }

    pub fn FindClass(_: Env, name: [*:0]const u8) callconv(.c) jobject {
        const vm = theVm();
        const t = &vm.thread;
        return (blk: {
            const n = vm.intern(std.mem.span(name)) catch |e| break :blk e;
            // The caller's loader, or the system loader when no Java code
            // is running (the launcher loading the main class).
            const loader: u32 = if (t.frames.items.len > 0)
                vm.class(t.frames.items[t.frames.items.len - 1].method.class).loader
            else l: {
                const r = vm.callStatic(t, "java/lang/ClassLoader", "getSystemClassLoader", "()Ljava/lang/ClassLoader;", &.{}) catch |e| break :blk e;
                break :l vm.loaderId(.from(@truncate(r))) catch |e| break :blk e;
            };
            const cid = vm.loadClassFrom(t, loader, n, true) catch |e| break :blk e;
            vm.initClass(t, cid) catch |e| break :blk e;
            break :blk classLocal(vm, cid);
        }) catch |e| {
            fail(e);
            return null;
        };
    }

    pub fn FromReflectedMethod(_: Env, method: jobject) callconv(.c) jmethodID {
        const vm = theVm();
        const r = decode(method);
        if (r == .null) return null;
        const cls = vm.str(vm.class(vm.heap.classOf(r)).name);
        const slot = vm.heap.get(u32, r, vm.fieldOffset(cls, "slot", "I") catch return null);
        return vm.methods.items[slot];
    }

    pub fn FromReflectedField(_: Env, field: jobject) callconv(.c) jfieldID {
        const vm = theVm();
        const r = decode(field);
        if (r == .null) return null;
        const clazz = vm.heap.getRef(r, vm.fieldOffset("java/lang/reflect/Field", "clazz", "Ljava/lang/Class;") catch return null);
        const slot = vm.heap.get(u32, r, vm.fieldOffset("java/lang/reflect/Field", "slot", "I") catch return null);
        const mods = vm.heap.get(u32, r, vm.fieldOffset("java/lang/reflect/Field", "modifiers", "I") catch return null);
        const is_static = mods & 0x0008 != 0;
        for (vm.class(vm.classFromMirror(clazz)).fields) |*f| {
            if (f.offset == slot and f.flags.static == is_static) return f;
        }
        return null;
    }

    pub fn GetSuperclass(_: Env, clazz: jobject) callconv(.c) jobject {
        const vm = theVm();
        const c = vm.class(classId(clazz));
        if (c.isInterface() or c.super == .none) return null;
        return classLocal(vm, c.super) catch |e| {
            fail(e);
            return null;
        };
    }

    pub fn IsAssignableFrom(_: Env, c1: jobject, c2: jobject) callconv(.c) jboolean {
        return @intFromBool(theVm().isAssignable(classId(c1), classId(c2)));
    }

    pub fn Throw(_: Env, obj: jobject) callconv(.c) jint {
        theVm().thread.exception = decode(obj);
        return JNI_OK;
    }

    pub fn ThrowNew(_: Env, clazz: jobject, msg: ?[*:0]const u8) callconv(.c) jint {
        const vm = theVm();
        const t = &vm.thread;
        const cid = classId(clazz);
        const result: Vm.Error!void = blk: {
            vm.initClass(t, cid) catch |e| break :blk e;
            const obj = vm.newObject(t, cid) catch |e| break :blk e;
            const h = vm.pushHandle(obj) catch |e| break :blk e;
            defer vm.popHandles(h);
            const text: Ref = if (msg) |m| (vm.newString(t, std.mem.span(m)) catch |e| break :blk e) else .null;
            const ctor = vm.findMethod(cid, vm.names.init, vm.names.string_ctor_desc) orelse break :blk error.InternalError;
            _ = vm.call(t, ctor, &.{ .{ .ref = vm.handle(h) }, .{ .ref = text } }) catch |e| break :blk e;
            t.exception = vm.handle(h);
        };
        result catch |e| fail(e);
        return JNI_OK;
    }

    pub fn ExceptionOccurred(_: Env) callconv(.c) jobject {
        return newLocal(theVm().thread.exception);
    }

    pub fn ExceptionDescribe(_: Env) callconv(.c) void {
        const vm = theVm();
        const t = &vm.thread;
        if (t.exception == .null) return;
        const exc = t.exception;
        t.exception = .null;
        _ = vm.callVirtual(t, exc, "printStackTrace", "()V", &.{.{ .ref = exc }}) catch {};
        t.exception = .null;
    }

    pub fn ExceptionClear(_: Env) callconv(.c) void {
        theVm().thread.exception = .null;
    }

    pub fn ExceptionCheck(_: Env) callconv(.c) jboolean {
        return @intFromBool(theVm().thread.exception != .null);
    }

    pub fn FatalError(_: Env, msg: [*:0]const u8) callconv(.c) noreturn {
        fatal(std.mem.span(msg));
    }

    pub fn PushLocalFrame(_: Env, _: jint) callconv(.c) jint {
        const s = state.?;
        s.local_frames.append(s.vm.gpa, @intCast(s.vm.jni_locals.items.len)) catch return JNI_ERR;
        return JNI_OK;
    }

    pub fn PopLocalFrame(_: Env, result: jobject) callconv(.c) jobject {
        const s = state.?;
        const r = decode(result);
        if (s.local_frames.pop()) |mark| s.vm.jni_locals.shrinkRetainingCapacity(mark);
        return newLocal(r);
    }

    pub fn EnsureLocalCapacity(_: Env, _: jint) callconv(.c) jint {
        return JNI_OK;
    }

    pub fn NewLocalRef(_: Env, obj: jobject) callconv(.c) jobject {
        return newLocal(decode(obj));
    }

    pub fn DeleteLocalRef(_: Env, obj: jobject) callconv(.c) void {
        const v = @intFromPtr(obj);
        if (v == 0 or v & 1 != 0) return;
        const locals = &theVm().jni_locals;
        const index = v / 2 - 1;
        if (index >= locals.items.len) return;
        locals.items[index] = .null;
        // Drop trailing dead references, but never below a local frame.
        const floor = if (state.?.local_frames.getLastOrNull()) |m| m else 0;
        while (locals.items.len > floor and locals.items[locals.items.len - 1] == .null) _ = locals.pop();
    }

    pub fn NewGlobalRef(_: Env, obj: jobject) callconv(.c) jobject {
        const vm = theVm();
        const r = decode(obj);
        if (r == .null) return null;
        for (vm.jni_globals.items, 0..) |*g, i| if (g.* == .null) {
            g.* = r;
            return @ptrFromInt((i + 1) * 2 + 1);
        };
        vm.jni_globals.append(vm.gpa, r) catch return outOfMemory();
        return @ptrFromInt(vm.jni_globals.items.len * 2 + 1);
    }

    pub fn DeleteGlobalRef(_: Env, obj: jobject) callconv(.c) void {
        const v = @intFromPtr(obj);
        if (v == 0 or v & 1 == 0) return;
        theVm().jni_globals.items[v / 2 - 1] = .null;
    }

    pub fn GetObjectRefType(_: Env, obj: jobject) callconv(.c) c_int {
        const v = @intFromPtr(obj);
        if (v == 0) return 0;
        return if (v & 1 != 0) 2 else 1;
    }

    pub fn IsSameObject(_: Env, a: jobject, b: jobject) callconv(.c) jboolean {
        return @intFromBool(decode(a) == decode(b));
    }

    pub fn AllocObject(_: Env, clazz: jobject) callconv(.c) jobject {
        const vm = theVm();
        const t = &vm.thread;
        const cid = classId(clazz);
        return newLocal((blk: {
            vm.initClass(t, cid) catch |e| break :blk e;
            break :blk vm.newObject(t, cid);
        }) catch |e| {
            fail(e);
            return null;
        });
    }

    pub fn NewObject(_: Env, clazz: jobject, mid: jmethodID, ...) callconv(.c) jobject {
        var ap = @cVaStart();
        defer @cVaEnd(&ap);
        return newObjectImpl(clazz, mid, VaSource{ .ap = &ap });
    }
    pub fn NewObjectV(_: Env, clazz: jobject, mid: jmethodID, args: VaListParam) callconv(.c) jobject {
        var ap = args;
        return newObjectImpl(clazz, mid, VaSource{ .ap = vaPtr(&ap) });
    }
    pub fn NewObjectA(_: Env, clazz: jobject, mid: jmethodID, args: ?[*]const jvalue) callconv(.c) jobject {
        var src: ArraySource = .{ .args = args };
        return newObjectImpl(clazz, mid, &src);
    }

    pub fn GetObjectClass(_: Env, obj: jobject) callconv(.c) jobject {
        const vm = theVm();
        const r = decode(obj);
        if (r == .null) return null;
        return classLocal(vm, vm.heap.classOf(r)) catch |e| {
            fail(e);
            return null;
        };
    }

    pub fn IsInstanceOf(_: Env, obj: jobject, clazz: jobject) callconv(.c) jboolean {
        const vm = theVm();
        const r = decode(obj);
        if (r == .null) return 1;
        return @intFromBool(vm.isAssignable(vm.heap.classOf(r), classId(clazz)));
    }

    pub fn GetMethodID(_: Env, clazz: jobject, name: [*:0]const u8, sig: [*:0]const u8) callconv(.c) jmethodID {
        return lookupMethod(clazz, name, sig, false);
    }
    pub fn GetStaticMethodID(_: Env, clazz: jobject, name: [*:0]const u8, sig: [*:0]const u8) callconv(.c) jmethodID {
        return lookupMethod(clazz, name, sig, true);
    }
    pub fn GetFieldID(_: Env, clazz: jobject, name: [*:0]const u8, sig: [*:0]const u8) callconv(.c) jfieldID {
        return lookupField(clazz, name, sig, false);
    }
    pub fn GetStaticFieldID(_: Env, clazz: jobject, name: [*:0]const u8, sig: [*:0]const u8) callconv(.c) jfieldID {
        return lookupField(clazz, name, sig, true);
    }

    pub fn NewString(_: Env, chars: ?[*]const u16, len: jsize) callconv(.c) jobject {
        const vm = theVm();
        const units: []const u16 = if (chars) |c| c[0..@intCast(len)] else &.{};
        return newLocal(vm.newStringUtf16(&vm.thread, units) catch |e| {
            fail(e);
            return null;
        });
    }

    pub fn NewStringUTF(_: Env, bytes: ?[*:0]const u8) callconv(.c) jobject {
        const vm = theVm();
        return newLocal(vm.newString(&vm.thread, std.mem.span(bytes orelse return null)) catch |e| {
            fail(e);
            return null;
        });
    }

    pub fn GetStringLength(_: Env, s: jobject) callconv(.c) jsize {
        return @intCast(theVm().stringChars(decode(s)).len);
    }

    pub fn GetStringChars(_: Env, s: jobject, is_copy: ?*jboolean) callconv(.c) ?[*]const u16 {
        const chars = theVm().stringChars(decode(s));
        const p = cAlloc(chars.len * 2 + 2) orelse return null;
        const out: [*]align(1) u16 = @ptrCast(p);
        for (chars, 0..) |c, i| out[i] = c;
        out[chars.len] = 0;
        if (is_copy) |c| c.* = 1;
        return @ptrCast(@alignCast(p));
    }

    pub fn ReleaseStringChars(_: Env, _: jobject, chars: ?*const anyopaque) callconv(.c) void {
        cFree(chars);
    }

    pub fn GetStringUTFLength(_: Env, s: jobject) callconv(.c) jsize {
        var n: usize = 0;
        for (theVm().stringChars(decode(s))) |c| n += utfLen(c);
        return @intCast(n);
    }

    pub fn GetStringUTFChars(_: Env, s: jobject, is_copy: ?*jboolean) callconv(.c) ?[*:0]const u8 {
        const chars = theVm().stringChars(decode(s));
        var n: usize = 0;
        for (chars) |c| n += utfLen(c);
        const p = cAlloc(n + 1) orelse return null;
        encodeUtf(chars, p);
        p[n] = 0;
        if (is_copy) |c| c.* = 1;
        return @ptrCast(p);
    }

    pub fn ReleaseStringUTFChars(_: Env, _: jobject, chars: ?*const anyopaque) callconv(.c) void {
        cFree(chars);
    }

    pub fn GetStringRegion(_: Env, s: jobject, start: jsize, len: jsize, buf: [*]u16) callconv(.c) void {
        const vm = theVm();
        const chars = vm.stringChars(decode(s));
        if (start < 0 or len < 0 or @as(usize, @intCast(start)) + @as(usize, @intCast(len)) > chars.len) {
            return fail(vm.throw(&vm.thread, "java/lang/StringIndexOutOfBoundsException", null));
        }
        for (buf[0..@intCast(len)], chars[@intCast(start)..][0..@intCast(len)]) |*d, c| d.* = c;
    }

    pub fn GetStringUTFRegion(_: Env, s: jobject, start: jsize, len: jsize, buf: [*]u8) callconv(.c) void {
        const vm = theVm();
        const chars = vm.stringChars(decode(s));
        if (start < 0 or len < 0 or @as(usize, @intCast(start)) + @as(usize, @intCast(len)) > chars.len) {
            return fail(vm.throw(&vm.thread, "java/lang/StringIndexOutOfBoundsException", null));
        }
        const sub = chars[@intCast(start)..][0..@intCast(len)];
        var n: usize = 0;
        for (sub) |c| n += utfLen(c);
        encodeUtf(sub, buf);
        buf[n] = 0;
    }

    pub fn GetStringCritical(env: Env, s: jobject, is_copy: ?*jboolean) callconv(.c) ?[*]const u16 {
        return GetStringChars(env, s, is_copy);
    }
    pub fn ReleaseStringCritical(_: Env, _: jobject, chars: ?*const anyopaque) callconv(.c) void {
        cFree(chars);
    }

    pub fn GetArrayLength(_: Env, arr: jobject) callconv(.c) jsize {
        const vm = theVm();
        const r = decode(arr);
        if (r == .null) {
            fail(vm.throwNpe(&vm.thread));
            return 0;
        }
        return @intCast(vm.heap.arrayLength(r));
    }

    pub fn NewObjectArray(_: Env, len: jsize, elem: jobject, init: jobject) callconv(.c) jobject {
        const vm = theVm();
        const t = &vm.thread;
        const arr = (blk: {
            const ac = vm.arrayClassOf(classId(elem)) catch break :blk error.InternalError;
            break :blk vm.newArray(t, ac, len);
        }) catch |e| {
            fail(e);
            return null;
        };
        const v = decode(init);
        if (v != .null) @memset(vm.heap.arrayData(u32, arr), v.raw());
        return newLocal(arr);
    }

    pub fn GetObjectArrayElement(_: Env, arr: jobject, index: jsize) callconv(.c) jobject {
        const vm = theVm();
        const r = decode(arr);
        if (!checkRange(vm, r, index, 1)) return null;
        return newLocal(.from(vm.heap.arrayData(u32, r)[@intCast(index)]));
    }

    pub fn SetObjectArrayElement(_: Env, arr: jobject, index: jsize, value: jobject) callconv(.c) void {
        const vm = theVm();
        const r = decode(arr);
        if (!checkRange(vm, r, index, 1)) return;
        const v = decode(value);
        if (v != .null and !vm.isAssignable(vm.heap.classOf(v), vm.class(vm.heap.classOf(r)).component)) {
            return fail(vm.throwFmt(&vm.thread, "java/lang/ArrayStoreException", "{f}", .{@import("interp.zig").dotted(vm, vm.heap.classOf(v))}));
        }
        vm.heap.arrayData(u32, r)[@intCast(index)] = v.raw();
    }

    pub const GetPrimitiveArrayCritical = getCritical;
    pub const ReleasePrimitiveArrayCritical = releaseCritical;

    pub fn RegisterNatives(_: Env, clazz: jobject, _: ?*const anyopaque, _: jint) callconv(.c) jint {
        const vm = theVm();
        std.debug.print("jvm8: RegisterNatives({s}) is not supported: C native methods cannot be bound\n", .{vm.str(vm.class(classId(clazz)).name)});
        return JNI_ERR;
    }
    pub fn UnregisterNatives(_: Env, _: jobject) callconv(.c) jint {
        return JNI_OK;
    }

    // Single-threaded: monitors are always uncontended.
    pub fn MonitorEnter(_: Env, _: jobject) callconv(.c) jint {
        return JNI_OK;
    }
    pub fn MonitorExit(_: Env, _: jobject) callconv(.c) jint {
        return JNI_OK;
    }

    pub fn GetJavaVM(_: Env, pvm: *JavaVM) callconv(.c) jint {
        pvm.* = @ptrCast(&vm_storage);
        return JNI_OK;
    }

    pub const NewWeakGlobalRef = NewGlobalRef;
    pub const DeleteWeakGlobalRef = DeleteGlobalRef;

    // Java heap objects move, so there is no direct buffer support.
    pub fn NewDirectByteBuffer(_: Env, _: ?*anyopaque, _: i64) callconv(.c) jobject {
        return null;
    }
    pub fn GetDirectBufferAddress(_: Env, _: jobject) callconv(.c) ?*anyopaque {
        return null;
    }
    pub fn GetDirectBufferCapacity(_: Env, _: jobject) callconv(.c) i64 {
        return -1;
    }
};

fn lookupMethod(clazz: jobject, name: [*:0]const u8, sig: [*:0]const u8, static: bool) jmethodID {
    const vm = theVm();
    const t = &vm.thread;
    const cid = classId(clazz);
    return (blk: {
        vm.initClass(t, cid) catch |e| break :blk e;
        const n = vm.intern(std.mem.span(name)) catch |e| break :blk e;
        const d = vm.intern(std.mem.span(sig)) catch |e| break :blk e;
        if (vm.findMethod(cid, n, d)) |m| if (m.isStatic() == static) break :blk m;
        break :blk vm.throwFmt(t, "java/lang/NoSuchMethodError", "{s}", .{name});
    }) catch |e| {
        fail(e);
        return null;
    };
}

fn lookupField(clazz: jobject, name: [*:0]const u8, sig: [*:0]const u8, static: bool) jfieldID {
    const vm = theVm();
    const t = &vm.thread;
    const cid = classId(clazz);
    return (blk: {
        vm.initClass(t, cid) catch |e| break :blk e;
        const n = vm.intern(std.mem.span(name)) catch |e| break :blk e;
        const d = vm.intern(std.mem.span(sig)) catch |e| break :blk e;
        if (vm.findField(cid, n, d)) |f| if (f.flags.static == static) break :blk f;
        break :blk vm.throwFmt(t, "java/lang/NoSuchFieldError", "{s}", .{name});
    }) catch |e| {
        fail(e);
        return null;
    };
}

/// Modified UTF-8 length of one UTF-16 unit (surrogates are encoded
/// separately, and U+0000 takes two bytes).
fn utfLen(c: u16) usize {
    return if (c != 0 and c < 0x80) 1 else if (c < 0x800) 2 else 3;
}

fn encodeUtf(chars: []align(1) const u16, out: [*]u8) void {
    var i: usize = 0;
    for (chars) |c| {
        if (c != 0 and c < 0x80) {
            out[i] = @intCast(c);
            i += 1;
        } else if (c < 0x800) {
            out[i] = @intCast(0xc0 | (c >> 6));
            out[i + 1] = @intCast(0x80 | (c & 0x3f));
            i += 2;
        } else {
            out[i] = @intCast(0xe0 | (c >> 12));
            out[i + 1] = @intCast(0x80 | ((c >> 6) & 0x3f));
            out[i + 2] = @intCast(0x80 | (c & 0x3f));
            i += 3;
        }
    }
}

// ------------------------------------------------------------- tables

const native_names = [_][]const u8{
    "reserved0",          "reserved1",         "reserved2",           "reserved3",
    "GetVersion",         "DefineClass",       "FindClass",           "FromReflectedMethod",
    "FromReflectedField", "ToReflectedMethod", "GetSuperclass",       "IsAssignableFrom",
    "ToReflectedField",   "Throw",             "ThrowNew",            "ExceptionOccurred",
    "ExceptionDescribe",  "ExceptionClear",    "FatalError",          "PushLocalFrame",
    "PopLocalFrame",      "NewGlobalRef",      "DeleteGlobalRef",     "DeleteLocalRef",
    "IsSameObject",       "NewLocalRef",       "EnsureLocalCapacity", "AllocObject",
    "NewObject",          "NewObjectV",        "NewObjectA",          "GetObjectClass",
    "IsInstanceOf",       "GetMethodID",
} ++ callNames("Call") ++ callNames("CallNonvirtual") ++ [_][]const u8{
    "GetFieldID",
} ++ fieldNames("Get", "") ++ fieldNames("Set", "") ++ [_][]const u8{
    "GetStaticMethodID",
} ++ callNames("CallStatic") ++ [_][]const u8{
    "GetStaticFieldID",
} ++ fieldNames("GetStatic", "") ++ fieldNames("SetStatic", "") ++ [_][]const u8{
    "NewString",      "GetStringLength",    "GetStringChars",        "ReleaseStringChars",
    "NewStringUTF",   "GetStringUTFLength", "GetStringUTFChars",     "ReleaseStringUTFChars",
    "GetArrayLength", "NewObjectArray",     "GetObjectArrayElement", "SetObjectArrayElement",
} ++ primNames("New", "Array") ++ primNames("Get", "ArrayElements") ++ primNames("Release", "ArrayElements") ++
    primNames("Get", "ArrayRegion") ++ primNames("Set", "ArrayRegion") ++ [_][]const u8{
    "RegisterNatives",               "UnregisterNatives", "MonitorEnter",          "MonitorExit",
    "GetJavaVM",                     "GetStringRegion",   "GetStringUTFRegion",    "GetPrimitiveArrayCritical",
    "ReleasePrimitiveArrayCritical", "GetStringCritical", "ReleaseStringCritical", "NewWeakGlobalRef",
    "DeleteWeakGlobalRef",           "ExceptionCheck",    "NewDirectByteBuffer",   "GetDirectBufferAddress",
    "GetDirectBufferCapacity",       "GetObjectRefType",
};

const Prim = struct { name: []const u8, T: type, kind: Kind };
const prims = [_]Prim{
    .{ .name = "Boolean", .T = jboolean, .kind = .boolean },
    .{ .name = "Byte", .T = i8, .kind = .byte },
    .{ .name = "Char", .T = u16, .kind = .char },
    .{ .name = "Short", .T = i16, .kind = .short },
    .{ .name = "Int", .T = i32, .kind = .int },
    .{ .name = "Long", .T = i64, .kind = .long },
    .{ .name = "Float", .T = f32, .kind = .float },
    .{ .name = "Double", .T = f64, .kind = .double },
};
const object_type: Prim = .{ .name = "Object", .T = jobject, .kind = .ref };
const void_type: Prim = .{ .name = "Void", .T = void, .kind = .void };
const value_types = [_]Prim{object_type} ++ prims;
const call_types = value_types ++ [_]Prim{void_type};

fn callNames(comptime prefix: []const u8) [call_types.len * 3][]const u8 {
    var out: [call_types.len * 3][]const u8 = undefined;
    for (call_types, 0..) |p, i| {
        const base = prefix ++ p.name ++ "Method";
        out[i * 3 ..][0..3].* = .{ base, base ++ "V", base ++ "A" };
    }
    return out;
}

fn fieldNames(comptime prefix: []const u8, comptime _: []const u8) [value_types.len][]const u8 {
    var out: [value_types.len][]const u8 = undefined;
    for (value_types, 0..) |p, i| out[i] = prefix ++ p.name ++ "Field";
    return out;
}

fn primNames(comptime prefix: []const u8, comptime suffix: []const u8) [prims.len][]const u8 {
    var out: [prims.len][]const u8 = undefined;
    for (prims, 0..) |p, i| out[i] = prefix ++ p.name ++ suffix;
    return out;
}

fn Unimplemented(comptime name: []const u8) type {
    return struct {
        fn f() callconv(.c) noreturn {
            fatal("JNI function " ++ name ++ " is not implemented");
        }
    };
}

/// The table entry for JNI function `name`: an explicit `Fns` declaration,
/// a generated typed family member, or a stub that aborts.
fn entry(comptime name: []const u8) ?*const anyopaque {
    if (std.mem.startsWith(u8, name, "reserved")) return null;
    if (@hasDecl(Fns, name)) return @ptrCast(&@field(Fns, name));
    for (call_types) |p| {
        const C = Calls(p.T);
        const pairs = .{
            .{ "Call" ++ p.name ++ "Method", &C.virtual },
            .{ "Call" ++ p.name ++ "MethodV", &C.virtualV },
            .{ "Call" ++ p.name ++ "MethodA", &C.virtualA },
            .{ "CallNonvirtual" ++ p.name ++ "Method", &C.nonvirtual },
            .{ "CallNonvirtual" ++ p.name ++ "MethodV", &C.nonvirtualV },
            .{ "CallNonvirtual" ++ p.name ++ "MethodA", &C.nonvirtualA },
            .{ "CallStatic" ++ p.name ++ "Method", &C.static },
            .{ "CallStatic" ++ p.name ++ "MethodV", &C.staticV },
            .{ "CallStatic" ++ p.name ++ "MethodA", &C.staticA },
        };
        inline for (pairs) |pair| if (std.mem.eql(u8, name, pair[0])) return @ptrCast(pair[1]);
    }
    for (value_types) |p| {
        const F = Fields(p.T);
        const pairs = .{
            .{ "Get" ++ p.name ++ "Field", &F.get },
            .{ "Set" ++ p.name ++ "Field", &F.set },
            .{ "GetStatic" ++ p.name ++ "Field", &F.getStatic },
            .{ "SetStatic" ++ p.name ++ "Field", &F.setStatic },
        };
        inline for (pairs) |pair| if (std.mem.eql(u8, name, pair[0])) return @ptrCast(pair[1]);
    }
    for (prims) |p| {
        const A = Arrays(p.T, p.kind);
        const pairs = .{
            .{ "New" ++ p.name ++ "Array", &A.new },
            .{ "Get" ++ p.name ++ "ArrayRegion", &A.getRegion },
            .{ "Set" ++ p.name ++ "ArrayRegion", &A.setRegion },
            .{ "Get" ++ p.name ++ "ArrayElements", &A.getElements },
            .{ "Release" ++ p.name ++ "ArrayElements", &A.releaseElements },
        };
        inline for (pairs) |pair| if (std.mem.eql(u8, name, pair[0])) return @ptrCast(pair[1]);
    }
    return @ptrCast(&Unimplemented(name).f);
}

const native_table: [native_names.len]?*const anyopaque = blk: {
    @setEvalBranchQuota(1_000_000);
    // GetObjectRefType is the last JNI 1.8 function: 233 entries in all.
    if (native_names.len != 233) @compileError("JNI table has the wrong size");
    var table: [native_names.len]?*const anyopaque = undefined;
    for (native_names, 0..) |name, i| table[i] = entry(name);
    break :blk table;
};

const invoke_table = [_]?*const anyopaque{
    null,                     null,                           null,
    @ptrCast(&DestroyJavaVM), @ptrCast(&AttachCurrentThread), @ptrCast(&DetachCurrentThread),
    @ptrCast(&GetEnv),        @ptrCast(&AttachCurrentThread),
};

// ------------------------------------------------------------- invocation API

fn DestroyJavaVM(_: JavaVM) callconv(.c) jint {
    const s = state orelse return JNI_ERR;
    @import("threads.zig").waitForNonDaemon(s.vm, &s.vm.thread);
    launch.shutdown(s.vm);
    if (s.cfg.verbose_gc) launch.printMemoryReport(s.vm, s.meta.queryCapacity());
    // The process exits right after this; leave the memory to the OS.
    return JNI_OK;
}

fn AttachCurrentThread(_: JavaVM, penv: *Env, _: ?*anyopaque) callconv(.c) jint {
    penv.* = envPtr();
    return JNI_OK;
}

/// Like HotSpot, hand a pending exception to the thread's uncaught
/// exception handler when the thread detaches (`main` threw).
fn DetachCurrentThread(_: JavaVM) callconv(.c) jint {
    const s = state orelse return JNI_ERR;
    launch.dispatchUncaught(s.vm) catch |e| fail(e);
    return JNI_OK;
}

fn GetEnv(_: JavaVM, penv: *Env, version: jint) callconv(.c) jint {
    if (state == null) {
        penv.* = null;
        return JNI_EDETACHED;
    }
    if (version > JNI_VERSION_1_8) {
        penv.* = null;
        return JNI_EVERSION;
    }
    penv.* = envPtr();
    return JNI_OK;
}

/// Native stack the launcher gives its main thread unless -Xss is set
/// (reserved; pages are committed as used).
const launcher_stack = 64 << 20;

export fn JNI_GetDefaultJavaVMInitArgs(args: *anyopaque) callconv(.c) jint {
    const version: *jint = @ptrCast(@alignCast(args));
    if (version.* == JNI_VERSION_1_1) {
        // The launcher runs main on a thread of this size; the interpreter
        // recurses on the native stack when Java and Zig code call each other.
        const a: *JDK1_1InitArgs = @ptrCast(@alignCast(args));
        a.javaStackSize = launcher_stack;
        return JNI_OK;
    }
    return if (version.* <= JNI_VERSION_1_8) JNI_OK else JNI_EVERSION;
}

export fn JNI_GetCreatedJavaVMs(buf: ?[*]JavaVM, len: jsize, n: ?*jsize) callconv(.c) jint {
    const count: jsize = @intFromBool(state != null);
    if (n) |p| p.* = count;
    if (count == 1 and len >= 1) if (buf) |b| {
        b[0] = @ptrCast(&vm_storage);
    };
    return JNI_OK;
}

export fn JNI_CreateJavaVM(pvm: *JavaVM, penv: *Env, raw_args: *const JavaVMInitArgs) callconv(.c) jint {
    if (state != null) return JNI_EEXIST;
    if (raw_args.version < JNI_VERSION_1_1 or raw_args.version > JNI_VERSION_1_8) return JNI_EVERSION;
    createVm(raw_args) catch |err| {
        if (err != error.Reported) std.debug.print("Error: could not create the Java Virtual Machine: {t}\n", .{err});
        return JNI_ERR;
    };
    pvm.* = @ptrCast(&vm_storage);
    penv.* = envPtr();
    return JNI_OK;
}

/// Set by `std.start` in an executable; a library must fill it in itself
/// before anything (vDSO clock lookup, page size) calls getauxval.
const NoLibc = struct {
    extern var __zig_elf_auxv: [*]std.elf.Auxv;
};
var auxv_buf: [128]std.elf.Auxv = @splat(.{ .a_type = std.elf.AT.NULL, .a_un = .{ .a_val = 0 } });

/// Without libc nothing sets up the auxiliary vector (vDSO clocks need it).
fn initAuxv() void {
    if (comptime @import("builtin").link_libc) return;
    const linux = std.os.linux;
    const fd = linux.open("/proc/self/auxv", .{ .ACCMODE = .RDONLY, .CLOEXEC = true }, 0);
    if (linux.errno(fd) == .SUCCESS) {
        defer _ = linux.close(@intCast(fd));
        const bytes = std.mem.sliceAsBytes(auxv_buf[0 .. auxv_buf.len - 1]);
        var n: usize = 0;
        while (n < bytes.len) {
            const r = linux.read(@intCast(fd), bytes[n..].ptr, bytes.len - n);
            if (linux.errno(r) != .SUCCESS or r == 0) break;
            n += r;
        }
    }
    NoLibc.__zig_elf_auxv = &auxv_buf;
}

fn createVm(args: *const JavaVMInitArgs) !void {
    initAuxv();
    const gpa = std.heap.smp_allocator;
    const s = try gpa.create(State);
    s.* = .{
        .threaded = .init(gpa, .{}),
        .arena = .init(gpa),
        .meta = .init(gpa),
        .cfg = .{},
        .vm = undefined,
    };
    const io = s.threaded.io();
    const arena = s.arena.allocator();

    var stack_size: usize = launcher_stack;
    for (args.options[0..@intCast(args.nOptions)]) |o| {
        const opt = try arena.dupe(u8, std.mem.span(o.optionString));
        if (std.mem.startsWith(u8, opt, "-Xss")) stack_size = 0; // set below
        if (!(s.cfg.apply(arena, opt) catch |err| {
            std.debug.print("Error: invalid option {s}\n", .{opt});
            return err;
        })) {
            // -XX flags, -Xbootclasspath/a, the launcher's exit/abort/
            // vfprintf hooks...: nothing to do for this VM.
        }
    }

    const rt = s.cfg.rt_path orelse try findRuntime(io, arena);
    s.vm = launch.createVm(gpa, s.meta.allocator(), io, &s.cfg, rt) catch return error.Reported;
    // The launcher made this thread's stack -Xss bytes (as the interpreter
    // stack) or `launcher_stack`; allow for the launcher's own frames.
    if (stack_size == 0) stack_size = @as(usize, s.cfg.vm.stack_slots) * 4;
    s.vm.thread.setNativeStack(stack_size -| 256 * 1024);
    state = s;
    launch.boot(s.vm) catch |err| {
        launch.reportFatal(s.vm, "Error occurred during initialization of VM", err);
        state = null;
        return error.Reported;
    };
}

/// The launcher is `<java.home>/bin/java`: a JRE keeps rt.jar in
/// `<java.home>/lib`, a JDK in `<java.home>/jre/lib`. Failing that, use
/// the runtime next to this library, as the jvm8 executable does.
fn findRuntime(io: std.Io, arena: std.mem.Allocator) ![]const u8 {
    var candidates: std.ArrayList([]const u8) = .empty;
    if (std.process.executableDirPathAlloc(io, arena)) |bin| {
        const home = std.fs.path.dirname(bin) orelse bin;
        try candidates.append(arena, try std.fs.path.join(arena, &.{ home, "lib", "rt.jar" }));
        try candidates.append(arena, try std.fs.path.join(arena, &.{ home, "jre", "lib", "rt.jar" }));
    } else |_| {}
    if (libraryDir(io, arena)) |dir| {
        try candidates.append(arena, try std.fs.path.join(arena, &.{ dir, "..", "..", "jre", "lib", "rt.jar" }));
    }
    for (candidates.items) |p| {
        std.Io.Dir.cwd().access(io, p, .{}) catch continue;
        return p;
    }
    std.debug.print("Error: no Java 8 rt.jar found; pass -Dsun.boot.class.path=<rt.jar>\n", .{});
    return error.Reported;
}

/// The directory holding this library, from the mapping that contains
/// one of its functions.
fn libraryDir(io: std.Io, arena: std.mem.Allocator) ?[]const u8 {
    const maps = std.Io.Dir.cwd().readFileAlloc(io, "/proc/self/maps", arena, .limited(16 << 20)) catch return null;
    const self = @intFromPtr(&libraryDir);
    var lines = std.mem.splitScalar(u8, maps, '\n');
    while (lines.next()) |line| {
        const dash = std.mem.findScalar(u8, line, '-') orelse continue;
        const space = std.mem.findScalarPos(u8, line, dash, ' ') orelse continue;
        const lo = std.fmt.parseInt(usize, line[0..dash], 16) catch continue;
        const hi = std.fmt.parseInt(usize, line[dash + 1 .. space], 16) catch continue;
        if (self < lo or self >= hi) continue;
        const slash = std.mem.findScalar(u8, line, '/') orelse return null;
        return std.fs.path.dirname(line[slash..]);
    }
    return null;
}

/// Exported for the launcher, which finds it with dlsym(RTLD_DEFAULT) to
/// load `sun.launcher.LauncherHelper` and friends without initializing them.
export fn JVM_FindClassFromBootLoader(_: Env, name: [*:0]const u8) callconv(.c) jobject {
    const vm = theVm();
    const cid = vm.loadClassByName(std.mem.span(name)) catch return null;
    return classLocal(vm, cid) catch |e| {
        fail(e);
        return null;
    };
}
