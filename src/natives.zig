//! Native method implementations for the JDK 8 class library (rt.jar).
//!
//! A native receives its arguments as the raw u32 slots of its frame
//! (`this` first for instance methods; long/double occupy two slots, low
//! word first). Those slots are GC roots, so after calling back into Java a
//! native must re-read refs from `args` (or keep them in handles), never
//! reuse a `Ref` loaded before the call.
//!
//! The table can also override non-native Java methods (e.g. to skip
//! loading OS libraries during System initialization).
const std = @import("std");
const Vm = @import("Vm.zig");
const types = @import("types.zig");
const interp = @import("interp.zig");
const Ref = types.Ref;
const ClassId = types.ClassId;
const classfile = @import("classfile.zig");
const Kind = types.Kind;
const Str = @import("StringPool.zig").Str;
const Thread = Vm.Thread;
const Error = Vm.Error;
const NativeFn = Vm.NativeFn;

pub const Entry = struct { []const u8, NativeFn };

const table = std.StaticStringMap(NativeFn).initComptime(all_entries);

/// Classes with at least one entry: methods of other classes need no
/// per-method lookup when they are defined.
const classes_with_natives = blk: {
    @setEvalBranchQuota(1_000_000);
    var kvs: [all_entries.len + 1]struct { []const u8 } = undefined;
    var n: usize = 0;
    for (all_entries) |e| {
        const paren = std.mem.indexOfScalar(u8, e[0], '(').?;
        const dot = std.mem.lastIndexOfScalar(u8, e[0][0..paren], '.').?;
        kvs[n] = .{e[0][0..dot]};
        n += 1;
    }
    kvs[n] = .{"sun/misc/Unsafe"};
    n += 1;
    break :blk std.StaticStringMap(void).initComptime(kvs[0..n]);
};

pub fn classHasNatives(class_name: []const u8) bool {
    return classes_with_natives.has(class_name);
}

const all_entries = [_]Entry{
    // java.lang.Object
    .{ "java/lang/Object.getClass()Ljava/lang/Class;", objectGetClass },
    .{ "java/lang/Object.hashCode()I", objectHashCode },
    .{ "java/lang/Object.clone()Ljava/lang/Object;", objectClone },
    // java.lang.System
    .{ "java/lang/System.arraycopy(Ljava/lang/Object;ILjava/lang/Object;II)V", arraycopy },
    .{ "java/lang/System.currentTimeMillis()J", currentTimeMillis },
    .{ "java/lang/System.nanoTime()J", nanoTime },
    .{ "java/lang/System.identityHashCode(Ljava/lang/Object;)I", identityHashCode },
    .{ "java/lang/System.initProperties(Ljava/util/Properties;)Ljava/util/Properties;", initProperties },
    .{ "java/lang/System.setIn0(Ljava/io/InputStream;)V", setIn0 },
    .{ "java/lang/System.setOut0(Ljava/io/PrintStream;)V", setOut0 },
    .{ "java/lang/System.setErr0(Ljava/io/PrintStream;)V", setErr0 },
    .{ "java/lang/System.mapLibraryName(Ljava/lang/String;)Ljava/lang/String;", returnFirstArg },
    // Overrides of Java methods: no native libraries to load, no signals.
    .{ "java/lang/System.loadLibrary(Ljava/lang/String;)V", noop },
    // java.lang.ClassLoader: the JDK's own sun.misc.Launcher loaders run on
    // these.
    .{ "java/lang/ClassLoader.findBootstrapClass(Ljava/lang/String;)Ljava/lang/Class;", findBootstrapClass },
    .{ "java/lang/ClassLoader.findLoadedClass0(Ljava/lang/String;)Ljava/lang/Class;", findLoadedClass0 },
    .{ "java/lang/ClassLoader.defineClass0(Ljava/lang/String;[BIILjava/security/ProtectionDomain;)Ljava/lang/Class;", defineClass1 },
    .{ "java/lang/ClassLoader.defineClass1(Ljava/lang/String;[BIILjava/security/ProtectionDomain;Ljava/lang/String;)Ljava/lang/Class;", defineClass1 },
    .{ "java/lang/ClassLoader.defineClass2(Ljava/lang/String;Ljava/nio/ByteBuffer;IILjava/security/ProtectionDomain;Ljava/lang/String;)Ljava/lang/Class;", defineClass2 },
    .{ "java/lang/ClassLoader.resolveClass0(Ljava/lang/Class;)V", noop },
    .{ "java/lang/ClassLoader.findBuiltinLib(Ljava/lang/String;)Ljava/lang/String;", returnNull },
    .{ "java/lang/ClassLoader.retrieveDirectives()Ljava/lang/AssertionStatusDirectives;", retrieveDirectives },
    // The class-loading lookup cache (a HotSpot CDS feature) is off.
    .{ "sun/misc/URLClassPath.getLookupCacheURLs(Ljava/lang/ClassLoader;)[Ljava/net/URL;", returnNull },
    .{ "sun/misc/URLClassPath.getLookupCacheForClassLoader(Ljava/lang/ClassLoader;Ljava/lang/String;)[I", returnNull },
    .{ "sun/misc/URLClassPath.knownToNotExist0(Ljava/lang/ClassLoader;Ljava/lang/String;)Z", returnFalse },
    .{ "java/lang/Package.getSystemPackage0(Ljava/lang/String;)Ljava/lang/String;", packageGetSystemPackage0 },
    .{ "java/lang/Package.getSystemPackages0()[Ljava/lang/String;", packageGetSystemPackages0 },
    // java.lang.Class
    .{ "java/lang/Class.getPrimitiveClass(Ljava/lang/String;)Ljava/lang/Class;", classGetPrimitiveClass },
    .{ "java/lang/Class.desiredAssertionStatus0(Ljava/lang/Class;)Z", returnFalse },
    .{ "java/lang/Class.getName0()Ljava/lang/String;", classGetName0 },
    .{ "java/lang/Class.isInterface()Z", classIsInterface },
    .{ "java/lang/Class.isArray()Z", classIsArray },
    .{ "java/lang/Class.isPrimitive()Z", classIsPrimitive },
    .{ "java/lang/Class.getSuperclass()Ljava/lang/Class;", classGetSuperclass },
    .{ "java/lang/Class.getInterfaces0()[Ljava/lang/Class;", classGetInterfaces0 },
    .{ "java/lang/Class.getComponentType()Ljava/lang/Class;", classGetComponentType },
    .{ "java/lang/Class.getModifiers()I", classGetModifiers },
    .{ "java/lang/Class.isInstance(Ljava/lang/Object;)Z", classIsInstance },
    .{ "java/lang/Class.isAssignableFrom(Ljava/lang/Class;)Z", classIsAssignableFrom },
    .{ "java/lang/Class.forName0(Ljava/lang/String;ZLjava/lang/ClassLoader;Ljava/lang/Class;)Ljava/lang/Class;", classForName0 },
    .{ "java/lang/Class.getDeclaredFields0(Z)[Ljava/lang/reflect/Field;", classGetDeclaredFields0 },
    .{ "java/lang/Class.getDeclaredMethods0(Z)[Ljava/lang/reflect/Method;", classGetDeclaredMethods0 },
    .{ "java/lang/Class.getDeclaredConstructors0(Z)[Ljava/lang/reflect/Constructor;", classGetDeclaredConstructors0 },
    .{ "java/lang/Class.getDeclaredClasses0()[Ljava/lang/Class;", classGetDeclaredClasses0 },
    .{ "java/lang/Class.getEnclosingMethod0()[Ljava/lang/Object;", classGetEnclosingMethod0 },
    .{ "java/lang/Class.getDeclaringClass0()Ljava/lang/Class;", classGetDeclaringClass0 },
    .{ "java/lang/Class.getGenericSignature0()Ljava/lang/String;", classGetGenericSignature0 },
    .{ "java/lang/Class.getProtectionDomain0()Ljava/security/ProtectionDomain;", classGetProtectionDomain0 },
    .{ "java/lang/Class.getRawAnnotations()[B", classGetRawAnnotations },
    .{ "java/lang/Class.getRawTypeAnnotations()[B", classGetRawTypeAnnotations },
    .{ "java/lang/Class.getConstantPool()Lsun/reflect/ConstantPool;", classGetConstantPool },
    .{ "sun/reflect/ConstantPool.getSize0(Ljava/lang/Object;)I", cpGetSize },
    .{ "sun/reflect/ConstantPool.getUTF8At0(Ljava/lang/Object;I)Ljava/lang/String;", cpGetUtf8 },
    .{ "sun/reflect/ConstantPool.getIntAt0(Ljava/lang/Object;I)I", cpGetInt },
    .{ "sun/reflect/ConstantPool.getFloatAt0(Ljava/lang/Object;I)F", cpGetFloat },
    .{ "sun/reflect/ConstantPool.getLongAt0(Ljava/lang/Object;I)J", cpGetLong },
    .{ "sun/reflect/ConstantPool.getDoubleAt0(Ljava/lang/Object;I)D", cpGetDouble },
    .{ "sun/reflect/ConstantPool.getStringAt0(Ljava/lang/Object;I)Ljava/lang/String;", cpGetString },
    .{ "sun/reflect/ConstantPool.getClassAt0(Ljava/lang/Object;I)Ljava/lang/Class;", cpGetClass },
    .{ "java/lang/Class.getSigners()[Ljava/lang/Object;", returnNull },
    .{ "java/lang/Class.setSigners([Ljava/lang/Object;)V", noop },
    // java.lang.String / boxes / math
    .{ "java/lang/String.intern()Ljava/lang/String;", stringIntern },
    // Intrinsics: hot JDK leaf methods (HotSpot intrinsifies these too).
    .{ "java/lang/String.hashCode()I", stringHashCode },
    .{ "java/lang/String.equals(Ljava/lang/Object;)Z", stringEquals },
    .{ "java/util/Arrays.copyOf([CI)[C", ArraysCopy(.char).copyOf },
    .{ "java/util/Arrays.copyOfRange([CII)[C", ArraysCopy(.char).copyOfRange },
    .{ "java/util/Arrays.copyOf([BI)[B", ArraysCopy(.byte).copyOf },
    .{ "java/util/Arrays.copyOfRange([BII)[B", ArraysCopy(.byte).copyOfRange },
    .{ "java/util/Arrays.copyOf([II)[I", ArraysCopy(.int).copyOf },
    .{ "java/util/Arrays.copyOfRange([III)[I", ArraysCopy(.int).copyOfRange },
    .{ "java/lang/Float.floatToRawIntBits(F)I", returnFirstArg },
    .{ "java/lang/Float.intBitsToFloat(I)F", returnFirstArg },
    .{ "java/lang/Double.doubleToRawLongBits(D)J", returnFirstLong },
    .{ "java/lang/Double.longBitsToDouble(J)D", returnFirstLong },
    .{ "java/lang/StrictMath.sin(D)D", mathFn(M.sin) },
    .{ "java/lang/StrictMath.cos(D)D", mathFn(M.cos) },
    .{ "java/lang/StrictMath.tan(D)D", mathFn(M.tan) },
    .{ "java/lang/StrictMath.asin(D)D", mathFn(M.asin) },
    .{ "java/lang/StrictMath.acos(D)D", mathFn(M.acos) },
    .{ "java/lang/StrictMath.atan(D)D", mathFn(M.atan) },
    .{ "java/lang/StrictMath.exp(D)D", mathFn(M.exp) },
    .{ "java/lang/StrictMath.log(D)D", mathFn(M.log) },
    .{ "java/lang/StrictMath.log10(D)D", mathFn(M.log10) },
    .{ "java/lang/StrictMath.sqrt(D)D", mathFn(M.sqrt) },
    .{ "java/lang/StrictMath.cbrt(D)D", mathFn(M.cbrt) },
    .{ "java/lang/StrictMath.sinh(D)D", mathFn(M.sinh) },
    .{ "java/lang/StrictMath.cosh(D)D", mathFn(M.cosh) },
    .{ "java/lang/StrictMath.tanh(D)D", mathFn(M.tanh) },
    .{ "java/lang/StrictMath.expm1(D)D", mathFn(M.expm1) },
    .{ "java/lang/StrictMath.log1p(D)D", mathFn(M.log1p) },
    .{ "java/lang/StrictMath.IEEEremainder(DD)D", mathFn2(M.ieeeRemainder) },
    .{ "java/lang/StrictMath.atan2(DD)D", mathFn2(M.atan2) },
    .{ "java/lang/StrictMath.pow(DD)D", mathFn2(M.pow) },
    .{ "java/lang/StrictMath.hypot(DD)D", mathFn2(M.hypot) },
    // java.lang.Thread
    .{ "java/lang/Thread.setPriority0(I)V", noop },
    .{ "java/lang/Thread.setNativeName(Ljava/lang/String;)V", noop },
    // java.lang.Throwable
    .{ "java/lang/Throwable.fillInStackTrace(I)Ljava/lang/Throwable;", throwableFillInStackTrace },
    .{ "java/lang/Throwable.getStackTraceDepth()I", throwableGetStackTraceDepth },
    .{ "java/lang/Throwable.getStackTraceElement(I)Ljava/lang/StackTraceElement;", throwableGetStackTraceElement },
    // java.lang.Runtime / Shutdown
    .{ "java/lang/Runtime.availableProcessors()I", returnOne },
    .{ "java/lang/Runtime.freeMemory()J", runtimeFreeMemory },
    .{ "java/lang/Runtime.totalMemory()J", runtimeTotalMemory },
    .{ "java/lang/Runtime.maxMemory()J", runtimeMaxMemory },
    .{ "java/lang/Runtime.gc()V", runtimeGc },
    .{ "java/lang/Runtime.runFinalization0()V", noop },
    .{ "java/lang/Shutdown.beforeHalt()V", noop },
    .{ "java/lang/Shutdown.halt0(I)V", shutdownHalt0 },
    // java.lang.reflect.Array
    .{ "java/lang/reflect/Array.newArray(Ljava/lang/Class;I)Ljava/lang/Object;", arrayNewArray },
    .{ "java/lang/reflect/Array.getLength(Ljava/lang/Object;)I", arrayGetLength },
    .{ "java/lang/reflect/Array.get(Ljava/lang/Object;I)Ljava/lang/Object;", arrayGet },
    .{ "java/lang/reflect/Array.getBoolean(Ljava/lang/Object;I)Z", arrayGetAs(.boolean) },
    .{ "java/lang/reflect/Array.getByte(Ljava/lang/Object;I)B", arrayGetAs(.byte) },
    .{ "java/lang/reflect/Array.getChar(Ljava/lang/Object;I)C", arrayGetAs(.char) },
    .{ "java/lang/reflect/Array.getShort(Ljava/lang/Object;I)S", arrayGetAs(.short) },
    .{ "java/lang/reflect/Array.getInt(Ljava/lang/Object;I)I", arrayGetAs(.int) },
    .{ "java/lang/reflect/Array.getLong(Ljava/lang/Object;I)J", arrayGetAs(.long) },
    .{ "java/lang/reflect/Array.getFloat(Ljava/lang/Object;I)F", arrayGetAs(.float) },
    .{ "java/lang/reflect/Array.getDouble(Ljava/lang/Object;I)D", arrayGetAs(.double) },
    .{ "java/lang/reflect/Array.set(Ljava/lang/Object;ILjava/lang/Object;)V", arraySet },
    .{ "java/lang/reflect/Array.setBoolean(Ljava/lang/Object;IZ)V", arraySetAs(.boolean) },
    .{ "java/lang/reflect/Array.setByte(Ljava/lang/Object;IB)V", arraySetAs(.byte) },
    .{ "java/lang/reflect/Array.setChar(Ljava/lang/Object;IC)V", arraySetAs(.char) },
    .{ "java/lang/reflect/Array.setShort(Ljava/lang/Object;IS)V", arraySetAs(.short) },
    .{ "java/lang/reflect/Array.setInt(Ljava/lang/Object;II)V", arraySetAs(.int) },
    .{ "java/lang/reflect/Array.setLong(Ljava/lang/Object;IJ)V", arraySetAs(.long) },
    .{ "java/lang/reflect/Array.setFloat(Ljava/lang/Object;IF)V", arraySetAs(.float) },
    .{ "java/lang/reflect/Array.setDouble(Ljava/lang/Object;ID)V", arraySetAs(.double) },
    .{ "java/lang/reflect/Array.multiNewArray(Ljava/lang/Class;[I)Ljava/lang/Object;", arrayMultiNewArray },
    // reflection
    .{ "sun/reflect/Reflection.getCallerClass()Ljava/lang/Class;", reflectionGetCallerClass },
    .{ "java/lang/SecurityManager.getClassContext()[Ljava/lang/Class;", securityGetClassContext },
    .{ "sun/reflect/Reflection.getCallerClass(I)Ljava/lang/Class;", reflectionGetCallerClassDepth },
    .{ "sun/reflect/Reflection.getClassAccessFlags(Ljava/lang/Class;)I", classGetAccessFlags },
    .{ "sun/reflect/NativeConstructorAccessorImpl.newInstance0(Ljava/lang/reflect/Constructor;[Ljava/lang/Object;)Ljava/lang/Object;", constructorNewInstance0 },
    .{ "sun/reflect/NativeMethodAccessorImpl.invoke0(Ljava/lang/reflect/Method;Ljava/lang/Object;[Ljava/lang/Object;)Ljava/lang/Object;", methodInvoke0 },
    // security
    .{ "java/security/AccessController.doPrivileged(Ljava/security/PrivilegedAction;)Ljava/lang/Object;", doPrivileged },
    .{ "java/security/AccessController.doPrivileged(Ljava/security/PrivilegedAction;Ljava/security/AccessControlContext;)Ljava/lang/Object;", doPrivileged },
    .{ "java/security/AccessController.doPrivileged(Ljava/security/PrivilegedExceptionAction;)Ljava/lang/Object;", doPrivileged },
    .{ "java/security/AccessController.doPrivileged(Ljava/security/PrivilegedExceptionAction;Ljava/security/AccessControlContext;)Ljava/lang/Object;", doPrivileged },
    .{ "java/security/AccessController.getStackAccessControlContext()Ljava/security/AccessControlContext;", returnNull },
    .{ "java/security/AccessController.getInheritedAccessControlContext()Ljava/security/AccessControlContext;", returnNull },
    // sun.misc
    .{ "sun/misc/VM.initialize()V", noop },
    .{ "sun/misc/VM.latestUserDefinedLoader0()Ljava/lang/ClassLoader;", latestUserDefinedLoader0 },
    .{ "java/util/concurrent/atomic/AtomicLong.VMSupportsCS8()Z", returnTrue },
    .{ "sun/misc/GC.maxObjectInspectionAge()J", returnZero },
    // No MethodParameters / type annotations are kept: Java falls back to
    // synthesized parameter names and empty type annotations.
    .{ "java/lang/reflect/Executable.getParameters0()[Ljava/lang/reflect/Parameter;", returnNull },
    .{ "java/lang/reflect/Executable.getTypeAnnotationBytes0()[B", returnNull },
    .{ "java/lang/reflect/Field.getTypeAnnotationBytes0()[B", returnNull },
    .{ "java/nio/Bits.copySwapMemory0(Ljava/lang/Object;JLjava/lang/Object;JJJ)V", bitsCopySwapMemory },
    .{ "java/io/Console.istty()Z", consoleIsTty },
    .{ "java/io/Console.encoding()Ljava/lang/String;", returnNull },
    .{ "java/io/Console.echo(Z)Z", consoleEcho },
    .{ "sun/reflect/ConstantPool.getMemberRefInfoAt0(Ljava/lang/Object;I)[Ljava/lang/String;", cpGetMemberRefInfo },
} ++ unsafe_natives ++ @import("natives_io.zig").entries ++ @import("natives_zip.zig").entries ++ @import("natives_nio.zig").entries ++ @import("natives_mgmt.zig").entries ++ @import("natives_net.zig").entries ++ @import("natives_process.zig").entries ++ @import("threads.zig").entries ++ @import("invoke.zig").entries;

/// Look up the implementation for `class.name desc`.
pub fn lookup(class_name: []const u8, name: []const u8, desc: []const u8) ?NativeFn {
    var buf: [512]u8 = undefined;
    const key = std.fmt.bufPrint(&buf, "{s}.{s}{s}", .{ class_name, name, desc }) catch return null;
    if (table.get(key)) |f| return f;
    if (std.mem.eql(u8, class_name, "sun/misc/Unsafe")) {
        // Remaining Unsafe accessors are generated from their names.
        return unsafeAccessor(name, desc);
    }
    return null;
}

// ------------------------------------------------------------- helpers

pub inline fn ref(args: []const u32, i: usize) Ref {
    return .from(args[i]);
}
pub inline fn int(args: []const u32, i: usize) i32 {
    return @bitCast(args[i]);
}
pub inline fn long(args: []const u32, i: usize) u64 {
    return (@as(u64, args[i + 1]) << 32) | args[i];
}
pub inline fn retRef(r: Ref) u64 {
    return r.raw();
}
pub inline fn retInt(v: i32) u64 {
    return @as(u32, @bitCast(v));
}
pub inline fn retBool(v: bool) u64 {
    return @intFromBool(v);
}
pub inline fn retDouble(v: f64) u64 {
    return @bitCast(v);
}

fn mirrorClass(vm: *Vm, args: []const u32) *Vm.Class {
    return vm.class(vm.classFromMirror(ref(args, 0)));
}

/// "java.lang.String" from a ClassId.
fn javaName(vm: *Vm, gpa: std.mem.Allocator, cid: ClassId) ![]u8 {
    const name = try gpa.dupe(u8, vm.str(vm.class(cid).name));
    std.mem.replaceScalar(u8, name, '/', '.');
    return name;
}

fn setStatic(vm: *Vm, t: *Thread, class_name: []const u8, name: []const u8, desc: []const u8, v: Ref) Error!void {
    const cid = try vm.loadOrThrow(t, try vm.intern(class_name));
    const f = vm.findField(cid, try vm.intern(name), try vm.intern(desc)) orelse return error.InternalError;
    vm.class(f.class).statics[f.offset] = v.raw();
}

// ------------------------------------------------------------- trivial

pub fn noop(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 0;
}
pub fn returnNull(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 0;
}
pub fn returnZero(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 0;
}
pub fn returnFalse(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 0;
}
pub fn returnTrue(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 1;
}
pub fn returnOne(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 1;
}
fn returnFirstArg(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return args[0];
}
fn returnFirstLong(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return long(args, 0);
}

fn mathFn(comptime f: fn (f64) f64) NativeFn {
    return struct {
        fn n(_: *Vm, _: *Thread, args: []u32) Error!u64 {
            return retDouble(f(@bitCast(long(args, 0))));
        }
    }.n;
}
fn mathFn2(comptime f: fn (f64, f64) f64) NativeFn {
    return struct {
        fn n(_: *Vm, _: *Thread, args: []u32) Error!u64 {
            return retDouble(f(@bitCast(long(args, 0)), @bitCast(long(args, 2))));
        }
    }.n;
}

/// Concrete f64 wrappers (several std.math functions are generic).
const M = struct {
    fn sin(x: f64) f64 {
        return @sin(x);
    }
    fn cos(x: f64) f64 {
        return @cos(x);
    }
    fn tan(x: f64) f64 {
        return @tan(x);
    }
    fn asin(x: f64) f64 {
        return std.math.asin(x);
    }
    fn acos(x: f64) f64 {
        return std.math.acos(x);
    }
    fn atan(x: f64) f64 {
        return std.math.atan(x);
    }
    fn exp(x: f64) f64 {
        return @exp(x);
    }
    fn log(x: f64) f64 {
        return @log(x);
    }
    fn log10(x: f64) f64 {
        return @log10(x);
    }
    fn sqrt(x: f64) f64 {
        return @sqrt(x);
    }
    fn cbrt(x: f64) f64 {
        return std.math.cbrt(x);
    }
    fn sinh(x: f64) f64 {
        return std.math.sinh(x);
    }
    fn cosh(x: f64) f64 {
        return std.math.cosh(x);
    }
    fn tanh(x: f64) f64 {
        return std.math.tanh(x);
    }
    fn expm1(x: f64) f64 {
        return std.math.expm1(x);
    }
    fn log1p(x: f64) f64 {
        return std.math.log1p(x);
    }
    fn atan2(y: f64, x: f64) f64 {
        return std.math.atan2(y, x);
    }
    fn pow(a: f64, b: f64) f64 {
        return std.math.pow(f64, a, b);
    }
    fn hypot(a: f64, b: f64) f64 {
        return std.math.hypot(a, b);
    }
    fn ieeeRemainder(a: f64, b: f64) f64 {
        return a - b * @round(a / b);
    }
};

// ------------------------------------------------------------- Object

fn objectGetClass(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return retRef(try vm.mirror(t, vm.heap.classOf(ref(args, 0))));
}

fn objectHashCode(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retInt(vm.heap.identityHash(vm, ref(args, 0)));
}

fn identityHashCode(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    if (ref(args, 0) == .null) return 0;
    return retInt(vm.heap.identityHash(vm, ref(args, 0)));
}

fn objectClone(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const obj = ref(args, 0);
    const cid = vm.heap.classOf(obj);
    const c = vm.class(cid);
    if (c.kind != .array) {
        const cloneable = try vm.loadOrThrow(t, vm.names.cloneable);
        if (!vm.implements(cid, cloneable))
            return vm.throwFmt(t, "java/lang/CloneNotSupportedException", "{f}", .{interp.dotted(vm, cid)});
    }
    return retRef(try vm.cloneObject(t, obj));
}

// ------------------------------------------------------------- System

fn arraycopy(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const src = ref(args, 0);
    const src_pos = int(args, 1);
    const dst = ref(args, 2);
    const dst_pos = int(args, 3);
    const len = int(args, 4);
    if (src == .null or dst == .null) return vm.throwNpe(t);
    const h = &vm.heap;
    const sc = vm.class(h.classOf(src));
    const dc = vm.class(h.classOf(dst));
    if (sc.kind != .array or dc.kind != .array) return vm.throw(t, "java/lang/ArrayStoreException", "arraycopy: not an array");
    if (sc.elem != dc.elem) return vm.throw(t, "java/lang/ArrayStoreException", "arraycopy: type mismatch");
    if (src_pos < 0 or dst_pos < 0 or len < 0 or
        @as(i64, src_pos) + len > h.arrayLength(src) or @as(i64, dst_pos) + len > h.arrayLength(dst))
        return vm.throw(t, "java/lang/ArrayIndexOutOfBoundsException", "arraycopy: last source index out of bounds");
    if (len == 0) return 0;
    const esize = sc.elem.bytes();
    const sp: usize = @intCast(src_pos);
    const dp: usize = @intCast(dst_pos);
    const n: usize = @intCast(len);
    if (sc.elem == .ref and src != dst and !vm.isAssignable(h.classOf(src), h.classOf(dst))) {
        // Element-wise store check.
        const comp = dc.component;
        const s = h.arrayData(u32, src);
        const d = h.arrayData(u32, dst);
        for (0..n) |i| {
            const v: Ref = .from(s[sp + i]);
            if (v != .null and !vm.isAssignable(h.classOf(v), comp))
                return vm.throw(t, "java/lang/ArrayStoreException", "arraycopy: element type mismatch");
            d[dp + i] = v.raw();
        }
        h.barrierAll(dst);
        return 0;
    }
    const sbytes = h.bytes(src) + 8 + sp * esize;
    const dbytes = h.bytes(dst) + 8 + dp * esize;
    // Overlap-safe copy.
    if (@intFromPtr(dbytes) < @intFromPtr(sbytes))
        std.mem.copyForwards(u8, dbytes[0 .. n * esize], sbytes[0 .. n * esize])
    else
        std.mem.copyBackwards(u8, dbytes[0 .. n * esize], sbytes[0 .. n * esize]);
    if (sc.elem == .ref and n > 0) h.barrierAll(dst);
    return 0;
}

fn currentTimeMillis(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    const ts = std.Io.Timestamp.now(vm.io, .real);
    return @bitCast(@as(i64, @intCast(@divFloor(ts.toNanoseconds(), std.time.ns_per_ms))));
}

fn nanoTime(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    const ts = std.Io.Timestamp.now(vm.io, .awake);
    return @bitCast(@as(i64, @truncate(ts.toNanoseconds())));
}

fn initProperties(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const cwd: [:0]u8 = std.process.currentPathAlloc(vm.io, vm.gpa) catch try vm.gpa.dupeSentinel(u8, "/", 0);
    defer vm.gpa.free(cwd);
    const props = [_][2][]const u8{
        .{ "java.version", "1.8.0" },
        .{ "java.vendor", "zig-jvm8" },
        .{ "java.vendor.url", "https://ziglang.org" },
        .{ "java.home", vm.java_home },
        .{ "java.class.version", "52.0" },
        .{ "java.class.path", vm.main_class_path },
        .{ "sun.boot.class.path", vm.boot_class_path },
        .{ "java.ext.dirs", vm.ext_dirs },
        .{ "java.library.path", "" },
        .{ "java.vm.name", "zig-jvm8 interpreter" },
        .{ "java.vm.version", "0.1" },
        .{ "java.vm.vendor", "zig-jvm8" },
        .{ "java.vm.specification.version", "1.8" },
        .{ "java.specification.version", "1.8" },
        .{ "java.runtime.version", "1.8.0" },
        .{ "java.runtime.name", "zig-jvm8" },
        .{ "java.io.tmpdir", "/tmp" },
        .{ "os.name", "Linux" },
        .{ "os.arch", "amd64" },
        .{ "os.version", "" },
        .{ "file.separator", "/" },
        .{ "path.separator", ":" },
        .{ "line.separator", "\n" },
        .{ "file.encoding", "UTF-8" },
        .{ "sun.jnu.encoding", "UTF-8" },
        .{ "sun.stdout.encoding", "UTF-8" },
        .{ "sun.stderr.encoding", "UTF-8" },
        .{ "user.dir", cwd },
        .{ "user.home", "/" },
        .{ "user.name", "java" },
        .{ "user.language", "en" },
        .{ "sun.arch.data.model", "64" },
        .{ "sun.cpu.endian", "little" },
        // No libunpack: Pack200 uses its pure-Java unpacker.
        .{ "com.sun.java.util.jar.pack.disable.native", "true" },
    };
    for ([2][]const [2][]const u8{ &props, vm.user_props }) |list| for (list) |kv| {
        // Strings are fresh refs; they go straight into argument slots, so
        // no handles are needed. `args[0]` is GC-updated between calls.
        const k = try vm.newString(t, kv[0]);
        const kh = try vm.pushHandle(k);
        defer vm.popHandles(kh);
        const v = try vm.newString(t, kv[1]);
        _ = try vm.callVirtual(t, ref(args, 0), "setProperty", "(Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;", &.{
            .{ .ref = ref(args, 0) }, .{ .ref = vm.handle(kh) }, .{ .ref = v },
        });
    };
    return args[0];
}

fn setIn0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    try setStatic(vm, t, "java/lang/System", "in", "Ljava/io/InputStream;", ref(args, 0));
    return 0;
}
fn setOut0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    try setStatic(vm, t, "java/lang/System", "out", "Ljava/io/PrintStream;", ref(args, 0));
    return 0;
}
fn setErr0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    try setStatic(vm, t, "java/lang/System", "err", "Ljava/io/PrintStream;", ref(args, 0));
    return 0;
}

fn internalName(vm: *Vm, s: Ref) Error![]u8 {
    const name = try vm.stringToUtf8(vm.gpa, s, true);
    std.mem.replaceScalar(u8, name, '.', '/');
    return name;
}

/// findBootstrapClass(name): the boot loader's class or null.
fn findBootstrapClass(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const name = try internalName(vm, ref(args, 1));
    defer vm.gpa.free(name);
    const cid = vm.loadClassByName(name) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return 0,
    };
    return retRef(try vm.mirror(t, cid));
}

fn findLoadedClass0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const loader = try vm.loaderId(ref(args, 0));
    const name = try internalName(vm, ref(args, 1));
    defer vm.gpa.free(name);
    const cid = vm.findLoaded(loader, try vm.intern(name)) orelse return 0;
    return retRef(try vm.mirror(t, cid));
}

/// defineClass0/1(name, byte[] b, off, len, pd[, source])
fn defineClass1(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const arr = ref(args, 2);
    if (arr == .null) return vm.throwNpe(t);
    const off = int(args, 3);
    const len = int(args, 4);
    if (off < 0 or len < 0 or @as(i64, off) + len > vm.heap.arrayLength(arr)) return vm.throw(t, "java/lang/ArrayIndexOutOfBoundsException", null);
    // Copy: parsing allocates, and loading superclasses runs Java code.
    const bytes = try vm.gpa.dupe(u8, @as([*]const u8, @ptrCast(vm.heap.arrayData(u8, arr).ptr))[@intCast(off)..][0..@intCast(len)]);
    defer vm.gpa.free(bytes);
    return defineFrom(vm, t, args, bytes);
}

/// defineClass2(name, ByteBuffer b, off, len, pd, source): a direct buffer.
fn defineClass2(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const bb = ref(args, 2);
    if (bb == .null) return vm.throwNpe(t);
    const addr = vm.heap.get(u64, bb, try vm.fieldOffset("java/nio/Buffer", "address", "J"));
    if (addr == 0) return vm.throw(t, "java/lang/UnsupportedOperationException", "defineClass from a heap ByteBuffer");
    const p: [*]const u8 = @ptrFromInt(@as(usize, @intCast(addr)));
    const bytes = try vm.gpa.dupe(u8, p[@intCast(int(args, 3))..][0..@intCast(int(args, 4))]);
    defer vm.gpa.free(bytes);
    return defineFrom(vm, t, args, bytes);
}

fn defineFrom(vm: *Vm, t: *Thread, args: []u32, bytes: []const u8) Error!u64 {
    const loader = try vm.loaderId(ref(args, 0));
    const name: ?[]u8 = if (ref(args, 1) == .null) null else try internalName(vm, ref(args, 1));
    defer if (name) |n| vm.gpa.free(n);
    const cid = try vm.defineClassFrom(t, loader, bytes, name, ref(args, 5));
    return retRef(try vm.mirror(t, cid));
}

/// No -ea/-da: every directive list is empty.
fn retrieveDirectives(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    const cid = try vm.loadOrThrow(t, try vm.intern("java/lang/AssertionStatusDirectives"));
    try vm.initClass(t, cid);
    const h = try vm.pushHandle(try vm.newObject(t, cid));
    defer vm.popHandles(h);
    const sa = vm.loadClassByName("[Ljava/lang/String;") catch return error.InternalError;
    const c = "java/lang/AssertionStatusDirectives";
    inline for (.{ .{ "classes", "[Ljava/lang/String;" }, .{ "packages", "[Ljava/lang/String;" } }) |fd| {
        const arr = try vm.newArray(t, sa, 0);
        vm.heap.setRef(vm.handle(h), try vm.fieldOffset(c, fd[0], fd[1]), arr);
    }
    inline for (.{ "classEnabled", "packageEnabled" }) |fname| {
        const arr = try vm.newPrimitiveArray(t, .boolean, 0);
        vm.heap.setRef(vm.handle(h), try vm.fieldOffset(c, fname, "[Z"), arr);
    }
    return retRef(vm.handle(h));
}

/// The boot class path entry a package's classes came from (for
/// Package.getPackage of boot packages), or null if none was loaded.
fn packageGetSystemPackage0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const pkg = try vm.stringToUtf8(vm.gpa, ref(args, 0), true);
    defer vm.gpa.free(pkg);
    const name = vm.strings.find(std.mem.trimEnd(u8, pkg, "/")) orelse return 0;
    if (!vm.boot_packages.contains(name)) return 0;
    const boot = vm.boot_class_path;
    return retRef(try vm.newString(t, boot[0 .. std.mem.findScalar(u8, boot, ':') orelse boot.len]));
}

fn packageGetSystemPackages0(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    const sa = vm.loadClassByName("[Ljava/lang/String;") catch return error.InternalError;
    const pkgs = vm.boot_packages.keys();
    const h = try vm.pushHandle(try vm.newArray(t, sa, @intCast(pkgs.len)));
    defer vm.popHandles(h);
    for (pkgs, 0..) |pkg, i| {
        const with_slash = try std.mem.concat(vm.gpa, u8, &.{ vm.str(pkg), "/" });
        defer vm.gpa.free(with_slash);
        const str = try vm.newString(t, with_slash);
        vm.heap.arraySetRef(vm.handle(h), i, str.raw());
    }
    return retRef(vm.handle(h));
}

fn packageOf(name: []const u8) []const u8 {
    return name[0 .. std.mem.findScalarLast(u8, name, '/') orelse 0];
}

/// The loader of the innermost frame whose class has a non-boot loader.
fn latestUserDefinedLoader0(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    const frames = t.frames.items;
    var i = frames.len;
    while (i > 0) {
        i -= 1;
        const loader = vm.class(frames[i].method.class).loader;
        if (loader != 0) return retRef(vm.loaderRef(loader));
    }
    return 0;
}

// ------------------------------------------------------------- Class

fn classGetPrimitiveClass(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const name = try vm.stringToUtf8(vm.gpa, ref(args, 0), false);
    defer vm.gpa.free(name);
    const kinds = [_]Kind{ .boolean, .byte, .char, .short, .int, .float, .long, .double, .void };
    for (kinds) |k| if (std.mem.eql(u8, name, k.primitiveName())) {
        const cid = vm.primitiveClass(k) catch return error.InternalError;
        return retRef(try vm.mirror(t, cid));
    };
    return vm.throw(t, "java/lang/IllegalArgumentException", name);
}

fn classGetName0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const name = try javaName(vm, vm.gpa, vm.classFromMirror(ref(args, 0)));
    defer vm.gpa.free(name);
    return retRef(try vm.newString(t, name));
}

fn classIsInterface(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retBool(mirrorClass(vm, args).isInterface());
}
fn classIsArray(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retBool(mirrorClass(vm, args).kind == .array);
}
fn classIsPrimitive(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retBool(mirrorClass(vm, args).kind == .primitive);
}

fn classGetSuperclass(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const c = mirrorClass(vm, args);
    if (c.super == .none or c.isInterface()) return 0;
    return retRef(try vm.mirror(t, c.super));
}

fn classGetComponentType(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const c = mirrorClass(vm, args);
    if (c.kind != .array) return 0;
    return retRef(try vm.mirror(t, c.component));
}

fn classGetModifiers(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const c = mirrorClass(vm, args);
    // Nested classes report the flags from their InnerClasses entry
    // (which carry private/protected/static).
    if (c.nesting) |n| if (n.inner_flags != 0) return n.inner_flags & ~@as(u16, 0x20);
    const flags: u16 = @backingInt(c.flags);
    return flags & ~@as(u16, 0x20); // drop ACC_SUPER
}

fn classGetAccessFlags(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const flags: u16 = @backingInt(mirrorClass(vm, args).flags);
    return flags;
}

fn classIsInstance(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const obj = ref(args, 1);
    if (obj == .null) return 0;
    return retBool(vm.isAssignable(vm.heap.classOf(obj), vm.classFromMirror(ref(args, 0))));
}

fn classIsAssignableFrom(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    if (ref(args, 1) == .null) return vm.throwNpe(t);
    return retBool(vm.isAssignable(vm.classFromMirror(ref(args, 1)), vm.classFromMirror(ref(args, 0))));
}

/// forName0(name, initialize, loader, caller)
fn classForName0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    if (ref(args, 0) == .null) return vm.throwNpe(t);
    const name = try internalName(vm, ref(args, 0));
    defer vm.gpa.free(name);
    const loader = try vm.loaderId(ref(args, 2));
    if (name.len == 0 or (name[0] != '[' and std.mem.findScalar(u8, name, ';') != null)) {
        return vm.throw(t, "java/lang/ClassNotFoundException", null);
    }
    const cid: ClassId = if (loader == 0) vm.loadClassByName(name) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.ClassFormatError => return vm.throwFmt(t, "java/lang/ClassFormatError", "{s}", .{name}),
        else => {
            std.mem.replaceScalar(u8, name, '/', '.');
            return vm.throw(t, "java/lang/ClassNotFoundException", name);
        },
    } else try vm.loadClassFrom(t, loader, try vm.intern(name), false);
    if (args[1] != 0) try vm.initClass(t, cid);
    return retRef(try vm.mirror(t, cid));
}

fn classGetProtectionDomain0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retRef(mirrorClass(vm, args).protection_domain);
}

fn classGetInterfaces0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const c = mirrorClass(vm, args);
    const arr = try newClassArray(vm, t, c.interfaces.len);
    for (c.interfaces, 0..) |iface, i| {
        const m = try vm.mirror(t, iface);
        vm.heap.arraySetRef(arr, i, m.raw());
    }
    return retRef(arr);
}

fn classGetDeclaringClass0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const n = mirrorClass(vm, args).nesting orelse return 0;
    if (n.outer == .empty) return 0;
    const c = mirrorClass(vm, args);
    return retRef(try vm.mirror(t, try vm.loadClassFrom(t, c.loader, n.outer, true)));
}

/// [enclosing class, method name, method descriptor] or null.
fn classGetEnclosingMethod0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const n = mirrorClass(vm, args).nesting orelse return 0;
    if (n.enclosing_class == .empty) return 0;
    const oa = vm.loadClassByName("[Ljava/lang/Object;") catch return error.InternalError;
    const arr_h = try vm.pushHandle(try vm.newArray(t, oa, 3));
    defer vm.popHandles(arr_h);
    const cls = try vm.mirror(t, try vm.loadClassFrom(t, mirrorClass(vm, args).loader, n.enclosing_class, true));
    vm.heap.arraySetRef(vm.handle(arr_h), 0, cls.raw());
    if (n.enclosing_method_name != .empty) {
        const name = try vm.internedString(vm.str(n.enclosing_method_name));
        vm.heap.arraySetRef(vm.handle(arr_h), 1, name.raw());
        const desc = try vm.internedString(vm.str(n.enclosing_method_desc));
        vm.heap.arraySetRef(vm.handle(arr_h), 2, desc.raw());
    }
    return retRef(vm.handle(arr_h));
}

/// Member classes from the InnerClasses attribute, loaded through the
/// declaring class's loader.
fn classGetDeclaredClasses0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const c = mirrorClass(vm, args);
    const members: []const Str = if (c.nesting) |n| n.members else &.{};
    const loader = c.loader;
    const h0: u32 = @intCast(vm.handles.items.len);
    defer vm.popHandles(h0);
    for (members) |name| {
        const cid = try vm.loadClassFrom(t, loader, name, true);
        _ = try vm.pushHandle(try vm.mirror(t, cid));
    }
    const arr = try newClassArray(vm, t, members.len);
    for (vm.handles.items[h0..], 0..) |m, i| vm.heap.arraySetRef(arr, i, m.raw());
    return retRef(arr);
}

// ------------------------------------------------------------- annotations

const ExtraKind = enum { annotations, param_annotations, annotation_default, type_annotations };

/// A byte[] copy of an attribute body from `extra`, or null if absent.
fn annotationBytes(vm: *Vm, t: *Thread, extra: ?*const classfile.Extra, comptime which: ExtraKind) Error!Ref {
    const e = extra orelse return .null;
    const bytes = @field(e, @tagName(which));
    if (bytes.len == 0) return .null;
    const arr = try vm.newPrimitiveArray(t, .byte, @intCast(bytes.len));
    @memcpy(vm.heap.arrayData(u8, arr), bytes);
    return arr;
}

fn signatureString(vm: *Vm, extra: ?*const classfile.Extra) Error!Ref {
    const e = extra orelse return .null;
    if (e.signature == .empty) return .null;
    return vm.internedString(vm.str(e.signature));
}

/// Class[] of a method's Exceptions attribute.
fn exceptionTypes(vm: *Vm, t: *Thread, cid: ClassId, extra: ?*const classfile.Extra) Error!Ref {
    const list: []const u16 = if (extra) |e| e.exceptions else &.{};
    const h = try vm.pushHandle(try newClassArray(vm, t, list.len));
    defer vm.popHandles(h);
    for (list, 0..) |idx, i| {
        const ex = try vm.resolveClass(t, vm.class(cid), idx);
        const m = try vm.mirror(t, ex);
        vm.heap.arraySetRef(vm.handle(h), i, m.raw());
    }
    return vm.handle(h);
}

fn classOfMirrorArg(vm: *Vm, args: []const u32) *Vm.Class {
    return vm.class(vm.classFromMirror(ref(args, 0)));
}

fn classGetRawAnnotations(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return retRef(try annotationBytes(vm, t, classOfMirrorArg(vm, args).extra, .annotations));
}

fn classGetRawTypeAnnotations(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return retRef(try annotationBytes(vm, t, classOfMirrorArg(vm, args).extra, .type_annotations));
}

fn classGetGenericSignature0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retRef(try signatureString(vm, classOfMirrorArg(vm, args).extra));
}

/// A sun.reflect.ConstantPool whose constantPoolOop is the class mirror.
fn classGetConstantPool(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const cid = try vm.loadOrThrow(t, try vm.intern("sun/reflect/ConstantPool"));
    try vm.initClass(t, cid);
    const obj = try vm.newObject(t, cid);
    vm.heap.setRef(obj, try vm.fieldOffset("sun/reflect/ConstantPool", "constantPoolOop", "Ljava/lang/Object;"), ref(args, 0));
    return retRef(obj);
}

/// sun.reflect.ConstantPool natives: (this, constantPoolOop, index).
fn cpOf(vm: *Vm, t: *Thread, args: []const u32, want: []const classfile.Tag) Error!struct { c: *Vm.Class, i: u16 } {
    const c = vm.class(vm.classFromMirror(ref(args, 1)));
    const idx = int(args, 2);
    if (idx <= 0 or idx >= c.cp.entries.len) return vm.throw(t, "java/lang/IllegalArgumentException", "Constant pool index out of bounds");
    const i: u16 = @intCast(idx);
    const tag = c.cp.tag(i);
    for (want) |w| if (tag == w) return .{ .c = c, .i = i };
    return vm.throw(t, "java/lang/IllegalArgumentException", "Wrong type at constant pool index");
}

fn cpGetUtf8(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{.utf8});
    return retRef(try vm.internedString(vm.str(e.c.cp.utf8(e.i))));
}
fn cpGetInt(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{.integer});
    return e.c.cp.data(e.i);
}
fn cpGetFloat(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{.float});
    return e.c.cp.data(e.i);
}
fn cpGetLong(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{.long});
    return e.c.cp.long(e.i);
}
fn cpGetDouble(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{.double});
    return e.c.cp.long(e.i);
}
fn cpGetString(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{ .string, .string_resolved });
    return retRef(try vm.resolveString(e.c, e.i));
}
fn cpGetClass(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{ .class, .class_resolved });
    return retRef(try vm.mirror(t, try vm.resolveClass(t, e.c, e.i)));
}
fn cpGetSize(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return vm.class(vm.classFromMirror(ref(args, 1))).cp.entries.len;
}

fn newClassArray(vm: *Vm, t: *Thread, len: usize) Error!Ref {
    const ac = vm.loadClassByName("[Ljava/lang/Class;") catch return error.InternalError;
    return vm.newArray(t, ac, @intCast(len));
}

/// Class mirror for a field/return descriptor, seen from `loader`.
fn typeMirror(vm: *Vm, t: *Thread, loader: u32, desc: []const u8) Error!Ref {
    return vm.mirror(t, try vm.classForDesc(t, loader, desc));
}

fn paramTypes(vm: *Vm, t: *Thread, loader: u32, desc: []const u8) Error!Ref {
    var count: usize = 0;
    var i: usize = 1;
    while (desc[i] != ')') : (count += 1) i = Vm.skipType(desc, i);
    const arr = try newClassArray(vm, t, count);
    const h = try vm.pushHandle(arr);
    defer vm.popHandles(h);
    i = 1;
    var k: usize = 0;
    while (desc[i] != ')') : (k += 1) {
        const end = Vm.skipType(desc, i);
        const m = try typeMirror(vm, t, loader, desc[i..end]);
        vm.heap.arraySetRef(vm.handle(h), k, m.raw());
        i = end;
    }
    return vm.handle(h);
}

/// Unsafe static field offsets carry this flag so get/put know to use the
/// class's static storage instead of the object.
pub const static_offset_flag: u64 = 1 << 40;

fn classGetDeclaredFields0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const public_only = args[1] != 0;
    const cid = vm.classFromMirror(ref(args, 0));
    const fcls = try vm.loadOrThrow(t, try vm.intern("java/lang/reflect/Field"));
    try vm.initClass(t, fcls);
    const ctor = vm.findDeclaredMethod(fcls, vm.names.init, try vm.intern("(Ljava/lang/Class;Ljava/lang/String;Ljava/lang/Class;IILjava/lang/String;[B)V")) orelse return error.InternalError;
    var count: usize = 0;
    for (vm.class(cid).fields) |f| {
        if (!public_only or f.flags.public) count += 1;
    }
    const ac = vm.arrayClassOf(fcls) catch return error.InternalError;
    const arr_h = try vm.pushHandle(try vm.newArray(t, ac, @intCast(count)));
    defer vm.popHandles(arr_h);
    var k: usize = 0;
    for (vm.class(cid).fields) |f| {
        if (public_only and !f.flags.public) continue;
        const obj_h = try vm.pushHandle(try vm.newObject(t, fcls));
        const name_ref = try vm.internedString(vm.str(f.name));
        const name_h = try vm.pushHandle(name_ref);
        const sig_h = try vm.pushHandle(try signatureString(vm, f.extra));
        const ann_h = try vm.pushHandle(try annotationBytes(vm, t, f.extra, .annotations));
        const type_ref = try typeMirror(vm, t, vm.class(cid).loader, vm.str(f.desc));
        const flags: u16 = @backingInt(f.flags);
        _ = try vm.call(t, ctor, &.{
            .{ .ref = vm.handle(obj_h) },
            .{ .ref = vm.classes.items[cid.raw()].mirror },
            .{ .ref = vm.handle(name_h) },
            .{ .ref = type_ref },
            .{ .int = flags },
            .{ .int = @intCast(f.offset) },
            .{ .ref = vm.handle(sig_h) },
            .{ .ref = vm.handle(ann_h) },
        });
        vm.heap.arraySetRef(vm.handle(arr_h), k, vm.handle(obj_h).raw());
        vm.popHandles(obj_h);
        k += 1;
    }
    return retRef(vm.handle(arr_h));
}

fn classGetDeclaredConstructors0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return declaredMethods(vm, t, args, true);
}

fn classGetDeclaredMethods0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    return declaredMethods(vm, t, args, false);
}

fn declaredMethods(vm: *Vm, t: *Thread, args: []u32, ctors: bool) Error!u64 {
    const public_only = args[1] != 0;
    const cid = vm.classFromMirror(ref(args, 0));
    const rname = if (ctors) "java/lang/reflect/Constructor" else "java/lang/reflect/Method";
    const rcls = try vm.loadOrThrow(t, try vm.intern(rname));
    try vm.initClass(t, rcls);
    const ctor_desc = if (ctors)
        "(Ljava/lang/Class;[Ljava/lang/Class;[Ljava/lang/Class;IILjava/lang/String;[B[B)V"
    else
        "(Ljava/lang/Class;Ljava/lang/String;[Ljava/lang/Class;Ljava/lang/Class;[Ljava/lang/Class;IILjava/lang/String;[B[B[B)V";
    const ctor = vm.findDeclaredMethod(rcls, vm.names.init, try vm.intern(ctor_desc)) orelse return error.InternalError;
    var count: usize = 0;
    for (vm.class(cid).methods) |*m| {
        if ((m.name == vm.names.init) != ctors or m.name == vm.names.clinit) continue;
        if (public_only and !m.flags.public) continue;
        count += 1;
    }
    const ac = vm.arrayClassOf(rcls) catch return error.InternalError;
    const arr_h = try vm.pushHandle(try vm.newArray(t, ac, @intCast(count)));
    defer vm.popHandles(arr_h);
    var k: usize = 0;
    for (vm.class(cid).methods) |*m| {
        if ((m.name == vm.names.init) != ctors or m.name == vm.names.clinit) continue;
        if (public_only and !m.flags.public) continue;
        const desc = vm.str(m.desc);
        const obj_h = try vm.pushHandle(try vm.newObject(t, rcls));
        const params_h = try vm.pushHandle(try paramTypes(vm, t, vm.class(cid).loader, desc));
        const exc_h = try vm.pushHandle(try exceptionTypes(vm, t, cid, vm.cold(m).extra));
        const sig_h = try vm.pushHandle(try signatureString(vm, vm.cold(m).extra));
        const ann_h = try vm.pushHandle(try annotationBytes(vm, t, vm.cold(m).extra, .annotations));
        const pann_h = try vm.pushHandle(try annotationBytes(vm, t, vm.cold(m).extra, .param_annotations));
        const flags: u16 = @backingInt(m.flags);
        const slot: i32 = @intCast(@backingInt(m.id));
        if (ctors) {
            _ = try vm.call(t, ctor, &.{
                .{ .ref = vm.handle(obj_h) },    .{ .ref = vm.class(cid).mirror },
                .{ .ref = vm.handle(params_h) }, .{ .ref = vm.handle(exc_h) },
                .{ .int = flags },               .{ .int = slot },
                .{ .ref = vm.handle(sig_h) },    .{ .ref = vm.handle(ann_h) },
                .{ .ref = vm.handle(pann_h) },
            });
        } else {
            const name_h = try vm.pushHandle(try vm.internedString(vm.str(m.name)));
            const def_h = try vm.pushHandle(try annotationBytes(vm, t, vm.cold(m).extra, .annotation_default));
            const ret_end = std.mem.findScalar(u8, desc, ')').? + 1;
            const ret_ref = try typeMirror(vm, t, vm.class(cid).loader, desc[ret_end..]);
            _ = try vm.call(t, ctor, &.{
                .{ .ref = vm.handle(obj_h) },  .{ .ref = vm.class(cid).mirror },
                .{ .ref = vm.handle(name_h) }, .{ .ref = vm.handle(params_h) },
                .{ .ref = ret_ref },           .{ .ref = vm.handle(exc_h) },
                .{ .int = flags },             .{ .int = slot },
                .{ .ref = vm.handle(sig_h) },  .{ .ref = vm.handle(ann_h) },
                .{ .ref = vm.handle(pann_h) }, .{ .ref = vm.handle(def_h) },
            });
        }
        vm.heap.arraySetRef(vm.handle(arr_h), k, vm.handle(obj_h).raw());
        vm.popHandles(obj_h);
        k += 1;
    }
    return retRef(vm.handle(arr_h));
}

/// Convert reflection `Object[]` arguments to call arguments (unboxing
/// primitives). Boxed values are read directly from their `value` field.
fn unboxArgs(vm: *Vm, t: *Thread, desc: []const u8, boxed: Ref, out: *std.ArrayList(Vm.Arg)) Error!void {
    var i: usize = 1;
    var k: u32 = 0;
    while (desc[i] != ')') : (k += 1) {
        const end = Vm.skipType(desc, i);
        const v: Ref = if (boxed == .null) .null else .from(vm.heap.arrayData(u32, boxed)[k]);
        const kind: Kind = .fromDesc(desc[i]);
        try out.append(vm.gpa, try unboxValue(vm, t, kind, v));
        i = end;
    }
}

pub fn unboxValue(vm: *Vm, t: *Thread, kind: Kind, v: Ref) Error!Vm.Arg {
    if (kind == .ref) return .{ .ref = v };
    if (v == .null) return vm.throwNpe(t);
    const cid = vm.heap.classOf(v);
    const f = vm.findField(cid, vm.names.value, try vm.intern(&.{kind.descChar()})) orelse
        return vm.throw(t, "java/lang/IllegalArgumentException", "argument type mismatch");
    return switch (kind) {
        .boolean, .byte => .{ .int = vm.heap.get(i8, v, f.offset) },
        .char => .{ .int = vm.heap.get(u16, v, f.offset) },
        .short => .{ .int = vm.heap.get(i16, v, f.offset) },
        .int => .{ .int = vm.heap.get(i32, v, f.offset) },
        .float => .{ .float = vm.heap.get(f32, v, f.offset) },
        .long => .{ .long = vm.heap.get(i64, v, f.offset) },
        .double => .{ .double = vm.heap.get(f64, v, f.offset) },
        .ref, .void => unreachable,
    };
}

/// Box a primitive result by calling `Wrapper.valueOf`.
pub fn boxValue(vm: *Vm, t: *Thread, kind: Kind, bits: u64) Error!Ref {
    const wrapper: []const u8, const desc: []const u8, const arg: Vm.Arg = switch (kind) {
        .ref => return .from(@truncate(bits)),
        .void => return .null,
        .boolean => .{ "java/lang/Boolean", "(Z)Ljava/lang/Boolean;", .{ .int = @intCast(bits & 1) } },
        .byte => .{ "java/lang/Byte", "(B)Ljava/lang/Byte;", .{ .int = @bitCast(@as(u32, @truncate(bits))) } },
        .char => .{ "java/lang/Character", "(C)Ljava/lang/Character;", .{ .int = @bitCast(@as(u32, @truncate(bits))) } },
        .short => .{ "java/lang/Short", "(S)Ljava/lang/Short;", .{ .int = @bitCast(@as(u32, @truncate(bits))) } },
        .int => .{ "java/lang/Integer", "(I)Ljava/lang/Integer;", .{ .int = @bitCast(@as(u32, @truncate(bits))) } },
        .float => .{ "java/lang/Float", "(F)Ljava/lang/Float;", .{ .float = @bitCast(@as(u32, @truncate(bits))) } },
        .long => .{ "java/lang/Long", "(J)Ljava/lang/Long;", .{ .long = @bitCast(bits) } },
        .double => .{ "java/lang/Double", "(D)Ljava/lang/Double;", .{ .double = @bitCast(bits) } },
    };
    return .from(@truncate(try vm.callStatic(t, wrapper, "valueOf", desc, &.{arg})));
}

fn constructorNewInstance0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const ctor_obj = ref(args, 0);
    const slot = vm.heap.get(u32, ctor_obj, try vm.fieldOffset("java/lang/reflect/Constructor", "slot", "I"));
    const m = vm.methods.items[slot];
    try vm.initClass(t, m.class);
    const obj_h = try vm.pushHandle(try vm.newObject(t, m.class));
    defer vm.popHandles(obj_h);
    var call_args: std.ArrayList(Vm.Arg) = .empty;
    defer call_args.deinit(vm.gpa);
    try call_args.append(vm.gpa, .{ .ref = vm.handle(obj_h) });
    try unboxArgs(vm, t, vm.str(m.desc), ref(args, 1), &call_args);
    _ = try vm.call(t, m, call_args.items);
    return retRef(vm.handle(obj_h));
}

fn methodInvoke0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const slot = vm.heap.get(u32, ref(args, 0), try vm.fieldOffset("java/lang/reflect/Method", "slot", "I"));
    var m = vm.methods.items[slot];
    var call_args: std.ArrayList(Vm.Arg) = .empty;
    defer call_args.deinit(vm.gpa);
    if (m.flags.static) {
        try vm.initClass(t, m.class);
    } else {
        const recv = ref(args, 1);
        if (recv == .null) return vm.throwNpe(t);
        m = try vm.selectVirtual(vm.heap.classOf(recv), m);
        try call_args.append(vm.gpa, .{ .ref = recv });
    }
    try unboxArgs(vm, t, vm.str(m.desc), ref(args, 2), &call_args);
    const result = vm.call(t, m, call_args.items) catch |err| switch (err) {
        error.JavaThrow => {
            // Wrap in InvocationTargetException.
            const cause_h = try vm.pushHandle(t.exception);
            defer vm.popHandles(cause_h);
            t.exception = .null;
            const ite = try vm.loadOrThrow(t, try vm.intern("java/lang/reflect/InvocationTargetException"));
            try vm.initClass(t, ite);
            const obj_h = try vm.pushHandle(try vm.newObject(t, ite));
            const c = vm.findDeclaredMethod(ite, vm.names.init, try vm.intern("(Ljava/lang/Throwable;)V")) orelse return error.InternalError;
            _ = try vm.call(t, c, &.{ .{ .ref = vm.handle(obj_h) }, .{ .ref = vm.handle(cause_h) } });
            t.exception = vm.handle(obj_h);
            return error.JavaThrow;
        },
        else => |e| return e,
    };
    return retRef(try boxValue(vm, t, m.ret, result));
}

/// Frames that caller-sensitive lookups look through, as HotSpot's
/// `is_ignored_by_security_stack_walk`: Method.invoke, reflection
/// accessors (subclasses of sun.reflect.MethodAccessorImpl) and method
/// handle internals.
fn ignoredBySecurityWalk(vm: *Vm, m: *const Vm.Method) bool {
    if (vm.cold(m).hidden or m.poly != .none) return true;
    const cname = vm.str(vm.class(m.class).name);
    if (std.mem.eql(u8, cname, "java/lang/reflect/Method")) return std.mem.eql(u8, vm.str(m.name), "invoke");
    if (!std.mem.startsWith(u8, cname, "sun/reflect/")) return false;
    const mai = vm.loadClassByName("sun/reflect/MethodAccessorImpl") catch return false;
    return vm.isSubclassOf(m.class, mai);
}

fn reflectionGetCallerClass(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    // frames: ..., caller's caller, caller (uses getCallerClass), getCallerClass
    const frames = t.frames.items;
    var i: usize = frames.len;
    var depth: u32 = 0;
    while (i > 0) {
        i -= 1;
        const m = frames[i].method;
        if (depth >= 1 and ignoredBySecurityWalk(vm, m)) continue;
        if (depth == 2) return retRef(try vm.mirror(t, m.class));
        depth += 1;
    }
    return 0;
}

/// The classes of the methods on the stack, innermost first, starting at
/// the caller of getClassContext and skipping reflective invocation frames.
fn securityGetClassContext(vm: *Vm, t: *Thread, _: []u32) Error!u64 {
    const frames = t.frames.items;
    const h0: u32 = @intCast(vm.handles.items.len);
    defer vm.popHandles(h0);
    var i: usize = frames.len;
    // The top frame is getClassContext itself.
    if (i > 0) i -= 1;
    while (i > 0) {
        i -= 1;
        const m = frames[i].method;
        if (ignoredBySecurityWalk(vm, m)) continue;
        _ = try vm.pushHandle(try vm.mirror(t, m.class));
    }
    const n = vm.handles.items.len - h0;
    const arr = try newClassArray(vm, t, n);
    for (vm.handles.items[h0..], 0..) |m, k| vm.heap.arraySetRef(arr, k, m.raw());
    return retRef(arr);
}

/// The deprecated getCallerClass(depth): 0 is Reflection itself, 1 the
/// method calling it, and so on, skipping reflective invocation frames.
fn reflectionGetCallerClassDepth(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const want = int(args, 0);
    if (want < 0) return 0;
    const frames = t.frames.items;
    var i: usize = frames.len;
    var depth: i32 = 0;
    while (i > 0) {
        i -= 1;
        const m = frames[i].method;
        if (depth > 0 and ignoredBySecurityWalk(vm, m)) continue;
        if (depth == want) return retRef(try vm.mirror(t, m.class));
        depth += 1;
    }
    return 0;
}

fn doPrivileged(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const action = ref(args, 0);
    if (action == .null) return vm.throwNpe(t);
    return vm.callVirtual(t, action, "run", "()Ljava/lang/Object;", &.{.{ .ref = action }});
}

fn stringIntern(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retRef(try vm.internString(ref(args, 0)));
}

// ------------------------------------------------------------- Thread

// ------------------------------------------------------------- Throwable

const max_trace_depth = 1024;

fn throwableFillInStackTrace(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const this = ref(args, 0);
    const this_class = vm.heap.classOf(this);
    const frames = t.frames.items;
    // Skip this native and the exception's own constructors / fillInStackTrace.
    var top = frames.len - 1;
    while (top > 0) {
        const m = frames[top - 1].method;
        const is_fill = std.mem.eql(u8, vm.str(m.name), "fillInStackTrace");
        const is_ctor = m.name == vm.names.init and vm.isSubclassOf(this_class, m.class);
        if (!is_fill and !is_ctor) break;
        top -= 1;
    }
    // LambdaForm internals are hidden, as in HotSpot without -XX:+ShowHiddenFrames.
    var shown: usize = 0;
    for (frames[0..top]) |f| shown += @intFromBool(!vm.cold(f.method).hidden and f.method.poly == .none);
    // The innermost frames only, as HotSpot's MaxJavaStackTraceDepth.
    shown = @min(shown, max_trace_depth);
    const arr = try vm.newPrimitiveArray(t, .int, @intCast(shown * 2));
    const data = vm.heap.arrayData(u32, arr);
    var i: usize = 0;
    var k = top;
    while (k > 0 and i < shown) {
        k -= 1;
        const f = t.frames.items[k];
        if (vm.cold(f.method).hidden or f.method.poly != .none) continue;
        data[2 * i] = @backingInt(f.method.id);
        data[2 * i + 1] = f.pc;
        i += 1;
    }
    vm.heap.setRef(ref(args, 0), vm.wk.throwable_backtrace, arr);
    return args[0];
}

fn throwableGetStackTraceDepth(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const bt = vm.heap.getRef(ref(args, 0), vm.wk.throwable_backtrace);
    if (bt == .null) return 0;
    return vm.heap.arrayLength(bt) / 2;
}

fn throwableGetStackTraceElement(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const bt = vm.heap.getRef(ref(args, 0), vm.wk.throwable_backtrace);
    const index: u32 = @bitCast(int(args, 1));
    if (bt == .null or index * 2 >= vm.heap.arrayLength(bt))
        return vm.throw(t, "java/lang/IndexOutOfBoundsException", null);
    const m = vm.methods.items[vm.heap.arrayData(u32, bt)[index * 2]];
    const pc = vm.heap.arrayData(u32, bt)[index * 2 + 1];
    return retRef(try newStackTraceElement(vm, t, m, pc));
}

/// A java.lang.StackTraceElement for `m` at `pc`.
pub fn newStackTraceElement(vm: *Vm, t: *Thread, m: *const Vm.Method, pc: u32) Error!Ref {
    const c = vm.class(m.class);
    const ste = try vm.loadOrThrow(t, try vm.intern("java/lang/StackTraceElement"));
    try vm.initClass(t, ste);
    const obj_h = try vm.pushHandle(try vm.newObject(t, ste));
    defer vm.popHandles(obj_h);
    const cname = try javaName(vm, vm.gpa, m.class);
    defer vm.gpa.free(cname);
    const cls_h = try vm.pushHandle(try vm.newString(t, cname));
    const name_h = try vm.pushHandle(try vm.internedString(vm.str(m.name)));
    const file: Ref = if (c.source_file == .empty) .null else try vm.internedString(vm.str(c.source_file));
    const line: i32 = if (m.flags.native) -2 else vm.lineFor(m, pc);
    const ctor = vm.findDeclaredMethod(ste, vm.names.init, try vm.intern("(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)V")) orelse return error.InternalError;
    _ = try vm.call(t, ctor, &.{
        .{ .ref = vm.handle(obj_h) }, .{ .ref = vm.handle(cls_h) }, .{ .ref = vm.handle(name_h) }, .{ .ref = file }, .{ .int = line },
    });
    return vm.handle(obj_h);
}

// ------------------------------------------------------------- Runtime

fn runtimeFreeMemory(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return (@as(u64, vm.heap.soft_limit) - vm.heap.top) * 4;
}
fn runtimeTotalMemory(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @as(u64, vm.heap.soft_limit) * 4;
}
fn runtimeMaxMemory(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @as(u64, vm.heap.memory.len) * 4;
}
fn runtimeGc(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    // Natives are not safepoints; request a collection at the next one.
    vm.heap.requestFull();
    return 0;
}

fn shutdownHalt0(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    @import("prof.zig").report(vm);
    vm.exit_status = @truncate(args[0]);
    std.process.exit(@truncate(args[0]));
}

// ------------------------------------------------------------- reflect.Array

fn arrayNewArray(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    if (ref(args, 0) == .null) return vm.throwNpe(t);
    const comp = vm.classFromMirror(ref(args, 0));
    if (vm.class(comp).kind == .primitive and vm.class(comp).elem == .void)
        return vm.throw(t, "java/lang/IllegalArgumentException", null);
    const ac = vm.arrayClassOf(comp) catch return error.InternalError;
    return retRef(try vm.newArray(t, ac, int(args, 1)));
}

fn arrayGetLength(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const a = ref(args, 0);
    if (a == .null) return vm.throwNpe(t);
    if (vm.class(vm.heap.classOf(a)).kind != .array) return vm.throw(t, "java/lang/IllegalArgumentException", "Argument is not an array");
    return vm.heap.arrayLength(a);
}

/// A primitive value in transit through reflection: integral kinds in `i`,
/// float/double in `f`.
const Prim = struct {
    kind: Kind,
    i: i64 = 0,
    f: f64 = 0,

    fn fromBits(kind: Kind, raw: u64) Prim {
        const lo: u32 = @truncate(raw);
        return switch (kind) {
            .boolean => .{ .kind = kind, .i = lo & 1 },
            .byte => .{ .kind = kind, .i = @as(i8, @truncate(@as(i32, @bitCast(lo)))) },
            .char => .{ .kind = kind, .i = @as(u16, @truncate(lo)) },
            .short => .{ .kind = kind, .i = @as(i16, @truncate(@as(i32, @bitCast(lo)))) },
            .int => .{ .kind = kind, .i = @as(i32, @bitCast(lo)) },
            .long => .{ .kind = kind, .i = @bitCast(raw) },
            .float => .{ .kind = kind, .f = @as(f32, @bitCast(lo)) },
            .double => .{ .kind = kind, .f = @bitCast(raw) },
            .ref, .void => unreachable,
        };
    }

    /// Java widening primitive conversion (JLS 5.1.2) to `to`, or null.
    fn widen(p: Prim, to: Kind) ?Prim {
        if (p.kind == to) return p;
        const rank = struct {
            fn of(k: Kind) u8 {
                return switch (k) {
                    .byte => 1,
                    .short, .char => 2,
                    .int => 3,
                    .long => 4,
                    .float => 5,
                    .double => 6,
                    else => 0,
                };
            }
        };
        const a = rank.of(p.kind);
        const b = rank.of(to);
        if (a == 0 or b == 0 or a >= b) return null;
        if (to == .char or (p.kind == .char and to == .short)) return null;
        if (p.kind == .byte and to == .char) return null;
        var r: Prim = .{ .kind = to, .i = p.i, .f = p.f };
        if ((to == .float or to == .double) and (p.kind != .float)) {
            r.f = @floatFromInt(p.i);
            if (to == .float) r.f = @as(f32, @floatCast(r.f));
        }
        return r;
    }

    fn bits(p: Prim) u64 {
        return switch (p.kind) {
            .float => @as(u32, @bitCast(@as(f32, @floatCast(p.f)))),
            .double => @bitCast(p.f),
            .long => @bitCast(p.i),
            else => @as(u32, @bitCast(@as(i32, @truncate(p.i)))),
        };
    }
};

/// The array in args[0] and index args[1], checked; returns its element kind.
fn arrayAccess(vm: *Vm, t: *Thread, args: []u32) Error!struct { Ref, u32, Kind } {
    const a = ref(args, 0);
    if (a == .null) return vm.throwNpe(t);
    const c = vm.class(vm.heap.classOf(a));
    if (c.kind != .array) return vm.throw(t, "java/lang/IllegalArgumentException", "Argument is not an array");
    const i = int(args, 1);
    if (i < 0 or i >= vm.heap.arrayLength(a)) return vm.throwFmt(t, "java/lang/ArrayIndexOutOfBoundsException", "{d}", .{i});
    const comp = vm.class(c.component);
    return .{ a, @intCast(i), if (comp.kind == .primitive) comp.elem else .ref };
}

fn loadElem(vm: *Vm, a: Ref, i: u32, k: Kind) u64 {
    return switch (k) {
        .boolean, .byte => @as(u8, @bitCast(vm.heap.arrayData(i8, a)[i])),
        .char, .short => vm.heap.arrayData(u16, a)[i],
        .int, .float, .ref => vm.heap.arrayData(u32, a)[i],
        .long, .double => vm.heap.arrayData(u64, a)[i],
        .void => unreachable,
    };
}

fn storeElem(vm: *Vm, a: Ref, i: u32, k: Kind, v: u64) void {
    switch (k) {
        .boolean, .byte => vm.heap.arrayData(u8, a)[i] = @truncate(v),
        .char, .short => vm.heap.arrayData(u16, a)[i] = @truncate(v),
        .int, .float => vm.heap.arrayData(u32, a)[i] = @truncate(v),
        .ref => vm.heap.arraySetRef(a, i, @truncate(v)),
        .long, .double => vm.heap.arrayData(u64, a)[i] = v,
        .void => unreachable,
    }
}

fn arrayGet(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const a, const i, const k = try arrayAccess(vm, t, args);
    return retRef(try boxValue(vm, t, k, loadElem(vm, a, i, k)));
}

fn arrayGetAs(comptime to: Kind) NativeFn {
    return struct {
        fn f(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
            const a, const i, const k = try arrayAccess(vm, t, args);
            if (k == .ref) return vm.throw(t, "java/lang/IllegalArgumentException", "Argument is not an array of primitive type");
            const p = Prim.fromBits(k, loadElem(vm, a, i, k)).widen(to) orelse
                return vm.throw(t, "java/lang/IllegalArgumentException", "argument type mismatch");
            return p.bits();
        }
    }.f;
}

fn storePrim(vm: *Vm, t: *Thread, a: Ref, i: u32, k: Kind, p: Prim) Error!u64 {
    if (k == .ref) return vm.throw(t, "java/lang/IllegalArgumentException", "argument type mismatch");
    const w = p.widen(k) orelse return vm.throw(t, "java/lang/IllegalArgumentException", "argument type mismatch");
    storeElem(vm, a, i, k, w.bits());
    return 0;
}

fn arraySetAs(comptime from: Kind) NativeFn {
    return struct {
        fn f(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
            const a, const i, const k = try arrayAccess(vm, t, args);
            const raw: u64 = if (from.slots() == 2) long(args, 2) else args[2];
            return storePrim(vm, t, a, i, k, Prim.fromBits(from, raw));
        }
    }.f;
}

fn arraySet(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const a, const i, const k = try arrayAccess(vm, t, args);
    const v = ref(args, 2);
    if (k == .ref) {
        const comp = vm.class(vm.heap.classOf(a)).component;
        if (v != .null and !vm.isAssignable(vm.heap.classOf(v), comp))
            return vm.throw(t, "java/lang/IllegalArgumentException", "array element type mismatch");
        vm.heap.arraySetRef(a, i, v.raw());
        return 0;
    }
    if (v == .null) return vm.throw(t, "java/lang/IllegalArgumentException", null);
    const uk, const bits = try unboxAny(vm, t, v);
    return storePrim(vm, t, a, i, k, Prim.fromBits(uk, bits));
}

/// Unbox a wrapper object by its own type: its primitive kind and bits.
/// Throws IllegalArgumentException for null and non-wrappers.
pub fn unboxAny(vm: *Vm, t: *Thread, v: Ref) Error!struct { Kind, u64 } {
    if (v == .null) return vm.throwNpe(t);
    const wrappers = [_]struct { []const u8, Kind }{
        .{ "java/lang/Boolean", .boolean }, .{ "java/lang/Byte", .byte },
        .{ "java/lang/Character", .char },  .{ "java/lang/Short", .short },
        .{ "java/lang/Integer", .int },     .{ "java/lang/Long", .long },
        .{ "java/lang/Float", .float },     .{ "java/lang/Double", .double },
    };
    const name = vm.str(vm.class(vm.heap.classOf(v)).name);
    for (wrappers) |w| if (std.mem.eql(u8, name, w[0])) {
        return .{ w[1], argBits(try unboxValue(vm, t, w[1], v)) };
    };
    return vm.throw(t, "java/lang/IllegalArgumentException", "argument type mismatch");
}

fn argBits(a: Vm.Arg) u64 {
    return switch (a) {
        .int => |v| @as(u32, @bitCast(v)),
        .float => |v| @as(u32, @bitCast(v)),
        .long => |v| @bitCast(v),
        .double => |v| @bitCast(v),
        .ref => |r| r.raw(),
    };
}

fn arrayMultiNewArray(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    if (ref(args, 0) == .null or ref(args, 1) == .null) return vm.throwNpe(t);
    const dims_arr = ref(args, 1);
    const n = vm.heap.arrayLength(dims_arr);
    if (n == 0) return vm.throw(t, "java/lang/IllegalArgumentException", null);
    var dims: [255]i32 = undefined;
    if (n > dims.len) return vm.throw(t, "java/lang/IllegalArgumentException", null);
    for (vm.heap.arrayData(i32, dims_arr)[0..n], 0..) |d, k| {
        if (d < 0) return vm.throw(t, "java/lang/NegativeArraySizeException", null);
        dims[k] = d;
    }
    var cid = vm.classFromMirror(ref(args, 0));
    for (0..n) |_| cid = vm.arrayClassOf(cid) catch return error.InternalError;
    return retRef(try newMulti(vm, t, cid, dims[0..n]));
}

fn newMulti(vm: *Vm, t: *Thread, cid: ClassId, dims: []const i32) Error!Ref {
    const h = try vm.pushHandle(try vm.newArray(t, cid, dims[0]));
    defer vm.popHandles(h);
    if (dims.len > 1) {
        const comp = vm.class(cid).component;
        for (0..@intCast(dims[0])) |k| {
            const sub = try newMulti(vm, t, comp, dims[1..]);
            vm.heap.arraySetRef(vm.handle(h), k, sub.raw());
        }
    }
    return vm.handle(h);
}

// ------------------------------------------------------------- Unsafe

const unsafe_natives = [_]Entry{
    .{ "sun/misc/Unsafe.arrayBaseOffset(Ljava/lang/Class;)I", unsafeArrayBaseOffset },
    .{ "sun/misc/Unsafe.arrayIndexScale(Ljava/lang/Class;)I", unsafeArrayIndexScale },
    .{ "sun/misc/Unsafe.addressSize()I", unsafeAddressSize },
    .{ "sun/misc/Unsafe.pageSize()I", unsafePageSize },
    .{ "sun/misc/Unsafe.objectFieldOffset(Ljava/lang/reflect/Field;)J", unsafeObjectFieldOffset },
    .{ "sun/misc/Unsafe.staticFieldOffset(Ljava/lang/reflect/Field;)J", unsafeStaticFieldOffset },
    .{ "sun/misc/Unsafe.staticFieldBase(Ljava/lang/reflect/Field;)Ljava/lang/Object;", unsafeStaticFieldBase },
    .{ "sun/misc/Unsafe.compareAndSwapInt(Ljava/lang/Object;JII)Z", unsafeCasInt },
    .{ "sun/misc/Unsafe.compareAndSwapLong(Ljava/lang/Object;JJJ)Z", unsafeCasLong },
    .{ "sun/misc/Unsafe.compareAndSwapObject(Ljava/lang/Object;JLjava/lang/Object;Ljava/lang/Object;)Z", unsafeCasObject },
    .{ "sun/misc/Unsafe.ensureClassInitialized(Ljava/lang/Class;)V", unsafeEnsureClassInitialized },
    .{ "sun/misc/Unsafe.shouldBeInitialized(Ljava/lang/Class;)Z", unsafeShouldBeInitialized },
    .{ "sun/misc/Unsafe.allocateInstance(Ljava/lang/Class;)Ljava/lang/Object;", unsafeAllocateInstance },
    .{ "sun/misc/Unsafe.allocateMemory(J)J", unsafeAllocateMemory },
    .{ "sun/misc/Unsafe.freeMemory(J)V", unsafeFreeMemory },
    .{ "sun/misc/Unsafe.throwException(Ljava/lang/Throwable;)V", unsafeThrowException },
    .{ "sun/misc/Unsafe.setMemory(Ljava/lang/Object;JJB)V", unsafeSetMemory },
    .{ "sun/misc/Unsafe.copyMemory(Ljava/lang/Object;JLjava/lang/Object;JJ)V", unsafeCopyMemory },
    .{ "sun/misc/Unsafe.reallocateMemory(JJ)J", unsafeReallocateMemory },
    .{ "sun/misc/Unsafe.monitorEnter(Ljava/lang/Object;)V", unsafeMonitorEnter },
    .{ "sun/misc/Unsafe.monitorExit(Ljava/lang/Object;)V", unsafeMonitorExit },
    .{ "sun/misc/Unsafe.defineClass(Ljava/lang/String;[BIILjava/lang/ClassLoader;Ljava/security/ProtectionDomain;)Ljava/lang/Class;", unsafeDefineClass },
    .{ "sun/misc/Unsafe.getLoadAverage([DI)I", returnMinusOne },
    .{ "java/lang/reflect/Proxy.defineClass0(Ljava/lang/ClassLoader;Ljava/lang/String;[BII)Ljava/lang/Class;", proxyDefineClass0 },
    .{ "sun/misc/Unsafe.loadFence()V", noop },
    .{ "sun/misc/Unsafe.storeFence()V", noop },
    .{ "sun/misc/Unsafe.fullFence()V", noop },
};

fn unsafeArrayBaseOffset(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return @import("Heap.zig").array_data_offset;
}
fn unsafeArrayIndexScale(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return vm.class(vm.classFromMirror(ref(args, 1))).elem.bytes();
}
fn unsafeAddressSize(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 8;
}
fn unsafePageSize(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return std.heap.pageSize();
}
/// The Field a java.lang.reflect.Field stands for.
pub fn reflectField(vm: *Vm, field: Ref) Error!*Vm.Field {
    const slot = try reflectFieldSlot(vm, field);
    const clazz = vm.heap.getRef(field, try vm.fieldOffset("java/lang/reflect/Field", "clazz", "Ljava/lang/Class;"));
    const is_static = vm.heap.get(i32, field, try vm.fieldOffset("java/lang/reflect/Field", "modifiers", "I")) & 0x8 != 0;
    for (vm.class(vm.classFromMirror(clazz)).fields) |*f| {
        if (f.offset == slot and f.flags.static == is_static) return f;
    }
    return error.InternalError;
}

fn reflectFieldSlot(vm: *Vm, field: Ref) Error!u32 {
    return vm.heap.get(u32, field, try vm.fieldOffset("java/lang/reflect/Field", "slot", "I"));
}
fn unsafeObjectFieldOffset(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return try reflectFieldSlot(vm, ref(args, 1));
}
fn unsafeStaticFieldOffset(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return static_offset_flag | try reflectFieldSlot(vm, ref(args, 1));
}
fn unsafeStaticFieldBase(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return vm.heap.get(u32, ref(args, 1), try vm.fieldOffset("java/lang/reflect/Field", "clazz", "Ljava/lang/Class;"));
}

/// Pointer to the memory addressed by (base, offset) in Unsafe terms:
/// an object field / array element, a class's static slot, or raw memory.
fn unsafeAddr(vm: *Vm, base: Ref, offset: u64) [*]u8 {
    if (base == .null) return @ptrFromInt(offset);
    if (offset & static_offset_flag != 0) {
        const c = vm.class(vm.classFromMirror(base));
        return @ptrCast(&c.statics[@as(u32, @truncate(offset))]);
    }
    return vm.heap.bytes(base) + offset;
}

fn unsafeCasInt(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const p: *align(1) u32 = @ptrCast(unsafeAddr(vm, ref(args, 1), long(args, 2)));
    if (p.* != args[4]) return 0;
    p.* = args[5];
    return 1;
}

fn unsafeCasObject(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const r = try unsafeCasInt(vm, t, args);
    if (r != 0) unsafeBarrier(vm, ref(args, 1), long(args, 2), .from(args[5]));
    return r;
}

/// Write barrier for an Unsafe reference store at (base, offset): only
/// heap objects need one (not statics, not raw memory).
fn unsafeBarrier(vm: *Vm, base: Ref, offset: u64, v: Ref) void {
    if (base == .null or offset & static_offset_flag != 0) return;
    vm.heap.barrier(base, v);
}

fn unsafeCasLong(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const p: *align(1) u64 = @ptrCast(unsafeAddr(vm, ref(args, 1), long(args, 2)));
    if (p.* != long(args, 4)) return 0;
    p.* = long(args, 6);
    return 1;
}

fn unsafeEnsureClassInitialized(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    try vm.initClass(t, vm.classFromMirror(ref(args, 1)));
    return 0;
}
fn unsafeShouldBeInitialized(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    return retBool(vm.class(vm.classFromMirror(ref(args, 1))).state != .initialized);
}
fn unsafeAllocateInstance(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const cid = vm.classFromMirror(ref(args, 1));
    try vm.initClass(t, cid);
    return retRef(try vm.newObject(t, cid));
}
/// Native memory (direct buffers, Netty's pools): a fast thread-safe
/// allocator, outside the leak-checked one since cleaners may never run.
const native_memory = std.heap.smp_allocator;

fn rawAllocate(size: usize) ?u64 {
    // Prefix each block with its size so freeMemory can release it.
    const mem = native_memory.alignedAlloc(u8, .@"16", size + 16) catch return null;
    std.mem.writeInt(u64, mem[0..8], size, .little);
    return @intFromPtr(mem.ptr) + 16;
}
fn rawBlock(addr: u64) []align(16) u8 {
    const base: [*]align(16) u8 = @ptrFromInt(addr - 16);
    const size = std.mem.readInt(u64, base[0..8], .little);
    return base[0 .. size + 16];
}
fn unsafeAllocateMemory(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const size: i64 = @bitCast(long(args, 1));
    if (size < 0) return vm.throw(t, "java/lang/IllegalArgumentException", null);
    if (size == 0) return 0;
    return rawAllocate(@intCast(size)) orelse vm.throw(t, "java/lang/OutOfMemoryError", null);
}
fn unsafeFreeMemory(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const addr = long(args, 1);
    if (addr != 0) native_memory.free(rawBlock(addr));
    return 0;
}
fn unsafeReallocateMemory(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const old = long(args, 1);
    const size: i64 = @bitCast(long(args, 3));
    if (size < 0) return vm.throw(t, "java/lang/IllegalArgumentException", null);
    if (size == 0) {
        if (old != 0) native_memory.free(rawBlock(old));
        return 0;
    }
    const new = rawAllocate(@intCast(size)) orelse return vm.throw(t, "java/lang/OutOfMemoryError", null);
    if (old != 0) {
        const blk = rawBlock(old);
        const keep = @min(blk.len - 16, @as(usize, @intCast(size)));
        @memcpy(@as([*]u8, @ptrFromInt(new))[0..keep], blk[16..][0..keep]);
        native_memory.free(blk);
    }
    return new;
}
fn unsafeSetMemory(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const p = unsafeAddr(vm, ref(args, 1), long(args, 2));
    @memset(p[0..@intCast(long(args, 4))], @truncate(args[6]));
    return 0;
}
fn unsafeCopyMemory(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const src = unsafeAddr(vm, ref(args, 1), long(args, 2));
    const dst = unsafeAddr(vm, ref(args, 4), long(args, 5));
    const n: usize = @intCast(long(args, 7));
    if (@intFromPtr(dst) <= @intFromPtr(src))
        std.mem.copyForwards(u8, dst[0..n], src[0..n])
    else
        std.mem.copyBackwards(u8, dst[0..n], src[0..n]);
    return 0;
}
fn unsafeMonitorEnter(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    try @import("threads.zig").enter(vm, t, &args[1]);
    return 0;
}
fn unsafeMonitorExit(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    try @import("threads.zig").exit(vm, t, ref(args, 1));
    return 0;
}
/// Unsafe.defineClass(name, b, off, len, loader, pd): ClassLoader.defineClass1's
/// arguments in another order (all read before anything allocates).
fn unsafeDefineClass(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var shuffled = [_]u32{ args[5], args[1], args[2], args[3], args[4], args[6], 0 };
    return defineClass1(vm, t, &shuffled);
}
/// Proxy.defineClass0(loader, name, b, off, len): defineClass1 without a domain.
fn proxyDefineClass0(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    var shuffled = [_]u32{ args[0], args[1], args[2], args[3], args[4], 0, 0 };
    return defineClass1(vm, t, &shuffled);
}
fn returnMinusOne(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return retInt(-1);
}
fn unsafeThrowException(_: *Vm, t: *Thread, args: []u32) Error!u64 {
    t.exception = ref(args, 1);
    return error.JavaThrow;
}

/// get/put{Int,Long,Object,Byte,...}{,Volatile,Ordered} for both
/// (Object, long) and raw (long) addressing.
fn unsafeAccessor(name: []const u8, desc: []const u8) ?NativeFn {
    const is_get = std.mem.startsWith(u8, name, "get");
    const is_put = std.mem.startsWith(u8, name, "put");
    if (!is_get and !is_put) return null;
    var rest = name[3..];
    if (std.mem.startsWith(u8, rest, "Ordered")) rest = rest["Ordered".len..];
    if (std.mem.endsWith(u8, rest, "Volatile")) rest = rest[0 .. rest.len - "Volatile".len];
    const kind: Kind = if (std.mem.eql(u8, rest, "Int")) .int else if (std.mem.eql(u8, rest, "Long")) .long else if (std.mem.eql(u8, rest, "Object")) .ref else if (std.mem.eql(u8, rest, "Byte")) .byte else if (std.mem.eql(u8, rest, "Short")) .short else if (std.mem.eql(u8, rest, "Char")) .char else if (std.mem.eql(u8, rest, "Boolean")) .boolean else if (std.mem.eql(u8, rest, "Float")) .float else if (std.mem.eql(u8, rest, "Double")) .double else if (std.mem.eql(u8, rest, "Address")) .long else return null;
    const with_obj = std.mem.startsWith(u8, desc, "(Ljava/lang/Object;J");
    if (!with_obj and !std.mem.startsWith(u8, desc, "(J")) return null;
    inline for (@typeInfo(Kind).@"enum".field_values) |kv| {
        const k: Kind = @fromBackingInt(@intCast(kv));
        if (k == .void) continue;
        if (k == kind) {
            return switch ((@as(u2, @intFromBool(is_get)) << 1) | @intFromBool(with_obj)) {
                0b11 => UnsafeAccess(k).getObj,
                0b10 => UnsafeAccess(k).getRaw,
                0b01 => UnsafeAccess(k).putObj,
                0b00 => UnsafeAccess(k).putRaw,
            };
        }
    }
    return null;
}

fn UnsafeAccess(comptime k: Kind) type {
    const T = switch (k) {
        .boolean, .byte => u8,
        .char, .short => u16,
        .int, .float, .ref => u32,
        .long, .double => u64,
        .void => unreachable,
    };
    return struct {
        fn widen(v: T) u64 {
            return switch (k) {
                .byte => @as(u32, @bitCast(@as(i32, @as(i8, @bitCast(v))))),
                .short => @as(u32, @bitCast(@as(i32, @as(i16, @bitCast(v))))),
                else => v,
            };
        }
        fn value(args: []const u32, i: usize) T {
            return if (T == u64) long(args, i) else @truncate(args[i]);
        }
        // (this, Object base, long offset[, value])
        fn getObj(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
            const p: *align(1) T = @ptrCast(unsafeAddr(vm, ref(args, 1), long(args, 2)));
            return widen(p.*);
        }
        fn putObj(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
            const p: *align(1) T = @ptrCast(unsafeAddr(vm, ref(args, 1), long(args, 2)));
            p.* = value(args, 4);
            if (k == .ref) unsafeBarrier(vm, ref(args, 1), long(args, 2), .from(args[4]));
            return 0;
        }
        // (this, long address[, value])
        fn getRaw(_: *Vm, _: *Thread, args: []u32) Error!u64 {
            const p: *align(1) T = @ptrFromInt(long(args, 1));
            return widen(p.*);
        }
        fn putRaw(_: *Vm, _: *Thread, args: []u32) Error!u64 {
            const p: *align(1) T = @ptrFromInt(long(args, 1));
            p.* = value(args, 3);
            return 0;
        }
    };
}

// ------------------------------------------------------------- misc

/// Bits.copySwapMemory0(src, srcOff, dst, dstOff, bytes, elemSize): copy
/// while reversing the byte order of each element.
fn bitsCopySwapMemory(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const src: [*]u8 = @ptrCast(unsafeAddr(vm, ref(args, 0), long(args, 1)));
    const dst: [*]u8 = @ptrCast(unsafeAddr(vm, ref(args, 3), long(args, 4)));
    const bytes: usize = @intCast(long(args, 6));
    const size: usize = @intCast(long(args, 8));
    if (size == 0) return 0;
    var i: usize = 0;
    while (i + size <= bytes) : (i += size) {
        var tmp: [8]u8 = undefined;
        @memcpy(tmp[0..size], src[i..][0..size]);
        std.mem.reverse(u8, tmp[0..size]);
        @memcpy(dst[i..][0..size], tmp[0..size]);
    }
    return 0;
}

fn consoleIsTty(vm: *Vm, _: *Thread, _: []u32) Error!u64 {
    const File = std.Io.File;
    const in = File.stdin().isTty(vm.io) catch false;
    const out = File.stdout().isTty(vm.io) catch false;
    return retBool(in and out);
}

/// Console.echo(on): set terminal echo, returning the previous setting.
fn consoleEcho(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    const linux = std.os.linux;
    var tio: linux.termios = undefined;
    if (linux.errno(linux.tcgetattr(0, &tio)) != .SUCCESS) return retBool(true);
    const was = tio.lflag.ECHO;
    tio.lflag.ECHO = args[0] != 0;
    _ = linux.tcsetattr(0, .NOW, &tio);
    return retBool(was);
}

/// [class, name, descriptor] of a field/method/interface-method ref.
fn cpGetMemberRefInfo(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const e = try cpOf(vm, t, args, &.{ .fieldref, .methodref, .interface_methodref, .fieldref_resolved, .methodref_resolved, .interface_methodref_resolved });
    const info = try vm.memberInfo(e.c, e.i);
    const sc = vm.loadClassByName("[Ljava/lang/String;") catch return error.InternalError;
    const arr = try vm.newArray(t, sc, 3);
    const h = try vm.pushHandle(arr);
    defer vm.popHandles(h);
    const owner = try vm.gpa.dupe(u8, vm.str(info.owner_name));
    defer vm.gpa.free(owner);
    std.mem.replaceScalar(u8, owner, '/', '.');
    for ([_][]const u8{ owner, vm.str(info.name), vm.str(info.desc) }, 0..) |part, k| {
        const s = try vm.newString(t, part);
        vm.heap.arraySetRef(vm.handle(h), k, s.raw());
    }
    return retRef(vm.handle(h));
}

// ------------------------------------------------------------- intrinsics

fn stringHashCode(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const s = ref(args, 0);
    var h = vm.heap.get(i32, s, vm.wk.string_hash);
    if (h == 0) {
        const value = vm.heap.getRef(s, vm.wk.string_value);
        for (vm.heap.arrayData(u16, value)) |ch| h = h *% 31 +% @as(i32, ch);
        if (h != 0) vm.heap.set(i32, s, vm.wk.string_hash, h);
    }
    return retInt(h);
}

fn stringEquals(vm: *Vm, _: *Thread, args: []u32) Error!u64 {
    const a = ref(args, 0);
    const b = ref(args, 1);
    if (a == b) return 1;
    // String is final: an equal object is exactly a String.
    if (b == .null or vm.heap.classOf(b) != vm.wk.string) return 0;
    const x = vm.heap.arrayData(u16, vm.heap.getRef(a, vm.wk.string_value));
    const y = vm.heap.arrayData(u16, vm.heap.getRef(b, vm.wk.string_value));
    if (x.len != y.len) return 0;
    for (x, y) |p, q| if (p != q) return 0;
    return 1;
}

/// Arrays.copyOf / copyOfRange for a primitive element kind: one
/// allocation and one memcpy instead of the Java code's allocation,
/// Math.min and System.arraycopy, with the same exceptions.
fn ArraysCopy(comptime kind: Kind) type {
    const T = switch (kind) {
        .char => u16,
        .byte => u8,
        .int => u32,
        else => unreachable,
    };
    return struct {
        fn copy(vm: *Vm, t: *Thread, original: Ref, from: i32, new_len: i32) Error!u64 {
            // As the Java code: allocate first, then read original.length.
            const h = try vm.pushHandle(original);
            defer vm.popHandles(h);
            const out = try vm.newPrimitiveArray(t, kind, new_len);
            if (vm.handle(h) == .null) return vm.throwNpe(t);
            const len: i32 = @intCast(vm.heap.arrayLength(vm.handle(h)));
            const n = @min(len - from, new_len);
            if (from < 0 or from > len or n < 0)
                return vm.throw(t, "java/lang/ArrayIndexOutOfBoundsException", "arraycopy: last source index out of bounds");
            const src = vm.heap.arrayData(T, vm.handle(h));
            const un: usize = @intCast(n);
            const uf: usize = @intCast(from);
            @memcpy(vm.heap.arrayData(T, out)[0..un], src[uf..][0..un]);
            return retRef(out);
        }
        fn copyOf(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
            return copy(vm, t, ref(args, 0), 0, int(args, 1));
        }
        fn copyOfRange(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
            const from = int(args, 1);
            const to = int(args, 2);
            if (to -% from < 0) return vm.throwFmt(t, "java/lang/IllegalArgumentException", "{d} > {d}", .{ from, to });
            return copy(vm, t, ref(args, 0), from, to - from);
        }
    };
}
