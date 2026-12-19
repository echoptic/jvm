//! java.lang.invoke (JSR 292) support: the VM half of the JDK 8 method
//! handle implementation, as HotSpot provides it.
//!
//! The JDK's own java.lang.invoke code runs unmodified on top of:
//! - MemberName with two hidden fields, `vmtarget` (method id + 1, or field
//!   id + 1) and `vmindex`, filled by MethodHandleNatives.init/resolve;
//! - the signature-polymorphic methods of MethodHandle. A call site such as
//!   `invokevirtual MethodHandle.invokeExact:(I)V` resolves to a synthetic
//!   native Method with the call site's descriptor (one per loader, name and
//!   descriptor), whose `poly` tag says how to find the real target:
//!   invokeBasic jumps to the receiver's LambdaForm entry point, linkTo*
//!   call the trailing MemberName's method, and invokeExact/invoke call the
//!   invoker method that MethodHandleNatives.linkMethod returned, with its
//!   "appendix" argument added;
//! - Unsafe.defineAnonymousClass with constant pool patches, used to load
//!   the classes LambdaForms compile to;
//! - ldc of CONSTANT_MethodType and CONSTANT_MethodHandle.
const std = @import("std");
const Vm = @import("Vm.zig");
const types = @import("types.zig");
const interp = @import("interp.zig");
const natives = @import("natives.zig");
const classfile = @import("classfile.zig");
const StringPool = @import("StringPool.zig");
const Ref = types.Ref;
const ClassId = types.ClassId;
const Kind = types.Kind;
const Thread = Vm.Thread;
const Method = Vm.Method;
const Error = Vm.Error;
const Str = StringPool.Str;
const Entry = natives.Entry;
const ref = natives.ref;
const retRef = natives.retRef;

pub const Poly = Method.Poly;

// MethodHandleNatives.Constants
const MN_IS_METHOD: i32 = 0x00010000;
const MN_IS_CONSTRUCTOR: i32 = 0x00020000;
const MN_IS_FIELD: i32 = 0x00040000;
const MN_CALLER_SENSITIVE: i32 = 0x00100000;
const MN_REFERENCE_KIND_SHIFT = 24;
const MN_REFERENCE_KIND_MASK: i32 = 0xf;
const MN_SEARCH_SUPERCLASSES: i32 = 0x00100000;
const MN_SEARCH_INTERFACES: i32 = 0x00200000;

const REF_getField = 1;
const REF_getStatic = 2;
const REF_putField = 3;
const REF_putStatic = 4;
const REF_invokeVirtual = 5;
const REF_invokeStatic = 6;
const REF_invokeSpecial = 7;
const REF_newInvokeSpecial = 8;
const REF_invokeInterface = 9;

/// Field offsets of the java.lang.invoke classes the VM reads.
pub const Offsets = struct {
    ready: bool = false,
    mn_clazz: u32 = 0,
    mn_name: u32 = 0,
    mn_type: u32 = 0,
    mn_flags: u32 = 0,
    mh_form: u32 = 0,
    lf_vmentry: u32 = 0,
    mt_rtype: u32 = 0,
    mt_ptypes: u32 = 0,
    cs_target: u32 = 0,
    method_handle: ClassId = .none,
    member_name: ClassId = .none,
};

fn offsets(vm: *Vm) Error!*const Offsets {
    const o = &vm.jli;
    if (o.ready) return o;
    o.mn_clazz = try vm.fieldOffset("java/lang/invoke/MemberName", "clazz", "Ljava/lang/Class;");
    o.mn_name = try vm.fieldOffset("java/lang/invoke/MemberName", "name", "Ljava/lang/String;");
    o.mn_type = try vm.fieldOffset("java/lang/invoke/MemberName", "type", "Ljava/lang/Object;");
    o.mn_flags = try vm.fieldOffset("java/lang/invoke/MemberName", "flags", "I");
    o.mh_form = try vm.fieldOffset("java/lang/invoke/MethodHandle", "form", "Ljava/lang/invoke/LambdaForm;");
    o.lf_vmentry = try vm.fieldOffset("java/lang/invoke/LambdaForm", "vmentry", "Ljava/lang/invoke/MemberName;");
    o.mt_rtype = try vm.fieldOffset("java/lang/invoke/MethodType", "rtype", "Ljava/lang/Class;");
    o.mt_ptypes = try vm.fieldOffset("java/lang/invoke/MethodType", "ptypes", "[Ljava/lang/Class;");
    o.cs_target = try vm.fieldOffset("java/lang/invoke/CallSite", "target", "Ljava/lang/invoke/MethodHandle;");
    o.method_handle = vm.loadClassByName("java/lang/invoke/MethodHandle") catch return error.InternalError;
    o.member_name = vm.loadClassByName("java/lang/invoke/MemberName") catch return error.InternalError;
    o.ready = true;
    return o;
}

// ------------------------------------------------------------- MemberName

fn mnTarget(vm: *Vm, mn: Ref) u32 {
    return vm.heap.get(u32, mn, vm.wk.mn_vmtarget);
}

/// The method a resolved MemberName stands for.
fn memberMethod(vm: *Vm, t: *Thread, mn: Ref) Error!*Method {
    if (mn == .null) return vm.throwNpe(t);
    const o = try offsets(vm);
    const flags = vm.heap.get(i32, mn, o.mn_flags);
    const id = mnTarget(vm, mn);
    if (id == 0 or flags & MN_IS_FIELD != 0) return vm.throw(t, "java/lang/InternalError", "not a resolved method MemberName");
    return vm.methods.items[id - 1];
}

fn memberField(vm: *Vm, t: *Thread, mn: Ref) Error!*Vm.Field {
    if (mn == .null) return vm.throwNpe(t);
    const o = try offsets(vm);
    const flags = vm.heap.get(i32, mn, o.mn_flags);
    const id = mnTarget(vm, mn);
    if (id == 0 or flags & MN_IS_FIELD == 0) return vm.throw(t, "java/lang/InternalError", "not a resolved field MemberName");
    return vm.fieldById(id - 1);
}

fn methodModifiers(m: *const Method) i32 {
    return @as(u16, @bitCast(m.flags));
}

/// Is `m` annotated @sun.reflect.CallerSensitive?
fn callerSensitive(vm: *Vm, m: *const Method) bool {
    const extra = vm.cold(m).extra orelse return false;
    const want = vm.strings.find("Lsun/reflect/CallerSensitive;") orelse return false;
    return hasAnnotation(&vm.class(m.class).cp, extra.annotations, want);
}

/// Does the RuntimeVisibleAnnotations attribute `bytes` (whose indexes
/// refer to `cp`) contain an annotation of type descriptor `want`?
pub fn hasAnnotation(cp: *const classfile.ConstantPool, bytes: []const u8, want: Str) bool {
    if (bytes.len < 2) return false;
    var r: AnnotationReader = .{ .b = bytes };
    const n = r.half() orelse return false;
    for (0..n) |_| {
        const type_index = r.half() orelse return false;
        if (type_index < cp.entries.len and cp.tag(type_index) == .utf8 and cp.utf8(type_index) == want) return true;
        if (!r.skipPairs()) return false;
    }
    return false;
}

const AnnotationReader = struct {
    b: []const u8,
    i: usize = 0,

    fn byte(r: *AnnotationReader) ?u8 {
        if (r.i >= r.b.len) return null;
        r.i += 1;
        return r.b[r.i - 1];
    }
    fn half(r: *AnnotationReader) ?u16 {
        if (r.i + 2 > r.b.len) return null;
        r.i += 2;
        return std.mem.readInt(u16, r.b[r.i - 2 ..][0..2], .big);
    }
    fn skipPairs(r: *AnnotationReader) bool {
        const n = r.half() orelse return false;
        for (0..n) |_| {
            _ = r.half() orelse return false;
            if (!r.skipValue()) return false;
        }
        return true;
    }
    fn skipValue(r: *AnnotationReader) bool {
        const tag = r.byte() orelse return false;
        switch (tag) {
            'B', 'C', 'D', 'F', 'I', 'J', 'S', 'Z', 's', 'c' => _ = r.half() orelse return false,
            'e' => {
                _ = r.half() orelse return false;
                _ = r.half() orelse return false;
            },
            '@' => {
                _ = r.half() orelse return false;
                return r.skipPairs();
            },
            '[' => {
                const n = r.half() orelse return false;
                for (0..n) |_| if (!r.skipValue()) return false;
            },
            else => return false,
        }
        return true;
    }
};

/// Fill MemberName `mn` from method `m` with reference kind `ref_kind`.
/// `holder` is the mirror of m's class (made beforehand: it may allocate).
fn setMethod(vm: *Vm, mn: Ref, holder: Ref, m: *Method, ref_kind: i32) Error!void {
    const o = try offsets(vm);
    var flags = methodModifiers(m) | (ref_kind << MN_REFERENCE_KIND_SHIFT);
    flags |= if (m.name == vm.names.init) MN_IS_CONSTRUCTOR else MN_IS_METHOD;
    if (callerSensitive(vm, m)) flags |= MN_CALLER_SENSITIVE;
    vm.heap.setRef(mn, o.mn_clazz, holder);
    vm.heap.set(i32, mn, o.mn_flags, flags);
    vm.heap.set(u32, mn, vm.wk.mn_vmtarget, @backingInt(m.id) + 1);
    vm.heap.set(u32, mn, vm.wk.mn_vmindex, if (m.vtable_index == Method.no_vtable) 0xffff_fffe else m.vtable_index);
}

fn setField(vm: *Vm, mn: Ref, holder: Ref, f: *Vm.Field, ref_kind: i32) Error!void {
    const o = try offsets(vm);
    const flags = @as(i32, @as(u16, @bitCast(f.flags))) | MN_IS_FIELD | (ref_kind << MN_REFERENCE_KIND_SHIFT);
    vm.heap.setRef(mn, o.mn_clazz, holder);
    vm.heap.set(i32, mn, o.mn_flags, flags);
    vm.heap.set(u32, mn, vm.wk.mn_vmtarget, try vm.fieldId(f) + 1);
    vm.heap.set(u32, mn, vm.wk.mn_vmindex, f.offset);
}

/// The reference kind a method gets when nothing more specific is asked.
fn defaultRefKind(vm: *Vm, m: *const Method) i32 {
    if (m.flags.static) return REF_invokeStatic;
    if (m.name == vm.names.init) return REF_newInvokeSpecial;
    if (vm.class(m.class).isInterface()) return REF_invokeInterface;
    if (m.flags.private) return REF_invokeSpecial;
    return REF_invokeVirtual;
}

/// MethodHandleNatives.init(MemberName self, Object ref): from a
/// java.lang.reflect.Method, Constructor or Field.
fn mhnInit(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const target = ref(args, 1);
    if (ref(args, 0) == .null or target == .null) return vm.throwNpe(t);
    const cname = vm.str(vm.class(vm.heap.classOf(target)).name);
    if (std.mem.eql(u8, cname, "java/lang/reflect/Method") or std.mem.eql(u8, cname, "java/lang/reflect/Constructor")) {
        const slot = vm.heap.get(u32, target, try vm.fieldOffset(cname, "slot", "I"));
        const m = vm.methods.items[slot];
        const holder = try vm.mirror(t, m.class);
        try setMethod(vm, ref(args, 0), holder, m, defaultRefKind(vm, m));
    } else if (std.mem.eql(u8, cname, "java/lang/reflect/Field")) {
        const f = try natives.reflectField(vm, target);
        const holder = try vm.mirror(t, f.class);
        try setField(vm, ref(args, 0), holder, f, if (f.flags.static) REF_getStatic else REF_getField);
    } else return vm.throw(t, "java/lang/InternalError", "MemberName.init: unexpected reference");
    return 0;
}

/// MethodHandleNatives.expand(MemberName): fill in name and type.
fn mhnExpand(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const o = try offsets(vm);
    if (ref(args, 0) == .null) return vm.throwNpe(t);
    const id = mnTarget(vm, ref(args, 0));
    if (id == 0) return vm.throw(t, "java/lang/IllegalArgumentException", "MemberName not resolved");
    const flags = vm.heap.get(i32, ref(args, 0), o.mn_flags);
    const owner: ClassId, const name: Str, const desc: Str = if (flags & MN_IS_FIELD != 0) blk: {
        const f = vm.fieldById(id - 1);
        break :blk .{ f.class, f.name, f.desc };
    } else blk: {
        const m = vm.methods.items[id - 1];
        break :blk .{ m.class, m.name, m.desc };
    };
    if (vm.heap.getRef(ref(args, 0), o.mn_clazz) == .null) {
        const mirror = try vm.mirror(t, owner);
        vm.heap.setRef(ref(args, 0), o.mn_clazz, mirror);
    }
    if (vm.heap.getRef(ref(args, 0), o.mn_name) == .null) {
        const s = try vm.internedString(vm.str(name));
        vm.heap.setRef(ref(args, 0), o.mn_name, s);
    }
    if (vm.heap.getRef(ref(args, 0), o.mn_type) == .null) {
        const s = try vm.internedString(vm.str(desc));
        vm.heap.setRef(ref(args, 0), o.mn_type, s);
    }
    return 0;
}

/// Descriptor of class `cid` as a field type.
fn appendClassDesc(vm: *Vm, out: *std.ArrayList(u8), cid: ClassId) Error!void {
    const c = vm.class(cid);
    switch (c.kind) {
        .primitive => try out.append(vm.gpa, c.elem.descChar()),
        .array => try out.appendSlice(vm.gpa, vm.str(c.name)),
        .instance => {
            try out.append(vm.gpa, 'L');
            try out.appendSlice(vm.gpa, vm.str(c.name));
            try out.append(vm.gpa, ';');
        },
    }
}

/// The descriptor a MemberName's `type` denotes: a MethodType, a Class
/// (field type), a descriptor String, or {rtype, ptypes[]}.
fn typeDescriptor(vm: *Vm, t: *Thread, ty: Ref) Error!Str {
    if (ty == .null) return vm.throw(t, "java/lang/IllegalArgumentException", "MemberName has no type");
    const o = try offsets(vm);
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(vm.gpa);
    const tc = vm.heap.classOf(ty);
    const tname = vm.str(vm.class(tc).name);
    if (tc == vm.wk.string) {
        const s = try vm.stringToUtf8(vm.gpa, ty, true);
        defer vm.gpa.free(s);
        return vm.intern(s);
    } else if (tc == vm.wk.class) {
        try appendClassDesc(vm, &out, vm.classFromMirror(ty));
    } else if (std.mem.eql(u8, tname, "java/lang/invoke/MethodType")) {
        try out.append(vm.gpa, '(');
        const ptypes = vm.heap.getRef(ty, o.mt_ptypes);
        for (vm.heap.arrayData(u32, ptypes)) |p| try appendClassDesc(vm, &out, vm.classFromMirror(.from(p)));
        try out.append(vm.gpa, ')');
        try appendClassDesc(vm, &out, vm.classFromMirror(vm.heap.getRef(ty, o.mt_rtype)));
    } else if (std.mem.eql(u8, tname, "[Ljava/lang/Object;")) {
        const parts = vm.heap.arrayData(u32, ty);
        if (parts.len != 2) return vm.throw(t, "java/lang/InternalError", "bad MemberName type");
        try out.append(vm.gpa, '(');
        for (vm.heap.arrayData(u32, .from(parts[1]))) |p| try appendClassDesc(vm, &out, vm.classFromMirror(.from(p)));
        try out.append(vm.gpa, ')');
        try appendClassDesc(vm, &out, vm.classFromMirror(.from(parts[0])));
    } else return vm.throwFmt(t, "java/lang/InternalError", "bad MemberName type {s}", .{tname});
    return vm.intern(out.items);
}

/// MethodHandleNatives.resolve(MemberName self, Class caller): link the
/// symbolic reference, or throw the LinkageError bytecode would.
fn mhnResolve(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const o = try offsets(vm);
    const mn = ref(args, 0);
    if (mn == .null) return vm.throwNpe(t);
    if (mnTarget(vm, mn) != 0) return args[0];
    const clazz = vm.heap.getRef(mn, o.mn_clazz);
    const jname = vm.heap.getRef(mn, o.mn_name);
    if (clazz == .null or jname == .null) return vm.throw(t, "java/lang/IllegalArgumentException", "nothing to resolve");
    const owner = vm.classFromMirror(clazz);
    const name_utf8 = try vm.stringToUtf8(vm.gpa, jname, true);
    defer vm.gpa.free(name_utf8);
    const name = try vm.intern(name_utf8);
    const desc = try typeDescriptor(vm, t, vm.heap.getRef(mn, o.mn_type));
    const flags = vm.heap.get(i32, mn, o.mn_flags);
    var ref_kind = (flags >> MN_REFERENCE_KIND_SHIFT) & MN_REFERENCE_KIND_MASK;

    if (flags & MN_IS_FIELD != 0) {
        const f = vm.findField(owner, name, desc) orelse
            return vm.throwFmt(t, "java/lang/NoSuchFieldError", "{s}", .{name_utf8});
        const want_static = ref_kind == REF_getStatic or ref_kind == REF_putStatic;
        if (f.flags.static != want_static) return vm.throwFmt(t, "java/lang/IncompatibleClassChangeError", "{s}", .{name_utf8});
        const holder = try vm.mirror(t, f.class);
        try setField(vm, ref(args, 0), holder, f, ref_kind);
        return args[0];
    }
    if (flags & (MN_IS_METHOD | MN_IS_CONSTRUCTOR) == 0) return vm.throw(t, "java/lang/InternalError", "MemberName kind");
    const m = vm.findMethod(owner, name, desc) orelse {
        // Signature-polymorphic methods resolve for any descriptor.
        if (try polyMethod(vm, t, null, owner, name, desc)) |pm| {
            const holder = try vm.mirror(t, pm.class);
            try setMethod(vm, ref(args, 0), holder, pm, REF_invokeVirtual);
            return args[0];
        }
        return vm.throwFmt(t, "java/lang/NoSuchMethodError", "{s}.{s}{s}", .{ vm.str(vm.class(owner).name), name_utf8, vm.str(desc) });
    };
    const want_static = ref_kind == REF_invokeStatic;
    if (m.flags.static != want_static) return vm.throwFmt(t, "java/lang/IncompatibleClassChangeError", "{s}.{s}", .{ vm.str(vm.class(owner).name), name_utf8 });
    // Object methods called through an interface are virtual calls.
    if (ref_kind == REF_invokeInterface and !vm.class(m.class).isInterface()) ref_kind = REF_invokeVirtual;
    const holder = try vm.mirror(t, m.class);
    try setMethod(vm, ref(args, 0), holder, m, ref_kind);
    return args[0];
}

/// MethodHandleNatives.getMembers(defc, matchName, matchSig, matchFlags,
/// caller, skip, results[]): reflective member listing.
fn mhnGetMembers(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const defc = ref(args, 0);
    if (defc == .null or ref(args, 6) == .null) return vm.throwNpe(t);
    const cid = vm.classFromMirror(defc);
    const match_flags = natives.int(args, 3);
    var skip = natives.int(args, 5);
    const name: ?Str = if (ref(args, 1) == .null) null else blk: {
        const s = try vm.stringToUtf8(vm.gpa, ref(args, 1), true);
        defer vm.gpa.free(s);
        break :blk try vm.intern(s);
    };
    const sig: ?Str = if (ref(args, 2) == .null) null else blk: {
        const s = try vm.stringToUtf8(vm.gpa, ref(args, 2), true);
        defer vm.gpa.free(s);
        break :blk try vm.intern(s);
    };
    const cap = vm.heap.arrayLength(ref(args, 6));
    var count: i32 = 0;
    var c = cid;
    while (c != .none) {
        const cls = vm.class(c);
        if (match_flags & MN_IS_FIELD != 0) for (cls.fields) |*f| {
            if (name != null and f.name != name.?) continue;
            if (sig != null and f.desc != sig.?) continue;
            if (skip > 0) {
                skip -= 1;
                continue;
            }
            if (count < cap) {
                const holder = try vm.mirror(t, f.class);
                const mn: Ref = .from(vm.heap.arrayData(u32, ref(args, 6))[@intCast(count)]);
                if (mn != .null) try setField(vm, mn, holder, f, if (f.flags.static) REF_getStatic else REF_getField);
            }
            count += 1;
        };
        if (match_flags & (MN_IS_METHOD | MN_IS_CONSTRUCTOR) != 0) for (cls.methods) |*m| {
            const is_ctor = m.name == vm.names.init;
            if (is_ctor and match_flags & MN_IS_CONSTRUCTOR == 0) continue;
            if (!is_ctor and match_flags & MN_IS_METHOD == 0) continue;
            if (m.name == vm.names.clinit) continue;
            if (name != null and m.name != name.?) continue;
            if (sig != null and m.desc != sig.?) continue;
            if (skip > 0) {
                skip -= 1;
                continue;
            }
            if (count < cap) {
                const holder = try vm.mirror(t, m.class);
                const mn: Ref = .from(vm.heap.arrayData(u32, ref(args, 6))[@intCast(count)]);
                if (mn != .null) try setMethod(vm, mn, holder, m, defaultRefKind(vm, m));
            }
            count += 1;
        };
        if (match_flags & MN_SEARCH_SUPERCLASSES == 0) break;
        c = vm.class(c).super;
    }
    return @as(u32, @bitCast(count));
}

fn mhnObjectFieldOffset(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const f = try memberField(vm, t, ref(args, 0));
    return f.offset;
}

fn mhnStaticFieldOffset(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const f = try memberField(vm, t, ref(args, 0));
    return natives.static_offset_flag | f.offset;
}

fn mhnStaticFieldBase(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const f = try memberField(vm, t, ref(args, 0));
    return retRef(try vm.mirror(t, f.class));
}

fn mhnGetConstant(_: *Vm, _: *Thread, args: []u32) Error!u64 {
    return switch (natives.int(args, 0)) {
        5 => 1, // GC_LAMBDA_SUPPORT
        else => 0, // GC_COUNT_GWT and unknown
    };
}

fn mhnSetCallSiteTarget(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const o = try offsets(vm);
    if (ref(args, 0) == .null) return vm.throwNpe(t);
    vm.heap.setRef(ref(args, 0), o.cs_target, ref(args, 1));
    return 0;
}

fn mhnGetMemberVMInfo(_: *Vm, _: *Thread, _: []u32) Error!u64 {
    return 0;
}

// ------------------------------------------------------------- polymorphic calls

pub const PolyKey = struct { loader: u32, name: Str, desc: Str };

/// Information for invokeExact/invoke call sites.
pub const PolyLink = struct {
    invoker: *Method,
    /// Slot in `vm.interned` (a GC root) holding the appendix argument.
    appendix: u32,
};

fn polyKind(name: []const u8) ?Poly {
    const map = std.StaticStringMap(Poly).initComptime(.{
        .{ "invokeBasic", .invoke_basic },
        .{ "linkToStatic", .link_static },
        .{ "linkToSpecial", .link_special },
        .{ "linkToVirtual", .link_virtual },
        .{ "linkToInterface", .link_interface },
        .{ "invokeExact", .invoke_exact },
        .{ "invoke", .invoke_generic },
    });
    return map.get(name);
}

/// The synthetic method for a signature-polymorphic call of `owner.name`
/// with descriptor `desc`, or null if that is not one. `caller` is the
/// class of the call site (null when resolving reflectively).
pub fn polyMethod(vm: *Vm, t: *Thread, caller: ?*Vm.Class, owner: ClassId, name: Str, desc: Str) Error!?*Method {
    if (!std.mem.eql(u8, vm.str(vm.class(owner).name), "java/lang/invoke/MethodHandle") or vm.class(owner).loader != 0) return null;
    const o = try offsets(vm);
    const kind = polyKind(vm.str(name)) orelse return null;
    const linked = kind == .invoke_exact or kind == .invoke_generic;
    const loader: u32 = if (linked) (if (caller) |c| c.loader else 0) else 0;
    const key: PolyKey = .{ .loader = loader, .name = name, .desc = desc };
    if (vm.poly_methods.get(key)) |m| return m;

    const is_static = switch (kind) {
        .link_static, .link_special, .link_virtual, .link_interface => true,
        else => false,
    };
    const sig = Vm.parseSignature(vm.str(desc));
    const m = try vm.arena.create(Method);
    m.* = .{
        .name = name,
        .desc = desc,
        .flags = .{ .public = true, .final = true, .native = true, .static = is_static, .transient_or_varargs = true },
        .ret = sig.ret,
        .class = owner,
        .id = @fromBackingInt(@intCast(@as(u32, @intCast(vm.methods.items.len)))),
        .arg_slots = sig.arg_slots + @intFromBool(!is_static),
        .native = polyNative,
        .poly = kind,
    };
    try vm.methods.append(vm.gpa, m);
    if (linked) {
        // Ask the library for the invoker (a LambdaForm method taking the
        // handle, the arguments and an appendix) now, at link time.
        const caller_mirror: Ref = if (caller) |c| try vm.mirror(t, c.id) else .null;
        const cm = try vm.pushHandle(caller_mirror);
        defer vm.popHandles(cm);
        const jname = try vm.pushHandle(try vm.internedString(vm.str(name)));
        const jdesc = try vm.pushHandle(try vm.internedString(vm.str(desc)));
        const obj_array = vm.loadClassByName("[Ljava/lang/Object;") catch return error.InternalError;
        const appendix = try vm.pushHandle(try vm.newArray(t, obj_array, 1));
        const defc = try vm.mirror(t, o.method_handle);
        const r = try vm.callStatic(t, "java/lang/invoke/MethodHandleNatives", "linkMethod", "(Ljava/lang/Class;ILjava/lang/Class;Ljava/lang/String;Ljava/lang/Object;[Ljava/lang/Object;)Ljava/lang/invoke/MemberName;", &.{
            .{ .ref = vm.handle(cm) },      .{ .int = REF_invokeVirtual },  .{ .ref = defc },
            .{ .ref = vm.handle(jname) },   .{ .ref = vm.handle(jdesc) }, .{ .ref = vm.handle(appendix) },
        });
        const invoker = try memberMethod(vm, t, .from(@truncate(r)));
        if (invoker.arg_slots != m.arg_slots + 1 or !invoker.flags.static) return vm.throw(t, "java/lang/InternalError", "bad invoker signature");
        const app = vm.heap.arrayData(u32, vm.handle(appendix))[0];
        try vm.poly_links.put(vm.gpa, m, .{ .invoker = invoker, .appendix = try vm.pin(.from(app)) });
    }
    try vm.poly_methods.put(vm.gpa, key, m);
    return m;
}

/// The method a signature-polymorphic call with arguments at slots
/// `base..` really runs; it takes the same arguments, except that linkTo*
/// drop the trailing MemberName and invokeExact/invoke append the call
/// site's appendix (written here, just past the arguments).
pub fn polyTarget(vm: *Vm, t: *Thread, poly: *Method, base: u32) Error!*Method {
    const s = t.slots;
    switch (poly.poly) {
        .invoke_basic => {
            const o = try offsets(vm);
            const mh: Ref = .from(s[base]);
            if (mh == .null) return vm.throwNpe(t);
            const form = vm.heap.getRef(mh, o.mh_form);
            return memberMethod(vm, t, vm.heap.getRef(form, o.lf_vmentry));
        },
        .link_static, .link_special => return memberMethod(vm, t, .from(s[base + poly.arg_slots - 1])),
        .link_virtual, .link_interface => {
            const m = try memberMethod(vm, t, .from(s[base + poly.arg_slots - 1]));
            const recv: Ref = .from(s[base]);
            if (recv == .null) return vm.throwNpe(t);
            if (m.flags.private or m.name == vm.names.init) return m;
            return vm.selectVirtual(vm.heap.classOf(recv), m);
        },
        .invoke_exact, .invoke_generic => {
            if (s[base] == 0) return vm.throwNpe(t);
            const link = vm.poly_links.get(poly) orelse return error.InternalError;
            s[base + poly.arg_slots] = vm.interned.items[link.appendix].raw();
            t.tags[base + poly.arg_slots] = 1;
            return link.invoker;
        },
        .none => unreachable,
    }
}

/// Signature-polymorphic call reached through a native call path (e.g.
/// `Vm.call`): the interpreter normally handles these inline.
fn polyNative(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const frame = t.frames.items[t.frames.items.len - 1];
    const poly = frame.method;
    const base: u32 = @intCast((@intFromPtr(args.ptr) - @intFromPtr(t.slots.ptr)) / @sizeOf(u32));
    const target = try polyTarget(vm, t, poly, base);
    return interp.invokeFromNative(vm, t, target, base);
}

// ------------------------------------------------------------- constants

/// ldc of a CONSTANT_MethodType (descriptor `desc`) seen from `c`.
pub fn methodTypeConstant(vm: *Vm, t: *Thread, c: *Vm.Class, desc: Str) Error!Ref {
    const jdesc = try vm.pushHandle(try vm.internedString(vm.str(desc)));
    defer vm.popHandles(jdesc);
    const loader = vm.loaderRef(c.loader);
    const r = try vm.callStatic(t, "java/lang/invoke/MethodType", "fromMethodDescriptorString", "(Ljava/lang/String;Ljava/lang/ClassLoader;)Ljava/lang/invoke/MethodType;", &.{
        .{ .ref = vm.handle(jdesc) }, .{ .ref = loader },
    });
    return .from(@truncate(r));
}

/// ldc of a CONSTANT_MethodHandle at `idx` in `c`.
pub fn methodHandleConstant(vm: *Vm, t: *Thread, c: *Vm.Class, idx: u16) Error!Ref {
    const kind: i32 = @intCast(c.cp.data(idx) >> 16);
    const mr = try vm.memberInfo(c, @truncate(c.cp.data(idx)));
    const h0: u32 = @intCast(vm.handles.items.len);
    defer vm.popHandles(h0);
    const caller = try vm.pushHandle(try vm.mirror(t, c.id));
    const defc = try vm.pushHandle(try vm.mirror(t, try vm.loadClassFrom(t, c.loader, mr.owner_name, true)));
    const name = try vm.pushHandle(try vm.internedString(vm.str(mr.name)));
    const ty = try vm.pushHandle(if (kind <= REF_putStatic)
        try vm.mirror(t, try vm.classForDesc(t, c.loader, vm.str(mr.desc)))
    else
        try methodTypeConstant(vm, t, c, mr.desc));
    const r = try vm.callStatic(t, "java/lang/invoke/MethodHandleNatives", "linkMethodHandleConstant", "(Ljava/lang/Class;ILjava/lang/Class;Ljava/lang/String;Ljava/lang/Object;)Ljava/lang/invoke/MethodHandle;", &.{
        .{ .ref = vm.handle(caller) }, .{ .int = kind },            .{ .ref = vm.handle(defc) },
        .{ .ref = vm.handle(name) },   .{ .ref = vm.handle(ty) },
    });
    return .from(@truncate(r));
}

/// ldc of a MethodType or MethodHandle constant, cached in the pool.
pub fn ldcObject(vm: *Vm, t: *Thread, c: *Vm.Class, idx: u16) Error!Ref {
    const obj = switch (c.cp.tag(idx)) {
        .object_resolved => return vm.interned.items[c.cp.data(idx)],
        .method_type => try methodTypeConstant(vm, t, c, @fromBackingInt(@intCast(c.cp.data(idx)))),
        .method_handle => try methodHandleConstant(vm, t, c, idx),
        else => return error.InternalError,
    };
    c.cp.set(idx, .object_resolved, try vm.pin(obj));
    return obj;
}

// ------------------------------------------------------------- anonymous classes

/// Unsafe.defineAnonymousClass(Class host, byte[] data, Object[] cpPatches)
fn unsafeDefineAnonymousClass(vm: *Vm, t: *Thread, args: []u32) Error!u64 {
    const host_mirror = ref(args, 1);
    const data = ref(args, 2);
    if (host_mirror == .null or data == .null) return vm.throwNpe(t);
    const host = vm.class(vm.classFromMirror(host_mirror));
    const bytes = try vm.gpa.dupe(u8, vm.heap.arrayData(u8, data));
    defer vm.gpa.free(bytes);
    var cf = classfile.parse(vm.arena, vm.gpa, &vm.strings, &vm.attr_names, bytes) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return vm.throw(t, "java/lang/ClassFormatError", "anonymous class"),
    };
    const patches = ref(args, 3);
    if (patches != .null) {
        const n = @min(vm.heap.arrayLength(patches), cf.cp.entries.len);
        for (1..n) |i| {
            const p: Ref = .from(vm.heap.arrayData(u32, ref(args, 3))[i]);
            if (p == .null) continue;
            const idx: u16 = @intCast(i);
            switch (cf.cp.tag(idx)) {
                .utf8 => {
                    const s = try vm.stringToUtf8(vm.gpa, p, true);
                    defer vm.gpa.free(s);
                    cf.cp.set(idx, .utf8, @backingInt(try vm.intern(s)));
                },
                .class => cf.cp.set(idx, .class_resolved, vm.classFromMirror(p).raw()),
                // A "pseudo-string": ldc pushes the patch object itself.
                .string => cf.cp.set(idx, .string_resolved, try vm.pin(p)),
                else => return vm.throw(t, "java/lang/IllegalArgumentException", "unsupported constant pool patch"),
            }
        }
    }
    // A unique name, as HotSpot gives anonymous classes: Name/N.
    vm.anon_counter += 1;
    var buf: [600]u8 = undefined;
    const base_name = vm.str(cf.cp.className(cf.this_class));
    const name = std.fmt.bufPrint(&buf, "{s}/{d}", .{ base_name, vm.anon_counter }) catch return error.InternalError;
    cf.cp.set(cf.this_class, .class, @backingInt(try vm.intern(name)));
    const cid = try vm.defineParsed(t, &cf, host.loader, host.protection_domain);
    vm.class(cid).host = host.id;
    return retRef(try vm.mirror(t, cid));
}

pub const entries = [_]Entry{
    .{ "java/lang/invoke/MethodHandleNatives.registerNatives()V", natives.noop },
    .{ "java/lang/invoke/MethodHandleNatives.getConstant(I)I", mhnGetConstant },
    .{ "java/lang/invoke/MethodHandleNatives.getNamedCon(I[Ljava/lang/Object;)I", natives.returnZero },
    .{ "java/lang/invoke/MethodHandleNatives.init(Ljava/lang/invoke/MemberName;Ljava/lang/Object;)V", mhnInit },
    .{ "java/lang/invoke/MethodHandleNatives.expand(Ljava/lang/invoke/MemberName;)V", mhnExpand },
    .{ "java/lang/invoke/MethodHandleNatives.resolve(Ljava/lang/invoke/MemberName;Ljava/lang/Class;)Ljava/lang/invoke/MemberName;", mhnResolve },
    .{ "java/lang/invoke/MethodHandleNatives.getMembers(Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;ILjava/lang/Class;I[Ljava/lang/invoke/MemberName;)I", mhnGetMembers },
    .{ "java/lang/invoke/MethodHandleNatives.objectFieldOffset(Ljava/lang/invoke/MemberName;)J", mhnObjectFieldOffset },
    .{ "java/lang/invoke/MethodHandleNatives.staticFieldOffset(Ljava/lang/invoke/MemberName;)J", mhnStaticFieldOffset },
    .{ "java/lang/invoke/MethodHandleNatives.staticFieldBase(Ljava/lang/invoke/MemberName;)Ljava/lang/Object;", mhnStaticFieldBase },
    .{ "java/lang/invoke/MethodHandleNatives.getMemberVMInfo(Ljava/lang/invoke/MemberName;)Ljava/lang/Object;", mhnGetMemberVMInfo },
    .{ "java/lang/invoke/MethodHandleNatives.setCallSiteTargetNormal(Ljava/lang/invoke/CallSite;Ljava/lang/invoke/MethodHandle;)V", mhnSetCallSiteTarget },
    .{ "java/lang/invoke/MethodHandleNatives.setCallSiteTargetVolatile(Ljava/lang/invoke/CallSite;Ljava/lang/invoke/MethodHandle;)V", mhnSetCallSiteTarget },
    .{ "sun/misc/Unsafe.defineAnonymousClass(Ljava/lang/Class;[B[Ljava/lang/Object;)Ljava/lang/Class;", unsafeDefineAnonymousClass },
};
