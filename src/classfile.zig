//! Java 8 class file parser (JVMS SE 8 §4, major version 45..52) built on
//! `std.Io.Reader`. Constant kinds introduced after Java 8 (Dynamic, Module,
//! Package) are rejected as malformed.
//!
//! The constant pool is a `std.MultiArrayList` of `{tag: u8, data: u32}` so a
//! slot costs exactly 5 bytes: the tag lives in its own byte array and the
//! payload in a u32 array. Utf8 payloads are interned `Str` offsets, two-index
//! entries (refs, NameAndType, ...) pack both u16 indices into the u32, and
//! long/double use two slots (as the spec already reserves) holding the high
//! and low halves. Once resolved, an entry's tag is flipped to a `*_resolved`
//! variant and its payload becomes a compressed id (class id, field id,
//! method id, interned-string slot).
const std = @import("std");
const Allocator = std.mem.Allocator;
const Reader = std.Io.Reader;
const StringPool = @import("StringPool.zig");
const Str = StringPool.Str;

pub const Tag = enum(u8) {
    unusable = 0,
    utf8 = 1,
    integer = 3,
    float = 4,
    long = 5,
    double = 6,
    class = 7,
    string = 8,
    fieldref = 9,
    methodref = 10,
    interface_methodref = 11,
    name_and_type = 12,
    method_handle = 15,
    method_type = 16,
    invoke_dynamic = 18,
    // Resolved forms. Payload is a VM-wide id.
    class_resolved = 32,
    string_resolved = 33,
    fieldref_resolved = 34,
    methodref_resolved = 35,
    interface_methodref_resolved = 36,
    /// ldc of a MethodType/MethodHandle: slot in `Vm.interned`.
    object_resolved = 37,
    _,
};

pub const ConstantPool = struct {
    entries: std.MultiArrayList(Entry) = .empty,

    pub const Entry = struct {
        tag: Tag,
        data: u32,
    };

    pub inline fn tag(cp: *const ConstantPool, i: u16) Tag {
        return cp.entries.items(.tag)[i];
    }
    pub inline fn data(cp: *const ConstantPool, i: u16) u32 {
        return cp.entries.items(.data)[i];
    }
    pub inline fn set(cp: *ConstantPool, i: u16, t: Tag, d: u32) void {
        cp.entries.items(.data)[i] = d;
        cp.entries.items(.tag)[i] = t;
    }
    pub fn utf8(cp: *const ConstantPool, i: u16) Str {
        std.debug.assert(cp.tag(i) == .utf8);
        return @fromBackingInt(@intCast(cp.data(i)));
    }
    /// Name of a CONSTANT_Class (unresolved) entry.
    pub fn className(cp: *const ConstantPool, i: u16) Str {
        return @fromBackingInt(@intCast(cp.data(i)));
    }
    pub fn hi16(cp: *const ConstantPool, i: u16) u16 {
        return @truncate(cp.data(i) >> 16);
    }
    pub fn lo16(cp: *const ConstantPool, i: u16) u16 {
        return @truncate(cp.data(i));
    }
    pub fn long(cp: *const ConstantPool, i: u16) u64 {
        return (@as(u64, cp.data(i)) << 32) | cp.data(i + 1);
    }
    /// Member reference: (class index, name, descriptor).
    pub fn memberRef(cp: *const ConstantPool, i: u16) MemberRef {
        const nat = cp.lo16(i);
        return .{
            .class_index = cp.hi16(i),
            .name = cp.utf8(cp.hi16(nat)),
            .desc = cp.utf8(cp.lo16(nat)),
        };
    }
    pub const MemberRef = struct { class_index: u16, name: Str, desc: Str };
};

pub const AccessFlags = bitpack struct(u16) {
    public: bool = false, // 0x0001
    private: bool = false, // 0x0002
    protected: bool = false, // 0x0004
    static: bool = false, // 0x0008
    final: bool = false, // 0x0010
    /// ACC_SYNCHRONIZED on methods, ACC_SUPER on classes.
    synchronized: bool = false, // 0x0020
    /// ACC_VOLATILE on fields, ACC_BRIDGE on methods.
    volatile_or_bridge: bool = false, // 0x0040
    /// ACC_TRANSIENT on fields, ACC_VARARGS on methods.
    transient_or_varargs: bool = false, // 0x0080
    native: bool = false, // 0x0100
    interface: bool = false, // 0x0200
    abstract: bool = false, // 0x0400
    strict: bool = false, // 0x0800
    synthetic: bool = false, // 0x1000
    annotation: bool = false, // 0x2000
    @"enum": bool = false, // 0x4000
    _: u1 = 0,
};

pub const Handler = extern struct {
    start_pc: u16,
    end_pc: u16,
    handler_pc: u16,
    /// Constant pool index of the caught class; 0 = catch everything.
    catch_type: u16,
};

pub const LineEntry = extern struct { pc: u16, line: u16 };

pub const Code = struct {
    max_stack: u16,
    max_locals: u16,
    bytecode: []u8,
    handlers: []const Handler,
    lines: []const LineEntry,
};

pub const FieldInfo = struct {
    flags: AccessFlags,
    name: Str,
    desc: Str,
    /// ConstantValue attribute cp index, 0 if absent.
    constant_value: u16,
    extra: ?*const Extra = null,
};

pub const MethodInfo = struct {
    flags: AccessFlags,
    name: Str,
    desc: Str,
    code: ?Code,
    extra: ?*const Extra = null,
};

/// Attributes only reflection reads (generic signature, runtime-visible
/// annotations, checked exceptions), allocated only for the classes and
/// members that have any: most have none, so this costs one null pointer.
/// Annotation data is the raw attribute body, as java.lang.reflect parses it.
pub const Extra = struct {
    signature: Str = .empty,
    annotations: []const u8 = &.{},
    param_annotations: []const u8 = &.{},
    annotation_default: []const u8 = &.{},
    type_annotations: []const u8 = &.{},
    /// Exceptions attribute: constant pool class indexes.
    exceptions: []const u16 = &.{},
};

/// Collects `Extra` attributes while a member's attributes are read.
const ExtraNames = struct {
    signature: Str,
    annotations: Str,
    param_annotations: Str,
    annotation_default: Str,
    type_annotations: Str,
    exceptions: Str,

    fn init(strings: *StringPool, gpa: Allocator) !ExtraNames {
        return .{
            .signature = try strings.intern(gpa, "Signature"),
            .annotations = try strings.intern(gpa, "RuntimeVisibleAnnotations"),
            .param_annotations = try strings.intern(gpa, "RuntimeVisibleParameterAnnotations"),
            .annotation_default = try strings.intern(gpa, "AnnotationDefault"),
            .type_annotations = try strings.intern(gpa, "RuntimeVisibleTypeAnnotations"),
            .exceptions = try strings.intern(gpa, "Exceptions"),
        };
    }

    /// Consume attribute `name` (body length `len`) into `extra` if it is one
    /// of ours; false if the caller should handle or skip it.
    fn take(n: *const ExtraNames, arena: Allocator, cp: *const ConstantPool, r: *Reader, name: Str, len: u32, extra: *?*Extra) !bool {
        const which: enum { signature, annotations, param, default, type_ann, exceptions } =
            if (name == n.signature and len == 2) .signature else if (name == n.annotations) .annotations else if (name == n.param_annotations) .param else if (name == n.annotation_default) .default else if (name == n.type_annotations) .type_ann else if (name == n.exceptions) .exceptions else return false;
        if (extra.* == null) {
            const e = try arena.create(Extra);
            e.* = .{};
            extra.* = e;
        }
        const e = extra.*.?;
        switch (which) {
            .signature => e.signature = cp.utf8(try r.takeInt(u16, .big)),
            .annotations => e.annotations = try arena.dupe(u8, try r.take(len)),
            .param => e.param_annotations = try arena.dupe(u8, try r.take(len)),
            .default => e.annotation_default = try arena.dupe(u8, try r.take(len)),
            .type_ann => e.type_annotations = try arena.dupe(u8, try r.take(len)),
            .exceptions => {
                const list = try arena.alloc(u16, try r.takeInt(u16, .big));
                for (list) |*x| x.* = try r.takeInt(u16, .big);
                e.exceptions = list;
            },
        }
        return true;
    }
};

pub const BootstrapMethod = struct {
    method_ref: u16,
    args: []const u16,
};

/// Nesting information from the InnerClasses/EnclosingMethod attributes,
/// only allocated for nested classes.
pub const Nesting = struct {
    /// Declaring (outer) class name, .empty for local/anonymous classes.
    outer: Str = .empty,
    /// Simple name, .empty for anonymous classes.
    inner_name: Str = .empty,
    inner_flags: u16 = 0,
    /// EnclosingMethod attribute (local and anonymous classes).
    enclosing_class: Str = .empty,
    enclosing_method_name: Str = .empty,
    enclosing_method_desc: Str = .empty,
    /// Member classes this class declares (Class.getDeclaredClasses).
    members: []const Str = &.{},
};

pub const ClassFile = struct {
    minor: u16,
    major: u16,
    cp: ConstantPool,
    flags: AccessFlags,
    this_class: u16,
    super_class: u16,
    interfaces: []const u16,
    fields: []const FieldInfo,
    methods: []const MethodInfo,
    source_file: Str,
    bootstrap_methods: []const BootstrapMethod,
    nesting: ?*const Nesting,
    extra: ?*const Extra = null,
};

pub const ParseError = error{ BadMagic, UnsupportedVersion, BadConstantPool, TruncatedClassFile } || Allocator.Error;

/// Attribute names the parser looks for, interned once per VM.
pub const AttrNames = struct {
    code: Str,
    constant_value: Str,
    source_file: Str,
    line_numbers: Str,
    bootstrap_methods: Str,
    inner_classes: Str,
    enclosing_method: Str,
    extra: ExtraNames,

    pub fn init(strings: *StringPool, gpa: Allocator) !AttrNames {
        return .{
            .code = try strings.intern(gpa, "Code"),
            .constant_value = try strings.intern(gpa, "ConstantValue"),
            .source_file = try strings.intern(gpa, "SourceFile"),
            .line_numbers = try strings.intern(gpa, "LineNumberTable"),
            .bootstrap_methods = try strings.intern(gpa, "BootstrapMethods"),
            .inner_classes = try strings.intern(gpa, "InnerClasses"),
            .enclosing_method = try strings.intern(gpa, "EnclosingMethod"),
            .extra = try .init(strings, gpa),
        };
    }
};

/// Parse `bytes`. Everything the result points to is allocated with
/// `arena` (class metadata lives for the lifetime of the VM), `bytes` can be
/// freed afterwards.
pub fn parse(arena: Allocator, gpa: Allocator, strings: *StringPool, names: *const AttrNames, bytes: []const u8) ParseError!ClassFile {
    var r: Reader = .fixed(bytes);
    return parseInner(arena, gpa, strings, names, &r) catch |err| switch (err) {
        error.EndOfStream, error.ReadFailed => error.TruncatedClassFile,
        else => |e| e,
    };
}

fn parseInner(arena: Allocator, gpa: Allocator, strings: *StringPool, names: *const AttrNames, r: *Reader) !ClassFile {
    if (try r.takeInt(u32, .big) != 0xCAFEBABE) return error.BadMagic;
    const minor = try r.takeInt(u16, .big);
    const major = try r.takeInt(u16, .big);
    if (major < 45 or major > 52) return error.UnsupportedVersion; // up to Java 8

    var cp: ConstantPool = .{};
    const cp_count = try r.takeInt(u16, .big);
    try cp.entries.setCapacity(arena, cp_count);
    cp.entries.appendAssumeCapacity(.{ .tag = .unusable, .data = 0 });
    var i: u16 = 1;
    while (i < cp_count) : (i += 1) {
        const raw_tag = try r.takeByte();
        const t: Tag = @fromBackingInt(@intCast(raw_tag));
        const d: u32 = switch (t) {
            .utf8 => blk: {
                const len = try r.takeInt(u16, .big);
                const s = try r.take(len);
                break :blk @backingInt(try strings.intern(gpa, s));
            },
            .integer, .float => try r.takeInt(u32, .big),
            .long, .double => {
                const hi = try r.takeInt(u32, .big);
                const lo = try r.takeInt(u32, .big);
                if (i + 1 >= cp_count) return error.BadConstantPool;
                cp.entries.appendAssumeCapacity(.{ .tag = t, .data = hi });
                cp.entries.appendAssumeCapacity(.{ .tag = .unusable, .data = lo });
                i += 1;
                continue;
            },
            .class, .string, .method_type => try r.takeInt(u16, .big),
            .fieldref, .methodref, .interface_methodref, .name_and_type, .invoke_dynamic => try r.takeInt(u32, .big),
            .method_handle => blk: {
                const kind = try r.takeByte();
                const ref = try r.takeInt(u16, .big);
                break :blk (@as(u32, kind) << 16) | ref;
            },
            else => return error.BadConstantPool,
        };
        cp.entries.appendAssumeCapacity(.{ .tag = t, .data = d });
    }
    // Class names are stored directly as their Str so that resolution never
    // needs the extra indirection.
    for (cp.entries.items(.tag), cp.entries.items(.data)) |t, *d| {
        switch (t) {
            .class, .string, .method_type => {
                if (d.* >= cp_count or cp.tag(@intCast(d.*)) != .utf8) return error.BadConstantPool;
                d.* = cp.data(@intCast(d.*));
            },
            else => {},
        }
    }

    const flags: AccessFlags = @fromBackingInt(try r.takeInt(u16, .big));
    const this_class = try r.takeInt(u16, .big);
    const super_class = try r.takeInt(u16, .big);

    const interfaces = try arena.alloc(u16, try r.takeInt(u16, .big));
    for (interfaces) |*iface| iface.* = try r.takeInt(u16, .big);

    const code_str = names.code;
    const cv_str = names.constant_value;
    const sf_str = names.source_file;
    const lnt_str = names.line_numbers;
    const bsm_str = names.bootstrap_methods;
    const inner_str = names.inner_classes;
    const enclosing_str = names.enclosing_method;
    const extra_names = &names.extra;

    const fields = try arena.alloc(FieldInfo, try r.takeInt(u16, .big));
    for (fields) |*f| {
        f.* = .{
            .flags = @fromBackingInt(try r.takeInt(u16, .big)),
            .name = cp.utf8(try r.takeInt(u16, .big)),
            .desc = cp.utf8(try r.takeInt(u16, .big)),
            .constant_value = 0,
        };
        var extra: ?*Extra = null;
        var attr_count = try r.takeInt(u16, .big);
        while (attr_count > 0) : (attr_count -= 1) {
            const name = cp.utf8(try r.takeInt(u16, .big));
            const len = try r.takeInt(u32, .big);
            if (name == cv_str and len == 2) {
                f.constant_value = try r.takeInt(u16, .big);
            } else if (!try extra_names.take(arena, &cp, r, name, len, &extra)) try r.discardAll(len);
        }
        f.extra = extra;
    }

    const methods = try arena.alloc(MethodInfo, try r.takeInt(u16, .big));
    for (methods) |*m| {
        m.* = .{
            .flags = @fromBackingInt(try r.takeInt(u16, .big)),
            .name = cp.utf8(try r.takeInt(u16, .big)),
            .desc = cp.utf8(try r.takeInt(u16, .big)),
            .code = null,
        };
        var extra: ?*Extra = null;
        defer m.extra = extra;
        var attr_count = try r.takeInt(u16, .big);
        while (attr_count > 0) : (attr_count -= 1) {
            const name = cp.utf8(try r.takeInt(u16, .big));
            const len = try r.takeInt(u32, .big);
            if (name != code_str) {
                if (!try extra_names.take(arena, &cp, r, name, len, &extra)) try r.discardAll(len);
                continue;
            }
            const max_stack = try r.takeInt(u16, .big);
            const max_locals = try r.takeInt(u16, .big);
            const code_len = try r.takeInt(u32, .big);
            const bytecode = try arena.dupe(u8, try r.take(code_len));
            const handlers = try arena.alloc(Handler, try r.takeInt(u16, .big));
            for (handlers) |*h| h.* = try r.takeStruct(Handler, .big);
            var lines: []LineEntry = &.{};
            var code_attrs = try r.takeInt(u16, .big);
            while (code_attrs > 0) : (code_attrs -= 1) {
                const an = cp.utf8(try r.takeInt(u16, .big));
                const al = try r.takeInt(u32, .big);
                if (an == lnt_str) {
                    const n = try r.takeInt(u16, .big);
                    // A method can have several LineNumberTable attributes; concatenate.
                    const old = lines;
                    lines = try arena.alloc(LineEntry, old.len + n);
                    @memcpy(lines[0..old.len], old);
                    for (lines[old.len..]) |*l| l.* = try r.takeStruct(LineEntry, .big);
                } else try r.discardAll(al);
            }
            m.code = .{
                .max_stack = max_stack,
                .max_locals = max_locals,
                .bytecode = bytecode,
                .handlers = handlers,
                .lines = lines,
            };
        }
    }

    var source_file: Str = .empty;
    var bootstrap_methods: []BootstrapMethod = &.{};
    var nesting: ?*Nesting = null;
    var class_extra: ?*Extra = null;
    var attr_count = try r.takeInt(u16, .big);
    while (attr_count > 0) : (attr_count -= 1) {
        const name = cp.utf8(try r.takeInt(u16, .big));
        const len = try r.takeInt(u32, .big);
        if (name == sf_str and len == 2) {
            source_file = cp.utf8(try r.takeInt(u16, .big));
        } else if (name == bsm_str) {
            bootstrap_methods = try arena.alloc(BootstrapMethod, try r.takeInt(u16, .big));
            for (bootstrap_methods) |*b| {
                b.method_ref = try r.takeInt(u16, .big);
                const args = try arena.alloc(u16, try r.takeInt(u16, .big));
                for (args) |*a| a.* = try r.takeInt(u16, .big);
                b.args = args;
            }
        } else if (name == inner_str) {
            var n = try r.takeInt(u16, .big);
            var members: std.ArrayList(Str) = .empty;
            defer members.deinit(gpa);
            while (n > 0) : (n -= 1) {
                const inner = try r.takeInt(u16, .big);
                const outer = try r.takeInt(u16, .big);
                const inner_name = try r.takeInt(u16, .big);
                const inner_flags = try r.takeInt(u16, .big);
                if (outer != 0 and inner != 0 and inner != this_class and cp.className(outer) == cp.className(this_class)) {
                    try members.append(gpa, cp.className(inner));
                }
                if (inner != this_class) continue;
                if (nesting == null) {
                    nesting = try arena.create(Nesting);
                    nesting.?.* = .{};
                }
                if (outer != 0) nesting.?.outer = cp.className(outer);
                if (inner_name != 0) nesting.?.inner_name = cp.utf8(inner_name);
                nesting.?.inner_flags = inner_flags;
            }
            if (members.items.len > 0) {
                if (nesting == null) {
                    nesting = try arena.create(Nesting);
                    nesting.?.* = .{};
                }
                nesting.?.members = try arena.dupe(Str, members.items);
            }
        } else if (name == enclosing_str and len == 4) {
            const class_idx = try r.takeInt(u16, .big);
            const method_idx = try r.takeInt(u16, .big);
            if (nesting == null) {
                nesting = try arena.create(Nesting);
                nesting.?.* = .{};
            }
            nesting.?.enclosing_class = cp.className(class_idx);
            if (method_idx != 0) {
                nesting.?.enclosing_method_name = cp.utf8(cp.hi16(method_idx));
                nesting.?.enclosing_method_desc = cp.utf8(cp.lo16(method_idx));
            }
        } else if (!try extra_names.take(arena, &cp, r, name, len, &class_extra)) try r.discardAll(len);
    }

    return .{
        .extra = class_extra,
        .minor = minor,
        .major = major,
        .cp = cp,
        .flags = flags,
        .this_class = this_class,
        .super_class = super_class,
        .interfaces = interfaces,
        .fields = fields,
        .methods = methods,
        .source_file = source_file,
        .bootstrap_methods = bootstrap_methods,
        .nesting = nesting,
    };
}

test "constant pool entry is 5 bytes" {
    const MAL = std.MultiArrayList(ConstantPool.Entry);
    // One byte of tag + four bytes of payload per slot.
    try std.testing.expectEqual(@as(usize, 1), @sizeOf(@FieldType(ConstantPool.Entry, "tag")));
    try std.testing.expectEqual(@as(usize, 4), @sizeOf(@FieldType(ConstantPool.Entry, "data")));
    _ = MAL;
}
