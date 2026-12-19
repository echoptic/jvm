//! The virtual machine: class loading/linking/initialization, constant pool
//! resolution, object/array/string allocation, GC root enumeration and the
//! Zig -> Java call interface.
const Vm = @This();
const threads_mod = @import("threads.zig");
const std = @import("std");
const prof_mod = @import("prof.zig");
const Io = std.Io;
const Allocator = std.mem.Allocator;
const types = @import("types.zig");
const Ref = types.Ref;
const ClassId = types.ClassId;
const Kind = types.Kind;
const Header = types.Header;
const StringPool = @import("StringPool.zig");
const Str = StringPool.Str;
const classfile = @import("classfile.zig");
const ConstantPool = classfile.ConstantPool;
const AccessFlags = classfile.AccessFlags;
const ClassPath = @import("ClassPath.zig");
const Heap = @import("Heap.zig");
const interp = @import("interp.zig");
const natives = @import("natives.zig");
const invoke = @import("invoke.zig");

gpa: Allocator,
arena: Allocator,
io: Io,
strings: StringPool,
class_path: ClassPath,
heap: Heap,

classes: std.ArrayList(*Class) = .empty,
/// (loader id << 32 | name) -> class, for defining and initiating loaders.
class_map: std.AutoHashMapUnmanaged(u64, ClassId) = .empty,
/// Packages ("java/lang") of the classes the boot loader defined, for
/// Package.getSystemPackage0.
boot_packages: std.array_hash_map.Auto(Str, void) = .empty,
/// Class loader objects by loader id (GC roots); id 0 is the boot loader.
/// An id is stored in a hidden field of the ClassLoader object, because
/// the object itself moves.
loaders: std.ArrayList(Ref) = .empty,
methods: std.ArrayList(*Method) = .empty,
/// Interned java.lang.String objects (GC roots) and their content index.
interned: std.ArrayList(Ref) = .empty,
intern_map: std.AutoHashMapUnmanaged(Str, u32) = .empty,
/// Refs held by Zig code across calls into Java (see `pushHandle`).
handles: std.ArrayList(Ref) = .empty,
/// (receiver class, resolved method) -> selected method, for dispatch that
/// cannot go through a vtable (interfaces, miranda/default methods).
dispatch_cache: std.AutoHashMapUnmanaged(u64, *Method) = .empty,
/// Direct-mapped front for `dispatch_cache` (interface calls hit it often).
dispatch_l1: [1024]DispatchEntry = @splat(.{}),
/// Synthetic lambda classes created by invokedynamic -> their targets.
lambdas: std.AutoHashMapUnmanaged(ClassId, @import("indy.zig").Lambda) = .empty,
lambda_counter: u32 = 0,
/// java.lang.invoke support (see invoke.zig).
jli: invoke.Offsets = .{},
poly_methods: std.AutoHashMapUnmanaged(invoke.PolyKey, *Method) = .empty,
poly_links: std.AutoHashMapUnmanaged(*Method, invoke.PolyLink) = .empty,
anon_counter: u32 = 0,
/// The main thread (also in `threads`).
thread: Thread,
/// Every live thread.
threads: std.ArrayList(*Thread) = .empty,
/// Slots per thread stack.
stack_slots: u32,
/// The global VM lock and the thread holding it.
gil: threads_mod.Gil = .{},
cur: *Thread = undefined,
/// Monitors in use, by object address (re-keyed by the GC).
monitors: std.AutoHashMapUnmanaged(u32, *threads_mod.Monitor) = .empty,
ticker: ?std.Thread = null,
/// The main thread while it waits for non-daemon threads to end.
main_waiter: ?*Thread = null,

names: Names,
attr_names: classfile.AttrNames,
wk: WellKnown = .{},
/// Misc GC roots owned by the VM.
roots: Roots = .{},
exit_status: ?u8 = null,
/// java.class.path, sun.boot.class.path, java.ext.dirs
main_class_path: []const u8 = "",
boot_class_path: []const u8 = "",
ext_dirs: []const u8 = "",
java_home: []const u8 = "/",
/// -Dkey=value properties, set after the built-in ones.
user_props: []const [2][]const u8 = &.{},
/// Safepoint requests (`Pending` bits).
pending: std.atomic.Value(u32) = .init(0),
/// Signals caught for sun.misc.Signal handlers (bit n = signal n), waiting
/// for the Signal Dispatcher thread. Futex word.
signal_bits: std.atomic.Value(u32) = .init(0),
/// Per signal: the sun.misc.Signal handler kind (0 default, 1 ignore, 2 Java).
signal_kinds: [32]u8 = @splat(0),
signal_thread: ?*Thread = null,
/// -Xprof sampling state.
prof: ?*prof_mod.Profile = null,
/// Wall-clock milliseconds at VM creation (RuntimeMXBean start time).
start_ms: i64 = 0,
verbose_class: bool = false,
/// JNI local and global references (libjvm.so); both are GC roots. A
/// deleted global is `.null` and gets reused.
jni_locals: std.ArrayList(Ref) = .empty,
jni_globals: std.ArrayList(Ref) = .empty,

pub const Roots = struct {
    oom_error: Ref = .null,
    system_group: Ref = .null,
    main_group: Ref = .null,
};

pub const Error = error{ JavaThrow, OutOfMemory, InternalError };

// ------------------------------------------------------------- metadata

pub const Class = struct {
    name: Str,
    id: ClassId,
    super: ClassId,
    flags: AccessFlags,
    state: State = .linked,
    /// The thread running <clinit> while `state` is `.initializing`.
    init_thread: ?*Thread = null,
    kind: enum(u2) { instance, array, primitive },
    /// Array: element kind. Primitive class: its kind.
    elem: Kind = .ref,
    /// Array: component class.
    component: ClassId = .none,
    cp: ConstantPool = .{},
    interfaces: []const ClassId = &.{},
    /// Every interface the class implements, directly or through its
    /// superclasses and superinterfaces (checkcast/instanceof scan it).
    /// Shares the superclass's slice when the class adds none.
    all_interfaces: []const ClassId = &.{},
    fields: []Field = &.{},
    methods: []Method = &.{},
    /// Parallel to `methods` (or empty when no method has any).
    method_cold: []Method.Cold = &.{},
    /// Instance size in words (header included).
    object_words: u32 = 1,
    object_bytes: u32 = 4,
    /// Byte offsets of every reference field, inherited ones included.
    ref_offsets: []const u16 = &.{},
    statics: []u32 = &.{},
    static_refs: []const u16 = &.{},
    vtable: []*Method = &.{},
    mirror: Ref = .null,
    /// Defining loader id (0: boot). Arrays take their element's loader.
    loader: u32 = 0,
    protection_domain: Ref = .null,
    source_file: Str = .empty,
    bootstrap_methods: []const classfile.BootstrapMethod = &.{},
    nesting: ?*const classfile.Nesting = null,
    extra: ?*const classfile.Extra = null,
    /// Unsafe.defineAnonymousClass: the host class.
    host: ClassId = .none,
    /// Call sites of this class's code that the interpreter quickened:
    /// a quick invoke's operand indexes this list (see interp.zig).
    ics: std.ArrayList(InlineCache) = .empty,
    /// Static slots that quickened getstatic/putstatic address.
    quick_statics: std.ArrayList([*]u32) = .empty,
    /// Quickened checkcast/instanceof sites.
    casts: std.ArrayList(CastCache) = .empty,

    pub const State = enum(u8) { linked, initializing, initialized, failed };

    pub fn isInterface(c: *const Class) bool {
        return c.flags.interface;
    }
};

/// A quickened call site: the resolved method and, for virtual and
/// interface calls, the receiver class last seen and its implementation.
pub const InlineCache = struct {
    /// What the constant pool entry resolved to.
    method: *Method,
    /// The method to run when the receiver's class is `class`, or always
    /// when `class` is `.none` (static, special and final targets).
    target: *Method,
    class: ClassId,
    arg_slots: u16,
};

/// A quickened checkcast/instanceof: its class, and the last class of an
/// object that passed (a subclass or implementation of `target`).
pub const CastCache = struct {
    target: ClassId,
    last: ClassId,
};

pub const Field = struct {
    name: Str,
    desc: Str,
    flags: AccessFlags,
    kind: Kind,
    class: ClassId,
    /// Instance: byte offset from the object start. Static: slot index.
    offset: u32,
    constant_value: u16,
    extra: ?*const classfile.Extra = null,
};

pub const NativeFn = *const fn (vm: *Vm, t: *Thread, args: []u32) Error!u64;

pub const Method = struct {
    name: Str,
    desc: Str,
    flags: AccessFlags,
    ret: Kind,
    class: ClassId,
    id: types.MethodId,
    max_stack: u16 = 0,
    max_locals: u16 = 0,
    arg_slots: u16,
    vtable_index: u16 = no_vtable,
    /// Trivial bodies the interpreter runs without a frame (see interp.zig).
    shape: Shape = .unknown,
    /// For `.getter`/`.setter`: the quickened field opcode and byte offset.
    shape_op: u8 = 0,
    shape_off: u16 = 0,
    poly: Poly = .none,
    /// Mutable: the interpreter quickens resolved instructions in place.
    code: []u8 = &.{},
    native: ?NativeFn = null,

    pub const no_vtable = std.math.maxInt(u16);

    pub const Shape = enum(u8) {
        unknown,
        normal,
        empty,
        getter,
        setter,
        /// Returns a constant: int `shape_off` (sign-extended) if
        /// `shape_op` is 0, else null.
        constant,
        /// `return this`.
        this,
        /// Native (or an intrinsic): run through `callNative`.
        native,
        abstract,
    };

    /// Signature-polymorphic MethodHandle methods (see invoke.zig).
    pub const Poly = enum(u8) { none, invoke_basic, link_static, link_special, link_virtual, link_interface, invoke_exact, invoke_generic };

    /// What calls and returns do not read, kept apart (`Vm.cold`) so that
    /// a Method is 56 bytes instead of 104: a call touches fewer cache
    /// lines. Classes hold them in `Class.method_cold`, parallel to
    /// `Class.methods`.
    pub const Cold = struct {
        handlers: []const classfile.Handler = &.{},
        lines: []const classfile.LineEntry = &.{},
        extra: ?*const classfile.Extra = null,
        /// @LambdaForm$Hidden: left out of stack traces and caller lookups.
        hidden: bool = false,

        pub const none: Cold = .{};
    };

    pub fn isStatic(m: *const Method) bool {
        return m.flags.static;
    }
};

/// The rarely used parts of `m` (empty for synthesized methods).
pub fn cold(vm: *const Vm, m: *const Method) *const Method.Cold {
    const c = vm.class(m.class);
    if (c.method_cold.len == 0) return &Method.Cold.none;
    const i = (@intFromPtr(m) -% @intFromPtr(c.methods.ptr)) / @sizeOf(Method);
    return if (i < c.method_cold.len and &c.methods[i] == m) &c.method_cold[i] else &Method.Cold.none;
}

/// The source line of bytecode index `pc` in `m`, or -1.
pub fn lineFor(vm: *const Vm, m: *const Method, pc: u32) i32 {
    var best: i32 = -1;
    var best_pc: u32 = 0;
    for (vm.cold(m).lines) |l| if (l.pc <= pc and l.pc >= best_pc) {
        best = l.line;
        best_pc = l.pc;
    };
    return best;
}

pub const Frame = struct {
    method: *Method,
    pc: u32,
    /// Slot index of local 0.
    locals: u32,
    /// Next free operand stack slot.
    sp: u32,
    /// The object locked by a synchronized method (a GC root), or null.
    lock: Ref = .null,
    /// Interpreted calls: where the caller continues (after its invoke).
    ret: [*]u8 = undefined,
};

pub const Thread = struct {
    /// Locals and operand stacks of all frames, one u32 per slot; long and
    /// double take two slots.
    slots: []u32,
    /// Stack scanning is precise (a moving GC cannot tolerate ambiguous
    /// roots): one byte per slot, 1 where the slot holds a reference (a byte, not a
    /// bit: setting it is a plain store). From `std.heap.page_allocator`,
    /// whose pages come zeroed and are committed only as deep as the stack
    /// is actually used.
    tags: []u8,
    frames: std.ArrayList(Frame) = .empty,
    exception: Ref = .null,
    java_thread: Ref = .null,
    in_overflow: bool = false,
    /// This thread's handles while another thread holds the VM (the
    /// holder's are in `Vm.handles`).
    saved_handles: std.ArrayList(Ref) = .empty,
    /// Futex word: set to 1 to wake the thread from `threads.block`.
    wake: std.atomic.Value(u32) = .init(0),
    interrupted: bool = false,
    park_permit: bool = false,
    daemon: bool = false,
    /// Native stack address below which re-entering the interpreter from
    /// Zig throws StackOverflowError; 0 when the stack's extent is unknown.
    native_limit: usize = 0,

    pub const stack_reserve = 16 * 1024;
    /// Native stack kept free below `native_limit` for building the error.
    pub const native_reserve = 512 * 1024;

    /// Call at the top of the OS thread that runs `t`, whose native stack
    /// is `size` bytes.
    pub fn setNativeStack(t: *Thread, size: usize) void {
        t.native_limit = @frameAddress() -| (size -| native_reserve);
    }

    fn allocTags(n: u32) error{OutOfMemory}![]u8 {
        return std.heap.page_allocator.alloc(u8, n);
    }

    pub fn top(t: *const Thread) u32 {
        return if (t.frames.items.len == 0) 0 else t.frames.items[t.frames.items.len - 1].sp;
    }
};

const Names = struct {
    init: Str,
    clinit: Str,
    object: Str,
    string: Str,
    class: Str,
    throwable: Str,
    cloneable: Str,
    serializable: Str,
    main: Str,
    main_desc: Str,
    void_desc: Str,
    string_ctor_desc: Str,
    value: Str,
    hash: Str,
    char_array_desc: Str,
    run: Str,
    run_desc: Str,
};

/// Classes and field offsets the VM itself needs.
pub const WellKnown = struct {
    object: ClassId = .none,
    string: ClassId = .none,
    class: ClassId = .none,
    char_array: ClassId = .none,
    string_value: u32 = 0,
    string_hash: u32 = 0,
    /// Hidden int field appended to java.lang.Class: the ClassId it mirrors.
    class_vm_id: u32 = 0,
    /// java.lang.Class.classLoader
    class_loader: u32 = 0,
    /// Hidden int field appended to java.lang.ClassLoader: its loader id.
    loader_vm_id: u32 = 0,
    throwable_backtrace: u32 = 0,
    /// Hidden fields appended to java.lang.invoke.MemberName: the method id
    /// or field id + 1 it resolved to (0: none), and the vtable index or
    /// field offset.
    mn_vmtarget: u32 = 0,
    mn_vmindex: u32 = 0,
};

// ------------------------------------------------------------- lifecycle

pub const Options = struct {
    max_heap: usize = 256 << 20,
    initial_heap: usize = 8 << 20,
    /// Young generation size (-Xmn); null: Heap.defaultNursery, 0: not
    /// generational.
    nursery: ?usize = null,
    stack_slots: u32 = 256 * 1024,
};

pub fn create(gpa: Allocator, arena: Allocator, io: Io, opts: Options) !*Vm {
    const vm = try gpa.create(Vm);
    errdefer gpa.destroy(vm);
    var strings: StringPool = try .init(gpa);
    errdefer strings.deinit(gpa);
    const nslots = @max(opts.stack_slots, 4 * Thread.stack_reserve);
    const slots = try gpa.alloc(u32, nslots);
    vm.* = .{
        .gpa = gpa,
        .arena = arena,
        .io = io,
        .strings = strings,
        .class_path = .init(gpa, io),
        .heap = try .init(.{
            .max_bytes = opts.max_heap,
            .initial_bytes = opts.initial_heap,
            .nursery_bytes = opts.nursery orelse Heap.defaultNursery(opts.max_heap),
        }),
        .thread = .{ .slots = slots, .tags = try Thread.allocTags(nslots) },
        .names = undefined,
        .attr_names = undefined,
        .stack_slots = nslots,
    };
    try vm.threads.append(gpa, &vm.thread);
    threads_mod.acquire(vm, &vm.thread);
    inline for (@typeInfo(Names).@"struct".field_names) |fname| {
        const text = comptime switch (@field(std.meta.FieldEnum(Names), fname)) {
            .init => "<init>",
            .clinit => "<clinit>",
            .object => "java/lang/Object",
            .string => "java/lang/String",
            .class => "java/lang/Class",
            .throwable => "java/lang/Throwable",
            .cloneable => "java/lang/Cloneable",
            .serializable => "java/io/Serializable",
            .main => "main",
            .main_desc => "([Ljava/lang/String;)V",
            .void_desc => "()V",
            .string_ctor_desc => "(Ljava/lang/String;)V",
            .value => "value",
            .hash => "hash",
            .char_array_desc => "[C",
            .run => "run",
            .run_desc => "()Ljava/lang/Object;",
        };
        @field(vm.names, fname) = try vm.strings.intern(gpa, text);
    }
    vm.attr_names = try .init(&vm.strings, gpa);
    return vm;
}

pub fn destroy(vm: *Vm) void {
    const gpa = vm.gpa;
    vm.class_path.deinit();
    vm.heap.deinit();
    vm.strings.deinit(gpa);
    for (vm.classes.items) |c| {
        c.ics.deinit(gpa);
        c.quick_statics.deinit(gpa);
        c.casts.deinit(gpa);
    }
    vm.classes.deinit(gpa);
    vm.class_map.deinit(gpa);
    vm.boot_packages.deinit(gpa);
    vm.loaders.deinit(gpa);
    vm.methods.deinit(gpa);
    vm.interned.deinit(gpa);
    vm.intern_map.deinit(gpa);
    vm.handles.deinit(gpa);
    vm.jni_locals.deinit(gpa);
    vm.jni_globals.deinit(gpa);
    vm.dispatch_cache.deinit(gpa);
    vm.lambdas.deinit(gpa);
    vm.poly_methods.deinit(gpa);
    vm.poly_links.deinit(gpa);
    vm.thread.frames.deinit(gpa);
    std.heap.page_allocator.free(vm.thread.tags);
    vm.thread.saved_handles.deinit(gpa);
    gpa.free(vm.thread.slots);
    vm.threads.deinit(gpa);
    vm.monitors.deinit(gpa);
    gpa.destroy(vm);
}

pub inline fn class(vm: *const Vm, id: ClassId) *Class {
    return vm.classes.items[id.raw()];
}

pub fn str(vm: *const Vm, s: Str) [:0]const u8 {
    return vm.strings.get(s);
}

pub fn intern(vm: *Vm, s: []const u8) Allocator.Error!Str {
    return vm.strings.intern(vm.gpa, s);
}

// ------------------------------------------------------------- loading

pub const LoadError = error{ ClassNotFound, ClassFormatError, OutOfMemory, InternalError };

inline fn mapKey(loader: u32, name: Str) u64 {
    return (@as(u64, loader) << 32) | @backingInt(name);
}

/// The class `name` as seen by `loader` (defined or initiated by it).
pub fn findLoaded(vm: *const Vm, loader: u32, name: Str) ?ClassId {
    return vm.class_map.get(mapKey(loader, name));
}

/// Load (but do not initialize) a class by internal name with the boot
/// loader, from the boot class path.
pub fn loadClass(vm: *Vm, name: Str) LoadError!ClassId {
    if (vm.findLoaded(0, name)) |id| return id;
    const text = vm.str(name);
    if (text.len > 0 and text[0] == '[') {
        const component: ClassId = switch (text[1]) {
            'L' => try vm.loadClassByName(text[2 .. text.len - 1]),
            '[' => try vm.loadClassByName(text[1..]),
            else => try vm.primitiveClass(.fromDesc(text[1])),
        };
        return vm.arrayClassFor(name, component);
    }
    const maybe_bytes = vm.class_path.read(text) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.ClassFormatError,
    };
    const bytes = maybe_bytes orelse return error.ClassNotFound;
    defer vm.gpa.free(bytes);
    const cf = classfile.parse(vm.arena, vm.gpa, &vm.strings, &vm.attr_names, bytes) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.ClassFormatError,
    };
    if (vm.verbose_class) std.debug.print("[Loaded {s} from boot]\n", .{text});
    return vm.defineClass(&cf, 0, null) catch |err| switch (err) {
        error.JavaThrow => error.InternalError, // the boot loader runs no Java code
        else => |e| e,
    };
}

pub fn loadClassByName(vm: *Vm, name: []const u8) LoadError!ClassId {
    return vm.loadClass(try vm.intern(name));
}

/// Load `name` through class loader `loader` (an id), as constant pool
/// resolution, Class.forName and superclass loading do: the boot loader
/// directly, any other by calling its `loadClass(String)`. With
/// `no_class_def`, a ClassNotFoundException becomes NoClassDefFoundError
/// (resolution); otherwise it propagates (Class.forName).
pub fn loadClassFrom(vm: *Vm, t: *Thread, loader: u32, name: Str, no_class_def: bool) Error!ClassId {
    if (vm.findLoaded(loader, name)) |id| return id;
    if (loader == 0) return vm.loadOrThrow(t, name);
    const text = vm.str(name);
    if (text.len > 0 and text[0] == '[') {
        const component: ClassId = switch (text[1]) {
            'L' => try vm.loadClassFrom(t, loader, try vm.intern(text[2 .. text.len - 1]), no_class_def),
            '[' => try vm.loadClassFrom(t, loader, try vm.intern(text[1..]), no_class_def),
            else => vm.primitiveClass(.fromDesc(text[1])) catch return error.InternalError,
        };
        const id = vm.arrayClassFor(name, component) catch return error.OutOfMemory;
        try vm.class_map.put(vm.gpa, mapKey(loader, name), id);
        return id;
    }
    const dotted = try vm.gpa.dupe(u8, text);
    defer vm.gpa.free(dotted);
    std.mem.replaceScalar(u8, dotted, '/', '.');
    const jname = try vm.newString(t, dotted);
    const result = vm.callVirtual(t, vm.loaders.items[loader], "loadClass", "(Ljava/lang/String;)Ljava/lang/Class;", &.{
        .{ .ref = vm.loaders.items[loader] }, .{ .ref = jname },
    }) catch |err| {
        if (err == error.JavaThrow and no_class_def and t.exception != .null and
            std.mem.eql(u8, vm.str(vm.class(vm.heap.classOf(t.exception)).name), "java/lang/ClassNotFoundException"))
        {
            t.exception = .null;
            return vm.throwFmt(t, "java/lang/NoClassDefFoundError", "{s}", .{text});
        }
        return err;
    };
    const mirror_ref: Ref = .from(@truncate(result));
    if (mirror_ref == .null) return vm.throwFmt(t, "java/lang/NoClassDefFoundError", "{s}", .{text});
    const id = vm.classFromMirror(mirror_ref);
    if (vm.class(id).name != name) {
        return vm.throwFmt(t, "java/lang/NoClassDefFoundError", "{s} (wrong name: {s})", .{ text, vm.str(vm.class(id).name) });
    }
    // `loader` is now an initiating loader of the class.
    try vm.class_map.put(vm.gpa, mapKey(loader, name), id);
    return id;
}

/// The loader id of a ClassLoader object (null: the boot loader), assigned
/// on first use.
pub fn loaderId(vm: *Vm, loader: Ref) Allocator.Error!u32 {
    if (loader == .null) return 0;
    const id = vm.heap.get(u32, loader, vm.wk.loader_vm_id);
    if (id != 0) return id;
    if (vm.loaders.items.len == 0) try vm.loaders.append(vm.gpa, .null);
    try vm.loaders.append(vm.gpa, loader);
    const new: u32 = @intCast(vm.loaders.items.len - 1);
    vm.heap.set(u32, loader, vm.wk.loader_vm_id, new);
    return new;
}

pub fn loaderRef(vm: *const Vm, id: u32) Ref {
    return if (id == 0) .null else vm.loaders.items[id];
}

pub fn registerClass(vm: *Vm, c: *Class) Allocator.Error!ClassId {
    const id: ClassId = .from(@intCast(vm.classes.items.len));
    std.debug.assert(id.raw() < (1 << 29)); // fits the header's class field
    c.id = id;
    try vm.classes.append(vm.gpa, c);
    try vm.class_map.put(vm.gpa, mapKey(c.loader, c.name), id);
    if (c.loader == 0 and c.kind == .instance) {
        const name = vm.str(c.name);
        if (std.mem.findScalarLast(u8, name, '/')) |slash| {
            try vm.boot_packages.put(vm.gpa, try vm.intern(name[0..slash]), {});
        }
    }
    return id;
}

/// Fills `c.all_interfaces` once its superclass and interfaces are set.
pub fn linkInterfaces(vm: *Vm, c: *Class) Allocator.Error!void {
    const inherited: []const ClassId = if (c.super != .none) vm.class(c.super).all_interfaces else &.{};
    var added: std.ArrayList(ClassId) = .empty;
    defer added.deinit(vm.gpa);
    for (c.interfaces) |i| {
        for ([_][]const ClassId{ &.{i}, vm.class(i).all_interfaces }) |list| for (list) |j| {
            if (std.mem.findScalar(ClassId, inherited, j) == null and std.mem.findScalar(ClassId, added.items, j) == null)
                try added.append(vm.gpa, j);
        };
    }
    c.all_interfaces = if (added.items.len == 0) inherited else try std.mem.concat(vm.arena, ClassId, &.{ inherited, added.items });
}

/// ClassLoader.defineClass: parse `bytes` and define the class in
/// `loader`. Superclasses and interfaces are loaded through `loader`.
pub fn defineClassFrom(vm: *Vm, t: *Thread, loader: u32, bytes: []const u8, expected: ?[]const u8, pd: Ref) Error!ClassId {
    const cf = classfile.parse(vm.arena, vm.gpa, &vm.strings, &vm.attr_names, bytes) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedVersion => return vm.throwFmt(t, "java/lang/UnsupportedClassVersionError", "{s}: Unsupported major.minor version", .{expected orelse "class"}),
        else => return vm.throwFmt(t, "java/lang/ClassFormatError", "{s}", .{expected orelse "class"}),
    };
    const name = cf.cp.className(cf.this_class);
    if (expected) |e| if (!std.mem.eql(u8, e, vm.str(name))) {
        return vm.throwFmt(t, "java/lang/NoClassDefFoundError", "{s} (wrong name: {s})", .{ e, vm.str(name) });
    };
    if (vm.findLoaded(loader, name)) |existing| if (vm.class(existing).loader == loader) {
        return vm.throwFmt(t, "java/lang/LinkageError", "loader (instance of {s}): attempted duplicate class definition for name: \"{s}\"", .{
            vm.str(vm.class(vm.heap.classOf(vm.loaderRef(loader))).name), vm.str(name),
        });
    };
    if (vm.verbose_class) std.debug.print("[Loaded {s} from loader {d}]\n", .{ vm.str(name), loader });
    return vm.defineParsed(t, &cf, loader, pd);
}

const DefineError = LoadError || Error;

/// Define an already parsed (and possibly patched) class in `loader`.
pub fn defineParsed(vm: *Vm, t: *Thread, cf: *const classfile.ClassFile, loader: u32, pd: Ref) Error!ClassId {
    const name = cf.cp.className(cf.this_class);
    // Defining loads superclasses through Java code, which can move `pd`.
    const pd_h = try vm.pushHandle(pd);
    defer vm.popHandles(pd_h);
    const id = vm.defineClass(cf, loader, t) catch |err| switch (err) {
        error.ClassNotFound => return vm.throwFmt(t, "java/lang/NoClassDefFoundError", "{s}", .{vm.str(name)}),
        error.ClassFormatError => return vm.throwFmt(t, "java/lang/ClassFormatError", "{s}", .{vm.str(name)}),
        error.JavaThrow, error.OutOfMemory, error.InternalError => |e| {
            _ = vm.class_map.remove(mapKey(loader, name));
            return e;
        },
    };
    vm.class(id).protection_domain = vm.handle(pd_h);
    return id;
}

fn defineClass(vm: *Vm, cf: *const classfile.ClassFile, loader: u32, t: ?*Thread) DefineError!ClassId {
    const arena = vm.arena;
    const c = try arena.create(Class);
    c.* = .{
        .name = cf.cp.className(cf.this_class),
        .id = undefined,
        .super = .none,
        .flags = cf.flags,
        .kind = .instance,
        .cp = cf.cp,
        .loader = loader,
        .source_file = cf.source_file,
        .bootstrap_methods = cf.bootstrap_methods,
        .nesting = cf.nesting,
        .extra = cf.extra,
    };
    const id = try vm.registerClass(c);

    var super: ?*Class = null;
    if (cf.super_class != 0) {
        c.super = try vm.loadSuper(t, loader, cf.cp.className(cf.super_class));
        super = vm.class(c.super);
        if (super.?.isInterface() or super.?.flags.final) return error.ClassFormatError;
    }
    const ifaces = try arena.alloc(ClassId, cf.interfaces.len);
    for (ifaces, cf.interfaces) |*dst, idx| dst.* = try vm.loadSuper(t, loader, cf.cp.className(idx));
    c.interfaces = ifaces;
    try vm.linkInterfaces(c);

    try vm.layoutFields(c, super, cf.fields);
    try vm.createMethods(c, cf.methods);
    try vm.buildVtable(c, super);

    if (loader == 0) {
        if (c.name == vm.names.object) vm.wk.object = id;
        if (c.name == vm.names.string) {
            vm.wk.string = id;
            vm.wk.string_value = vm.findField(id, vm.names.value, vm.names.char_array_desc).?.offset;
            vm.wk.string_hash = vm.findField(id, vm.names.hash, try vm.intern("I")).?.offset;
        }
        if (c.name == vm.names.throwable) {
            vm.wk.throwable_backtrace = vm.findField(id, try vm.intern("backtrace"), try vm.intern("Ljava/lang/Object;")).?.offset;
        }
    }
    return id;
}

fn loadSuper(vm: *Vm, t: ?*Thread, loader: u32, name: Str) DefineError!ClassId {
    if (loader == 0) return vm.loadClass(name);
    return vm.loadClassFrom(t.?, loader, name, true);
}

fn layoutFields(vm: *Vm, c: *Class, super: ?*Class, infos: []const classfile.FieldInfo) !void {
    const arena = vm.arena;
    const fields = try arena.alloc(Field, infos.len);
    var offset: u32 = if (super) |s| s.object_bytes else 4;
    var nstatic_slots: u32 = 0;
    var nrefs: usize = if (super) |s| s.ref_offsets.len else 0;
    var nstatic_refs: usize = 0;
    for (fields, infos) |*f, info| {
        f.* = .{
            .name = info.name,
            .desc = info.desc,
            .flags = info.flags,
            .kind = .fromDesc(vm.str(info.desc)[0]),
            .class = c.id,
            .offset = 0,
            .constant_value = info.constant_value,
            .extra = info.extra,
        };
        if (f.flags.static) {
            f.offset = nstatic_slots;
            nstatic_slots += f.kind.slots();
            if (f.kind == .ref) nstatic_refs += 1;
        } else if (f.kind == .ref) nrefs += 1;
    }
    // Pack instance fields largest-first so that nothing but the tail of
    // each class needs padding. Longs/doubles only need 4-byte alignment:
    // the heap is word-addressed and loads are unaligned-safe.
    for ([_]u4{ 8, 4, 2, 1 }) |size| {
        for (fields) |*f| {
            if (f.flags.static or f.kind.bytes() != size) continue;
            offset = std.mem.alignForward(u32, offset, @min(size, 4));
            f.offset = offset;
            offset += size;
        }
    }
    if (c.loader == 0 and c.name == vm.names.class) {
        // Hidden field: the ClassId this mirror stands for.
        offset = std.mem.alignForward(u32, offset, 4);
        vm.wk.class_vm_id = offset;
        offset += 4;
        const loader_name = try vm.intern("classLoader");
        for (fields) |f| if (f.name == loader_name) {
            vm.wk.class_loader = f.offset;
        };
    }
    if (c.loader == 0 and std.mem.eql(u8, vm.str(c.name), "java/lang/invoke/MemberName")) {
        offset = std.mem.alignForward(u32, offset, 4);
        vm.wk.mn_vmtarget = offset;
        vm.wk.mn_vmindex = offset + 4;
        offset += 8;
    }
    if (c.loader == 0 and std.mem.eql(u8, vm.str(c.name), "java/lang/ClassLoader")) {
        // Hidden field: the loader id.
        offset = std.mem.alignForward(u32, offset, 4);
        vm.wk.loader_vm_id = offset;
        offset += 4;
    }
    c.object_bytes = offset;
    c.object_words = (offset + 3) / 4;

    const refs = try arena.alloc(u16, nrefs);
    var i: usize = 0;
    if (super) |s| {
        @memcpy(refs[0..s.ref_offsets.len], s.ref_offsets);
        i = s.ref_offsets.len;
    }
    const static_refs = try arena.alloc(u16, nstatic_refs);
    var si: usize = 0;
    for (fields) |f| {
        if (f.kind != .ref) continue;
        if (f.flags.static) {
            static_refs[si] = @intCast(f.offset);
            si += 1;
        } else {
            refs[i] = @intCast(f.offset);
            i += 1;
        }
    }
    c.ref_offsets = refs;
    c.static_refs = static_refs;
    c.fields = fields;
    c.statics = try arena.alloc(u32, nstatic_slots);
    @memset(c.statics, 0);
    // Primitive ConstantValue statics are set during preparation;
    // String constants need the heap and are set at initialization.
    for (fields) |f| {
        if (!f.flags.static or f.constant_value == 0) continue;
        const cv = f.constant_value;
        switch (f.kind) {
            .long, .double => {
                const v = c.cp.long(cv);
                c.statics[f.offset] = @truncate(v);
                c.statics[f.offset + 1] = @truncate(v >> 32);
            },
            .ref => {},
            else => c.statics[f.offset] = c.cp.data(cv),
        }
    }
}

fn createMethods(vm: *Vm, c: *Class, infos: []const classfile.MethodInfo) !void {
    const methods = try vm.arena.alloc(Method, infos.len);
    const any_cold = for (infos) |info| {
        if (info.code != null or info.extra != null) break true;
    } else false;
    const colds: []Method.Cold = if (any_cold) try vm.arena.alloc(Method.Cold, infos.len) else &.{};
    const has_natives = natives.classHasNatives(vm.str(c.name));
    var hidden_annotation: ?Str = null;
    var hidden_looked_up = false;
    for (methods, infos, 0..) |*m, info, mi| {
        if (any_cold) colds[mi] = .{ .extra = info.extra };
        const desc = vm.str(info.desc);
        const sig = parseSignature(desc);
        m.* = .{
            .name = info.name,
            .desc = info.desc,
            .flags = info.flags,
            .ret = sig.ret,
            .class = c.id,
            .id = @fromBackingInt(@intCast(@as(u32, @intCast(vm.methods.items.len)))),
            .arg_slots = sig.arg_slots + @intFromBool(!info.flags.static),
        };
        if (info.code) |code| {
            m.max_stack = code.max_stack;
            m.max_locals = code.max_locals;
            m.code = code.bytecode;
            colds[mi].handlers = code.handlers;
            colds[mi].lines = code.lines;
        }
        if (info.extra) |extra| if (extra.annotations.len > 0) {
            if (!hidden_looked_up) {
                hidden_annotation = vm.strings.find("Ljava/lang/invoke/LambdaForm$Hidden;");
                hidden_looked_up = true;
            }
            if (hidden_annotation) |hidden|
                colds[mi].hidden = invoke.hasAnnotation(&c.cp, extra.annotations, hidden);
        };
        if (has_natives) m.native = natives.lookup(vm.str(c.name), vm.str(m.name), desc);
        if (m.native == null and info.flags.native) {
            const n = vm.str(m.name);
            if (std.mem.eql(u8, n, "registerNatives") or std.mem.eql(u8, n, "initIDs"))
                m.native = natives.noop;
        }
        try vm.methods.append(vm.gpa, m);
    }
    c.methods = methods;
    c.method_cold = colds;
}

pub const Signature = struct { arg_slots: u16, ret: Kind };

pub fn parseSignature(desc: []const u8) Signature {
    var i: usize = 1;
    var slots: u16 = 0;
    while (desc[i] != ')') {
        const k: Kind = .fromDesc(desc[i]);
        slots += k.slots();
        i = skipType(desc, i);
    }
    return .{ .arg_slots = slots, .ret = .fromDesc(desc[i + 1]) };
}

/// Index just past the field descriptor starting at `i`.
pub fn skipType(desc: []const u8, start: usize) usize {
    var i = start;
    while (desc[i] == '[') i += 1;
    if (desc[i] == 'L') {
        while (desc[i] != ';') i += 1;
    }
    return i + 1;
}

fn isVirtualCandidate(vm: *const Vm, m: *const Method) bool {
    return !m.flags.static and !m.flags.private and m.name != vm.names.init and m.name != vm.names.clinit;
}

fn buildVtable(vm: *Vm, c: *Class, super: ?*Class) !void {
    var vt: std.ArrayList(*Method) = .empty;
    defer vt.deinit(vm.gpa);
    if (super) |s| try vt.appendSlice(vm.gpa, s.vtable);
    if (!c.flags.interface) {
        for (c.methods) |*m| {
            if (!vm.isVirtualCandidate(m)) continue;
            const idx: usize = for (vt.items, 0..) |old, i| {
                if (old.name == m.name and old.desc == m.desc) break i;
            } else blk: {
                try vt.append(vm.gpa, m);
                break :blk vt.items.len - 1;
            };
            vt.items[idx] = m;
            m.vtable_index = @intCast(idx);
        }
    }
    c.vtable = try vm.arena.dupe(*Method, vt.items);
}

/// The array class `name` whose component class is `component`; it
/// belongs to the component's defining loader.
fn arrayClassFor(vm: *Vm, name: Str, component: ClassId) LoadError!ClassId {
    const loader = vm.class(component).loader;
    if (vm.findLoaded(loader, name)) |id| return id;
    const text = vm.str(name);
    const object = try vm.loadClass(vm.names.object);
    const c = try vm.arena.create(Class);
    const ifaces = try vm.arena.alloc(ClassId, 2);
    ifaces[0] = try vm.loadClass(vm.names.cloneable);
    ifaces[1] = try vm.loadClass(vm.names.serializable);
    c.* = .{
        .name = name,
        .id = undefined,
        .super = object,
        .flags = .{ .public = true, .final = true, .abstract = true },
        .state = .initialized,
        .kind = .array,
        .elem = .fromDesc(text[1]),
        .component = component,
        .interfaces = ifaces,
        .loader = loader,
        .vtable = vm.class(object).vtable,
    };
    try vm.linkInterfaces(c);
    const id = try vm.registerClass(c);
    if (std.mem.eql(u8, text, "[C")) vm.wk.char_array = id;
    return id;
}

pub fn primitiveClass(vm: *Vm, kind: Kind) LoadError!ClassId {
    const name = try vm.intern(kind.primitiveName());
    if (vm.findLoaded(0, name)) |id| return id;
    const c = try vm.arena.create(Class);
    c.* = .{
        .name = name,
        .id = undefined,
        .super = .none,
        .flags = .{ .public = true, .final = true, .abstract = true },
        .state = .initialized,
        .kind = .primitive,
        .elem = kind,
    };
    return vm.registerClass(c);
}

pub fn arrayClassOf(vm: *Vm, component: ClassId) LoadError!ClassId {
    const cc = vm.class(component);
    const cname = vm.str(cc.name);
    var buf: std.ArrayList(u8) = .empty;
    defer buf.deinit(vm.gpa);
    try buf.append(vm.gpa, '[');
    switch (cc.kind) {
        .array => try buf.appendSlice(vm.gpa, cname),
        .primitive => try buf.append(vm.gpa, cc.elem.descChar()),
        .instance => {
            try buf.append(vm.gpa, 'L');
            try buf.appendSlice(vm.gpa, cname);
            try buf.append(vm.gpa, ';');
        },
    }
    return vm.arrayClassFor(try vm.intern(buf.items), component);
}

// ------------------------------------------------------------- lookup

pub fn findField(vm: *const Vm, cid: ClassId, name: Str, desc: Str) ?*Field {
    var id = cid;
    while (id != .none) {
        const c = vm.class(id);
        for (c.fields) |*f| if (f.name == name and f.desc == desc) return f;
        for (c.interfaces) |iface| if (vm.findField(iface, name, desc)) |f| return f;
        id = c.super;
    }
    return null;
}

pub fn findDeclaredMethod(vm: *const Vm, cid: ClassId, name: Str, desc: Str) ?*Method {
    for (vm.class(cid).methods) |*m| if (m.name == name and m.desc == desc) return m;
    return null;
}

/// JVMS §5.4.3.3/5.4.3.4 method resolution (simplified).
pub fn findMethod(vm: *const Vm, cid: ClassId, name: Str, desc: Str) ?*Method {
    var id = cid;
    while (id != .none) {
        if (vm.findDeclaredMethod(id, name, desc)) |m| return m;
        id = vm.class(id).super;
    }
    return vm.findInterfaceMethod(cid, name, desc, false);
}

fn findInterfaceMethod(vm: *const Vm, cid: ClassId, name: Str, desc: Str, concrete_only: bool) ?*Method {
    var id = cid;
    var fallback: ?*Method = null;
    while (id != .none) {
        const c = vm.class(id);
        for (c.interfaces) |iface| {
            if (vm.findDeclaredMethod(iface, name, desc)) |m| {
                if (!m.flags.abstract and !m.flags.static) return m;
                if (!concrete_only and fallback == null) fallback = m;
            }
            if (vm.findInterfaceMethod(iface, name, desc, concrete_only)) |m| {
                if (!m.flags.abstract) return m;
                if (fallback == null) fallback = m;
            }
        }
        id = c.super;
    }
    return fallback;
}

/// Select the implementation of `m` for a receiver of class `recv`.
pub inline fn selectVirtual(vm: *Vm, recv: ClassId, m: *Method) Error!*Method {
    // Only methods of classes get a vtable index (buildVtable skips
    // interfaces), so an index means plain virtual dispatch.
    if (m.vtable_index != Method.no_vtable) {
        const vt = vm.class(recv).vtable;
        if (m.vtable_index < vt.len) return vt[m.vtable_index];
    }
    return vm.selectSlow(recv, m);
}

inline fn dispatchKey(recv: ClassId, m: *const Method) u64 {
    return (@as(u64, recv.raw()) << 32) | @backingInt(m.id);
}

inline fn dispatchSlot(vm: *const Vm, recv: ClassId, m: *const Method) usize {
    return @intCast((recv.raw() *% 0x9E37 +% @backingInt(m.id)) & (vm.dispatch_l1.len - 1));
}

const DispatchEntry = struct { key: u64 = 0, m: ?*Method = null };

fn selectSlow(vm: *Vm, recv: ClassId, m: *Method) Error!*Method {
    const key = dispatchKey(recv, m);
    const l1 = &vm.dispatch_l1[dispatchSlot(vm, recv, m)];
    if (l1.key == key) if (l1.m) |hit| return hit;
    if (vm.dispatch_cache.get(key)) |hit| {
        l1.* = .{ .key = key, .m = hit };
        return hit;
    }
    var id = recv;
    const found: ?*Method = while (id != .none) {
        if (vm.findDeclaredMethod(id, m.name, m.desc)) |cand| {
            if (!cand.flags.static and !cand.flags.abstract) break cand;
        }
        id = vm.class(id).super;
    } else vm.findInterfaceMethod(recv, m.name, m.desc, true);
    const sel = found orelse m;
    try vm.dispatch_cache.put(vm.gpa, key, sel);
    l1.* = .{ .key = key, .m = sel };
    return sel;
}

pub fn isSubclassOf(vm: *const Vm, sub: ClassId, sup: ClassId) bool {
    var id = sub;
    while (id != .none) {
        if (id == sup) return true;
        id = vm.class(id).super;
    }
    return false;
}

pub fn implements(vm: *const Vm, cid: ClassId, iface: ClassId) bool {
    return std.mem.findScalar(ClassId, vm.class(cid).all_interfaces, iface) != null;
}

/// Is a value of class `s` assignable to type `t`? (checkcast/instanceof)
pub fn isAssignable(vm: *const Vm, s: ClassId, t: ClassId) bool {
    if (s == t) return true;
    const sc = vm.class(s);
    const tc = vm.class(t);
    if (sc.kind == .primitive or tc.kind == .primitive) return false;
    if (tc.isInterface()) return vm.implements(s, t);
    if (sc.kind == .array) {
        if (tc.kind != .array) return t == vm.wk.object;
        const se = vm.class(sc.component);
        const te = vm.class(tc.component);
        if (se.kind == .primitive or te.kind == .primitive) return sc.component == tc.component;
        return vm.isAssignable(sc.component, tc.component);
    }
    if (tc.kind == .array) return false;
    return vm.isSubclassOf(s, t);
}

// ------------------------------------------------------------- resolution

pub fn resolveClass(vm: *Vm, t: *Thread, c: *Class, idx: u16) Error!ClassId {
    if (c.cp.tag(idx) == .class_resolved) return .from(c.cp.data(idx));
    const id = try vm.loadClassFrom(t, c.loader, c.cp.className(idx), true);
    c.cp.set(idx, .class_resolved, id.raw());
    return id;
}

pub inline fn resolveField(vm: *Vm, t: *Thread, c: *Class, idx: u16) Error!*Field {
    if (c.cp.tag(idx) == .fieldref_resolved) return vm.fieldById(c.cp.data(idx));
    return vm.resolveFieldSlow(t, c, idx);
}

fn resolveFieldSlow(vm: *Vm, t: *Thread, c: *Class, idx: u16) Error!*Field {
    const mr = c.cp.memberRef(idx);
    const owner = try vm.resolveClass(t, c, mr.class_index);
    const f = vm.findField(owner, mr.name, mr.desc) orelse
        return vm.throwFmt(t, "java/lang/NoSuchFieldError", "{s}.{s}", .{ vm.str(vm.class(owner).name), vm.str(mr.name) });
    c.cp.set(idx, .fieldref_resolved, try vm.fieldId(f));
    return f;
}

pub inline fn resolveMethod(vm: *Vm, t: *Thread, c: *Class, idx: u16) Error!*Method {
    switch (c.cp.tag(idx)) {
        .methodref_resolved, .interface_methodref_resolved => return vm.methods.items[c.cp.data(idx)],
        else => return vm.resolveMethodSlow(t, c, idx),
    }
}

fn resolveMethodSlow(vm: *Vm, t: *Thread, c: *Class, idx: u16) Error!*Method {
    const is_iface = c.cp.tag(idx) == .interface_methodref;
    const mr = c.cp.memberRef(idx);
    const owner = try vm.resolveClass(t, c, mr.class_index);
    const found = vm.findMethod(owner, mr.name, mr.desc);
    // Signature-polymorphic methods (native varargs in MethodHandle) take
    // any descriptor, their declared one included.
    const m = if (found != null and !(found.?.flags.native and found.?.flags.transient_or_varargs)) found.? else try invoke.polyMethod(vm, t, c, owner, mr.name, mr.desc) orelse found orelse
        return vm.throwFmt(t, "java/lang/NoSuchMethodError", "{s}.{s}{s}", .{ vm.str(vm.class(owner).name), vm.str(mr.name), vm.str(mr.desc) });
    c.cp.set(idx, if (is_iface) .interface_methodref_resolved else .methodref_resolved, @backingInt(m.id));
    return m;
}

pub fn resolveString(vm: *Vm, c: *Class, idx: u16) Error!Ref {
    if (c.cp.tag(idx) == .string_resolved) return vm.interned.items[c.cp.data(idx)];
    const slot = try vm.internSlot(@fromBackingInt(@intCast(c.cp.data(idx))));
    c.cp.set(idx, .string_resolved, slot);
    return vm.interned.items[slot];
}

/// The symbolic parts of a field/method reference at `idx`, also after
/// resolution replaced the entry's payload (the owner is then the class
/// that declares the member).
pub const MemberInfo = struct { owner_name: Str, name: Str, desc: Str };

pub fn memberInfo(vm: *Vm, c: *Class, idx: u16) Error!MemberInfo {
    switch (c.cp.tag(idx)) {
        .fieldref, .methodref, .interface_methodref => {
            const mr = c.cp.memberRef(idx);
            const ci = mr.class_index;
            const owner_name = if (c.cp.tag(ci) == .class_resolved) vm.class(.from(c.cp.data(ci))).name else c.cp.className(ci);
            return .{ .owner_name = owner_name, .name = mr.name, .desc = mr.desc };
        },
        .methodref_resolved, .interface_methodref_resolved => {
            const m = vm.methods.items[c.cp.data(idx)];
            return .{ .owner_name = vm.class(m.class).name, .name = m.name, .desc = m.desc };
        },
        .fieldref_resolved => {
            const f = vm.fieldById(c.cp.data(idx));
            return .{ .owner_name = vm.class(f.class).name, .name = f.name, .desc = f.desc };
        },
        else => return error.InternalError,
    }
}

/// Keep `r` alive for the VM's lifetime; returns its slot in `interned`.
pub fn pin(vm: *Vm, r: Ref) Error!u32 {
    const slot: u32 = @intCast(vm.interned.items.len);
    try vm.interned.append(vm.gpa, r);
    return slot;
}

/// Fields are addressed by a compressed id: (class id << 12 | index in
/// class) fits u32 for 2^20 classes with 4096 fields each.
pub fn fieldId(vm: *Vm, f: *Field) Error!u32 {
    const c = vm.class(f.class);
    const index = (@intFromPtr(f) - @intFromPtr(c.fields.ptr)) / @sizeOf(Field);
    if (index >= 1 << 12 or f.class.raw() >= 1 << 20) return error.InternalError;
    return (f.class.raw() << 12) | @as(u32, @intCast(index));
}

pub fn fieldById(vm: *Vm, id: u32) *Field {
    return &vm.class(.from(id >> 12)).fields[id & 0xfff];
}

pub fn loadOrThrow(vm: *Vm, t: *Thread, name: Str) Error!ClassId {
    return vm.loadClass(name) catch |err| switch (err) {
        error.OutOfMemory => error.OutOfMemory,
        error.InternalError => error.InternalError,
        error.ClassNotFound => vm.throwFmt(t, "java/lang/NoClassDefFoundError", "{s}", .{vm.str(name)}),
        error.ClassFormatError => vm.throwFmt(t, "java/lang/ClassFormatError", "{s}", .{vm.str(name)}),
    };
}

// ------------------------------------------------------------- init

pub inline fn initClass(vm: *Vm, t: *Thread, id: ClassId) Error!void {
    if (vm.class(id).state != .initialized) return vm.initClassSlow(t, id);
}

fn initClassSlow(vm: *Vm, t: *Thread, id: ClassId) Error!void {
    const c = vm.class(id);
    while (c.state == .initializing and c.init_thread != t) {
        // Another thread runs <clinit>: wait for it (JVMS 5.5 step 2).
        t.wake.store(0, .monotonic);
        threads_mod.block(vm, t, std.Io.Timestamp.now(vm.io, .awake).toNanoseconds() + std.time.ns_per_ms);
    }
    switch (c.state) {
        .initialized, .initializing => return,
        .failed => return vm.throwFmt(t, "java/lang/NoClassDefFoundError", "Could not initialize class {s}", .{vm.str(c.name)}),
        .linked => {},
    }
    c.state = .initializing;
    c.init_thread = t;
    defer c.init_thread = null;
    errdefer c.state = .failed;
    if (c.super != .none) try vm.initClass(t, c.super);
    for (c.fields) |f| {
        if (f.flags.static and f.constant_value != 0 and f.kind == .ref) {
            c.statics[f.offset] = (try vm.resolveString(c, f.constant_value)).raw();
        }
    }
    if (vm.findDeclaredMethod(id, vm.names.clinit, vm.names.void_desc)) |m| {
        _ = try vm.call(t, m, &.{});
    }
    c.state = .initialized;
}

// ------------------------------------------------------------- objects

pub fn objectWords(vm: *const Vm, r: Ref, hd: Header) u32 {
    const c = vm.classes.items[hd.class];
    const base = if (c.kind == .array) blk: {
        const len: u64 = vm.heap.arrayLength(r);
        break :blk 2 + @as(u32, @intCast((len * c.elem.bytes() + 3) / 4));
    } else c.object_words;
    return base + @intFromBool(hd.hash == .moved);
}

fn outOfMemory(vm: *Vm, t: *Thread) Error {
    t.exception = vm.roots.oom_error;
    if (t.exception == .null) return error.OutOfMemory;
    return error.JavaThrow;
}

pub fn newObject(vm: *Vm, t: *Thread, cid: ClassId) Error!Ref {
    const c = vm.class(cid);
    const r = vm.heap.alloc(c.object_words) orelse return vm.outOfMemory(t);
    vm.heap.header(r).* = .{ .class = @intCast(cid.raw()) };
    return r;
}

pub fn newArray(vm: *Vm, t: *Thread, array_class: ClassId, len: i32) Error!Ref {
    if (len < 0) return vm.throwFmt(t, "java/lang/NegativeArraySizeException", "{d}", .{len});
    const c = vm.class(array_class);
    const data_words = (@as(u64, @intCast(len)) * c.elem.bytes() + 3) / 4;
    if (data_words + 2 > std.math.maxInt(u32)) return vm.outOfMemory(t);
    const r = vm.heap.alloc(@intCast(2 + data_words)) orelse return vm.outOfMemory(t);
    vm.heap.header(r).* = .{ .class = @intCast(array_class.raw()) };
    vm.heap.memory[r.raw() + 1] = @intCast(len);
    return r;
}

pub fn newPrimitiveArray(vm: *Vm, t: *Thread, kind: Kind, len: i32) Error!Ref {
    const name: []const u8 = switch (kind) {
        .boolean => "[Z",
        .byte => "[B",
        .char => "[C",
        .short => "[S",
        .int => "[I",
        .float => "[F",
        .long => "[J",
        .double => "[D",
        else => unreachable,
    };
    const ac = vm.loadClassByName(name) catch return error.InternalError;
    return vm.newArray(t, ac, len);
}

pub fn cloneObject(vm: *Vm, t: *Thread, src: Ref) Error!Ref {
    var hd = vm.heap.header(src).*;
    const words = vm.objectWords(src, hd) - @intFromBool(hd.hash == .moved);
    const r = vm.heap.alloc(words) orelse return vm.outOfMemory(t);
    @memcpy(vm.heap.memory[r.raw()..][0..words], vm.heap.memory[src.raw()..][0..words]);
    hd.hash = .none;
    hd.mark = false;
    vm.heap.header(r).* = hd;
    return r;
}

/// The java.lang.Class object for `id`, created lazily.
pub fn mirror(vm: *Vm, t: *Thread, id: ClassId) Error!Ref {
    const c = vm.class(id);
    if (c.mirror != .null) return c.mirror;
    const cls = try vm.loadOrThrow(t, vm.names.class);
    const r = try vm.newObject(t, cls);
    vm.heap.set(u32, r, vm.wk.class_vm_id, id.raw());
    vm.heap.setRef(r, vm.wk.class_loader, vm.loaderRef(c.loader));
    c.mirror = r;
    return r;
}

pub fn classFromMirror(vm: *const Vm, r: Ref) ClassId {
    return .from(vm.heap.get(u32, r, vm.wk.class_vm_id));
}

// ------------------------------------------------------------- strings

pub fn newStringUtf16(vm: *Vm, t: *Thread, units: []const u16) Error!Ref {
    if (vm.wk.string == .none) _ = try vm.loadOrThrow(t, vm.names.string);
    if (vm.wk.char_array == .none) _ = vm.loadClassByName("[C") catch return error.InternalError;
    const arr = try vm.newArray(t, vm.wk.char_array, @intCast(units.len));
    @memcpy(vm.heap.arrayData(u16, arr), units);
    const s = try vm.newObject(t, vm.wk.string);
    vm.heap.setRef(s, vm.wk.string_value, arr);
    return s;
}

/// From (modified or standard) UTF-8.
pub fn newString(vm: *Vm, t: *Thread, utf8: []const u8) Error!Ref {
    var buf: std.ArrayList(u16) = .empty;
    defer buf.deinit(vm.gpa);
    try buf.ensureTotalCapacity(vm.gpa, utf8.len);
    var i: usize = 0;
    while (i < utf8.len) {
        const b0 = utf8[i];
        if (b0 < 0x80) {
            buf.appendAssumeCapacity(b0);
            i += 1;
        } else if (b0 & 0xE0 == 0xC0 and i + 1 < utf8.len) {
            buf.appendAssumeCapacity((@as(u16, b0 & 0x1F) << 6) | (utf8[i + 1] & 0x3F));
            i += 2;
        } else if (b0 & 0xF0 == 0xE0 and i + 2 < utf8.len) {
            buf.appendAssumeCapacity((@as(u16, b0 & 0x0F) << 12) | (@as(u16, utf8[i + 1] & 0x3F) << 6) | (utf8[i + 2] & 0x3F));
            i += 3;
        } else if (b0 & 0xF8 == 0xF0 and i + 3 < utf8.len) {
            // Standard 4-byte UTF-8 (from the OS) -> surrogate pair.
            const cp: u21 = (@as(u21, b0 & 0x07) << 18) | (@as(u21, utf8[i + 1] & 0x3F) << 12) |
                (@as(u21, utf8[i + 2] & 0x3F) << 6) | (utf8[i + 3] & 0x3F);
            const v = cp - 0x10000;
            buf.appendAssumeCapacity(@intCast(0xD800 + (v >> 10)));
            try buf.append(vm.gpa, @intCast(0xDC00 + (v & 0x3FF)));
            i += 4;
        } else {
            buf.appendAssumeCapacity(0xFFFD);
            i += 1;
        }
    }
    return vm.newStringUtf16(t, buf.items);
}

pub fn stringChars(vm: *const Vm, s: Ref) []align(1) u16 {
    const arr = vm.heap.getRef(s, vm.wk.string_value);
    if (arr == .null) return &.{};
    return vm.heap.arrayData(u16, arr);
}

/// Encode a Java string. `modified` selects JVM modified UTF-8 (used for
/// interning so runtime strings match class-file constants); otherwise
/// standard UTF-8 with surrogate pairs combined.
pub fn stringToUtf8(vm: *const Vm, gpa: Allocator, s: Ref, modified: bool) Allocator.Error![]u8 {
    const chars = vm.stringChars(s);
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(gpa);
    try out.ensureTotalCapacity(gpa, chars.len);
    var i: usize = 0;
    while (i < chars.len) : (i += 1) {
        const c = chars[i];
        if (c != 0 and c < 0x80) {
            try out.append(gpa, @intCast(c));
        } else if (c < 0x800 and (c != 0 or modified)) {
            try out.appendSlice(gpa, &.{ @intCast(0xC0 | (c >> 6)), @intCast(0x80 | (c & 0x3F)) });
        } else if (c == 0) {
            try out.append(gpa, 0);
        } else if (!modified and c >= 0xD800 and c < 0xDC00 and i + 1 < chars.len and chars[i + 1] >= 0xDC00 and chars[i + 1] < 0xE000) {
            const cp: u21 = 0x10000 + ((@as(u21, c) - 0xD800) << 10) + (chars[i + 1] - 0xDC00);
            var b: [4]u8 = undefined;
            const n = std.unicode.utf8Encode(cp, &b) catch unreachable;
            try out.appendSlice(gpa, b[0..n]);
            i += 1;
        } else {
            try out.appendSlice(gpa, &.{ @intCast(0xE0 | (c >> 12)), @intCast(0x80 | ((c >> 6) & 0x3F)), @intCast(0x80 | (c & 0x3F)) });
        }
    }
    return out.toOwnedSlice(gpa);
}

fn internSlot(vm: *Vm, s: Str) Error!u32 {
    const gop = try vm.intern_map.getOrPut(vm.gpa, s);
    if (gop.found_existing) return gop.value_ptr.*;
    errdefer _ = vm.intern_map.remove(s);
    const r = try vm.newString(vm.cur, vm.str(s));
    const slot: u32 = @intCast(vm.interned.items.len);
    try vm.interned.append(vm.gpa, r);
    gop.value_ptr.* = slot;
    return slot;
}

/// String.intern()
pub fn internString(vm: *Vm, s: Ref) Error!Ref {
    const bytes = try vm.stringToUtf8(vm.gpa, s, true);
    defer vm.gpa.free(bytes);
    const key = try vm.intern(bytes);
    if (vm.intern_map.get(key)) |slot| return vm.interned.items[slot];
    const slot: u32 = @intCast(vm.interned.items.len);
    try vm.interned.append(vm.gpa, s);
    try vm.intern_map.put(vm.gpa, key, slot);
    return s;
}

pub fn internedString(vm: *Vm, text: []const u8) Error!Ref {
    return vm.interned.items[try vm.internSlot(try vm.intern(text))];
}

// ------------------------------------------------------------- exceptions

/// Create and throw `class_name(msg)`. Always returns error.JavaThrow (or a
/// fatal error), meant to be used as `return vm.throw(...)`.
pub fn throw(vm: *Vm, t: *Thread, class_name: []const u8, msg: ?[]const u8) Error {
    const cid = vm.loadClassByName(class_name) catch return error.InternalError;
    vm.initClass(t, cid) catch |e| return e;
    const obj = vm.newObject(t, cid) catch |e| return e;
    const h = vm.pushHandle(obj) catch |e| return e;
    defer vm.popHandles(h);
    const msg_ref: Ref = if (msg) |m| (vm.newString(t, m) catch |e| return e) else .null;
    const ctor = vm.findMethod(cid, vm.names.init, vm.names.string_ctor_desc) orelse return error.InternalError;
    _ = vm.call(t, ctor, &.{ .{ .ref = vm.handle(h) }, .{ .ref = msg_ref } }) catch |e| return e;
    t.exception = vm.handle(h);
    return error.JavaThrow;
}

pub fn throwFmt(vm: *Vm, t: *Thread, class_name: []const u8, comptime fmt: []const u8, args: anytype) Error {
    var buf: [512]u8 = undefined;
    const msg = std.fmt.bufPrint(&buf, fmt, args) catch buf[0..];
    return vm.throw(t, class_name, msg);
}

pub fn throwNpe(vm: *Vm, t: *Thread) Error {
    return vm.throw(t, "java/lang/NullPointerException", null);
}

// ------------------------------------------------------------- handles

/// Keep `r` alive and up to date across calls that may run Java code (and
/// therefore the GC). Returns the handle index; read it back with `handle`.
pub fn pushHandle(vm: *Vm, r: Ref) Allocator.Error!u32 {
    try vm.handles.append(vm.gpa, r);
    return @intCast(vm.handles.items.len - 1);
}
pub fn handle(vm: *const Vm, h: u32) Ref {
    return vm.handles.items[h];
}
pub fn popHandles(vm: *Vm, h: u32) void {
    vm.handles.shrinkRetainingCapacity(h);
}

/// Requests for threads to stop at their next safepoint (backward branch,
/// call or allocation). Bits of `Pending`; set from any thread or a signal
/// handler.
pub const Pending = struct {
    pub const yield: u32 = 2;
    pub const sample: u32 = 4;
};

pub inline fn safepointPending(vm: *const Vm) bool {
    return vm.heap.gc_requested or vm.pending.load(.monotonic) != 0;
}

/// The check on backward branches. A GC request is left to the next call
/// or allocation: it comes from this thread's own allocation and the heap
/// is not full yet (a full heap collects at the allocation itself).
pub inline fn branchPending(vm: *const Vm) bool {
    return vm.pending.load(.monotonic) != 0;
}

/// Serve pending requests. The caller has synced its frame.
pub fn safepoint(vm: *Vm, t: *Thread) Error!void {
    if (vm.heap.gc_requested) try vm.collectGarbage();
    const p = vm.pending.swap(0, .acq_rel);
    if (p & Pending.sample != 0) prof_mod.sample(vm, t);
    if (p & Pending.yield != 0) threads_mod.yieldVm(vm, t);
}

/// A new, unattached thread (see `threads.start0`).
pub fn newThread(vm: *Vm) !*Thread {
    const t = try vm.gpa.create(Thread);
    errdefer vm.gpa.destroy(t);
    const slots = try vm.gpa.alloc(u32, vm.stack_slots);
    errdefer vm.gpa.free(slots);
    t.* = .{ .slots = slots, .tags = try Thread.allocTags(vm.stack_slots) };
    return t;
}

pub fn destroyThread(vm: *Vm, t: *Thread) void {
    t.frames.deinit(vm.gpa);
    std.heap.page_allocator.free(t.tags);
    t.saved_handles.deinit(vm.gpa);
    vm.gpa.free(t.slots);
    vm.gpa.destroy(t);
}

/// Print the Java stack of `t` to stderr (kill -QUIT).
pub fn dumpThread(vm: *Vm, t: *Thread) void {
    std.debug.print("\n\"{s}\"{s}{s} Java stack:\n", .{ vm.threadName(t), if (t.daemon) " daemon" else "", if (t == vm.cur) " (current)" else "" });
    var i = t.frames.items.len;
    while (i > 0) {
        i -= 1;
        const f = t.frames.items[i];
        const m = f.method;
        std.debug.print("\tat {s}.{s}{s} (pc {d}, line {d})\n", .{ vm.str(vm.class(m.class).name), vm.str(m.name), vm.str(m.desc), f.pc, vm.lineFor(m, f.pc) });
    }
}

fn threadName(vm: *Vm, t: *Thread) []const u8 {
    const S = struct {
        var buf: [128]u8 = undefined;
    };
    if (t.java_thread == .null) return "?";
    const off = vm.fieldOffset("java/lang/Thread", "name", "Ljava/lang/String;") catch return "?";
    const name = vm.heap.getRef(t.java_thread, off);
    if (name == .null) return "?";
    const chars = vm.stringChars(name);
    var n: usize = 0;
    for (chars) |c| {
        if (n == S.buf.len) break;
        S.buf[n] = if (c < 128) @intCast(c) else '?';
        n += 1;
    }
    return S.buf[0..n];
}

/// The VM of this process, for signal handlers.
pub var current: ?*Vm = null;

var quit_requests: std.atomic.Value(u32) = .init(0);

fn onQuit(_: std.os.linux.SIG) callconv(.c) void {
    const vm = current orelse return;
    _ = quit_requests.fetchAdd(1, .release);
    vm.io.futexWake(u32, &quit_requests.raw, 1);
}

/// kill -QUIT prints every Java thread's stack and the held monitors, as
/// on HotSpot. A small native thread waits for the request and takes the
/// VM lock itself, so this works even when every Java thread is blocked.
pub fn installSignalHandlers(vm: *Vm) void {
    current = vm;
    const dumper = std.Thread.spawn(.{ .stack_size = 256 * 1024 }, dumperMain, .{vm}) catch return;
    dumper.detach();
    const linux = std.os.linux;
    const act: linux.Sigaction = .{
        .handler = .{ .handler = onQuit },
        .mask = linux.sigemptyset(),
        .flags = linux.SA.RESTART,
    };
    _ = linux.sigaction(.QUIT, &act, null);
}

fn dumperMain(vm: *Vm) void {
    var seen: u32 = 0;
    while (true) {
        const n = quit_requests.load(.acquire);
        if (n == seen) {
            vm.io.futexWaitUncancelable(u32, &quit_requests.raw, n);
            continue;
        }
        seen = n;
        vm.gil.lock(vm.io);
        defer vm.gil.unlock(vm.io);
        vm.dumpAll();
    }
}

/// Print all threads and monitors (the caller holds the VM lock).
pub fn dumpAll(vm: *Vm) void {
    std.debug.print("\nFull thread dump jvm8 ({d} threads):\n", .{vm.threads.items.len});
    for (vm.threads.items) |x| vm.dumpThread(x);
    std.debug.print("\nMonitors:\n", .{});
    var it = vm.monitors.iterator();
    while (it.next()) |e| {
        const m = e.value_ptr.*;
        if (m.owner == null and m.waiting.items.len == 0 and m.entering.items.len == 0) continue;
        const obj = Ref.from(e.key_ptr.*);
        std.debug.print("  {s}@{x}: owner \"{s}\" x{d}, entering", .{ vm.str(vm.class(vm.heap.classOf(obj)).name), e.key_ptr.*, if (m.owner) |o| vm.threadName(o) else "-", m.count });
        for (m.entering.items) |w| std.debug.print(" \"{s}\"", .{vm.threadName(w)});
        std.debug.print(", waiting", .{});
        for (m.waiting.items) |w| std.debug.print(" \"{s}\"", .{vm.threadName(w)});
        std.debug.print("\n", .{});
    }
}

/// Bracket a system call that may block (socket I/O, poll, sleep): other
/// Java threads run meanwhile and the GC may move objects, so the caller
/// must hold no heap pointers or unhandled refs until `leaveBlocking`.
pub fn enterBlocking(vm: *Vm, t: *Thread) void {
    threads_mod.release(vm, t);
}
pub fn leaveBlocking(vm: *Vm, t: *Thread) void {
    threads_mod.acquire(vm, t);
}

// ------------------------------------------------------------- GC roots

/// Debugging aid: say which thread stack frame holds `slot`.
pub fn describeSlot(vm: *Vm, slot: *const u32) void {
    for (vm.threads.items) |t| {
        const p = @intFromPtr(slot);
        if (p == @intFromPtr(&t.exception)) std.debug.print("exception of \"{s}\"\n", .{vm.threadName(t)});
        if (p == @intFromPtr(&t.java_thread)) std.debug.print("java_thread of a thread\n", .{});
        for (t.saved_handles.items, 0..) |*r, i| if (p == @intFromPtr(r)) std.debug.print("saved handle {d} of \"{s}\"\n", .{ i, vm.threadName(t) });
        for (t.frames.items, 0..) |*fr, i| if (p == @intFromPtr(&fr.lock)) std.debug.print("lock of frame {d} {s}\n", .{ i, vm.str(fr.method.name) });
    }
    for (vm.handles.items, 0..) |*r, i| if (@intFromPtr(slot) == @intFromPtr(r)) std.debug.print("vm handle {d} of {d}\n", .{ i, vm.handles.items.len });
    for (vm.threads.items) |t| {
        const a = @intFromPtr(t.slots.ptr);
        const p = @intFromPtr(slot);
        if (p < a or p >= a + t.slots.len * 4) continue;
        const idx = (p - a) / 4;
        std.debug.print("slot {d} of \"{s}\" (top {d}, {d} frames)\n", .{ idx, vm.threadName(t), t.top(), t.frames.items.len });
        var i = t.frames.items.len;
        var shown: u32 = 0;
        while (i > 0 and shown < 6) {
            i -= 1;
            const f = t.frames.items[i];
            if (f.locals > idx + 64) continue;
            shown += 1;
            std.debug.print("  frame {d} {s}.{s} locals {d} max_locals {d} sp {d} pc {d}\n", .{ i, vm.str(vm.class(f.method.class).name), vm.str(f.method.name), f.locals, f.method.max_locals, f.sp, f.pc });
        }
        return;
    }
}

pub fn visitRoots(vm: *Vm, ctx: anytype, comptime f: fn (@TypeOf(ctx), *u32) void) void {
    for (vm.threads.items) |t| {
        const top = t.top();
        for (t.tags[0..top], t.slots[0..top]) |tag, *slot| if (tag != 0) f(ctx, slot);
        for (t.frames.items) |*fr| if (fr.lock != .null) f(ctx, @ptrCast(&fr.lock));
        f(ctx, @ptrCast(&t.exception));
        f(ctx, @ptrCast(&t.java_thread));
        for (t.saved_handles.items) |*r| f(ctx, @ptrCast(r));
    }
    for (vm.loaders.items) |*r| if (r.* != .null) f(ctx, @ptrCast(r));
    for (vm.classes.items) |c| {
        f(ctx, @ptrCast(&c.mirror));
        if (c.protection_domain != .null) f(ctx, @ptrCast(&c.protection_domain));
        for (c.static_refs) |s| f(ctx, &c.statics[s]);
    }
    for (vm.interned.items) |*r| f(ctx, @ptrCast(r));
    for (vm.handles.items) |*r| f(ctx, @ptrCast(r));
    for (vm.jni_locals.items) |*r| if (r.* != .null) f(ctx, @ptrCast(r));
    for (vm.jni_globals.items) |*r| if (r.* != .null) f(ctx, @ptrCast(r));
    inline for (@typeInfo(Roots).@"struct".field_names) |name| f(ctx, @ptrCast(&@field(vm.roots, name)));
}

pub fn visitObjectRefs(vm: *Vm, r: Ref, ctx: anytype, comptime f: fn (@TypeOf(ctx), *u32) void) void {
    const c = vm.class(vm.heap.classOf(r));
    const base = r.raw();
    if (c.kind == .array) {
        if (c.elem != .ref) return;
        const len = vm.heap.arrayLength(r);
        for (vm.heap.memory[base + 2 ..][0..len]) |*slot| f(ctx, slot);
    } else {
        for (c.ref_offsets) |off| f(ctx, &vm.heap.memory[base + off / 4]);
    }
}

/// Run a collection now. Only valid at a safepoint.
pub fn collectGarbage(vm: *Vm) Error!void {
    vm.heap.collect(vm) catch return error.OutOfMemory;
}

// ------------------------------------------------------------- calls

pub const Arg = union(enum) {
    int: i32,
    long: i64,
    float: f32,
    double: f64,
    ref: Ref,
};

/// Call a Java (or native) method from Zig. Arguments include `this` for
/// instance methods. Returns the raw result bits (refs as their u32 value).
pub fn call(vm: *Vm, t: *Thread, m: *Method, args: []const Arg) Error!u64 {
    var sp = t.top();
    const base = sp;
    if (base + m.arg_slots + 4 > t.slots.len) return vm.throw(t, "java/lang/StackOverflowError", null);
    for (args) |a| switch (a) {
        .int => |v| {
            t.slots[sp] = @bitCast(v);
            t.tags[sp] = 0;
            sp += 1;
        },
        .float => |v| {
            t.slots[sp] = @bitCast(v);
            t.tags[sp] = 0;
            sp += 1;
        },
        .long => |v| {
            interp.putLong(t, sp, @bitCast(v));
            sp += 2;
        },
        .double => |v| {
            interp.putLong(t, sp, @bitCast(v));
            sp += 2;
        },
        .ref => |v| {
            t.slots[sp] = v.raw();
            t.tags[sp] = 1;
            sp += 1;
        },
    };
    std.debug.assert(sp - base == m.arg_slots);
    return interp.invokeFromNative(vm, t, m, base);
}

/// Invoke a virtual method by name on `recv`.
pub fn callVirtual(vm: *Vm, t: *Thread, recv: Ref, name: []const u8, desc: []const u8, args: []const Arg) Error!u64 {
    if (recv == .null) return vm.throwNpe(t);
    const cid = vm.heap.classOf(recv);
    const m = vm.findMethod(cid, try vm.intern(name), try vm.intern(desc)) orelse
        return vm.throwFmt(t, "java/lang/NoSuchMethodError", "{s}", .{name});
    const sel = try vm.selectVirtual(cid, m);
    return vm.call(t, sel, args);
}

pub fn callStatic(vm: *Vm, t: *Thread, class_name: []const u8, name: []const u8, desc: []const u8, args: []const Arg) Error!u64 {
    const cid = try vm.loadOrThrow(t, try vm.intern(class_name));
    try vm.initClass(t, cid);
    const m = vm.findMethod(cid, try vm.intern(name), try vm.intern(desc)) orelse
        return vm.throwFmt(t, "java/lang/NoSuchMethodError", "{s}.{s}{s}", .{ class_name, name, desc });
    return vm.call(t, m, args);
}

pub fn getStatic(vm: *Vm, t: *Thread, class_name: []const u8, name: []const u8, desc: []const u8) Error!u32 {
    const cid = try vm.loadOrThrow(t, try vm.intern(class_name));
    try vm.initClass(t, cid);
    const f = vm.findField(cid, try vm.intern(name), try vm.intern(desc)) orelse return error.InternalError;
    return vm.class(f.class).statics[f.offset];
}

/// The class for a field descriptor ("I", "Lpkg/C;", "[J") as seen from a
/// class defined by `loader`.
pub fn classForDesc(vm: *Vm, t: *Thread, loader: u32, desc: []const u8) Error!ClassId {
    return switch (desc[0]) {
        'L' => vm.loadClassFrom(t, loader, try vm.intern(desc[1 .. desc.len - 1]), true),
        '[' => vm.loadClassFrom(t, loader, try vm.intern(desc), true),
        else => vm.primitiveClass(.fromDesc(desc[0])) catch error.InternalError,
    };
}

pub fn fieldOffset(vm: *Vm, class_name: []const u8, name: []const u8, desc: []const u8) Error!u32 {
    const cid = vm.loadClassByName(class_name) catch return error.InternalError;
    const f = vm.findField(cid, try vm.intern(name), try vm.intern(desc)) orelse return error.InternalError;
    return f.offset;
}
