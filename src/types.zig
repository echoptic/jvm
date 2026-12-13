//! Small shared types. Everything the VM passes around is 4 bytes wide.
const std = @import("std");

/// A compressed object pointer: the index of the object's first 4-byte word
/// in the heap. With 4-byte granularity a u32 addresses 16 GiB of heap.
/// 0 is never a valid object, so it doubles as `null`.
pub const Ref = enum(u32) {
    null = 0,
    _,

    pub inline fn isNull(r: Ref) bool {
        return r == .null;
    }
    pub inline fn raw(r: Ref) u32 {
        return @backingInt(r);
    }
    pub inline fn from(v: u32) Ref {
        return @fromBackingInt(@intCast(v));
    }
};

/// Compressed class pointer: index into `Vm.classes`. 29 bits are stored
/// in every object header.
pub const ClassId = enum(u32) {
    none = std.math.maxInt(u32),
    _,

    pub inline fn raw(c: ClassId) u32 {
        return @backingInt(c);
    }
    pub inline fn from(v: u32) ClassId {
        return @fromBackingInt(@intCast(v));
    }
};

pub const MethodId = enum(u32) { _ };
pub const FieldId = enum(u32) { _ };

/// Identity hash state. Objects get an identity hash lazily. While an
/// object has never moved its hash is derived from its address; when the
/// compacting GC moves a hashed object it appends one word holding the
/// old hash (the same trick HotSpot uses for its "hashed & moved" state), so
/// objects that are never hashed pay zero bytes for it.
pub const HashState = enum(u2) {
    none = 0,
    hashed = 1,
    moved = 2,
};

/// The entire object header: one u32.
///   bits 0..28  compressed class pointer
///   bit  29     GC mark bit (compacting GC needs nothing more per object)
///   bits 30..31 identity hash state
pub const Header = bitpack struct(u32) {
    class: u29,
    mark: bool = false,
    hash: HashState = .none,
};

/// Basic (JVMS) types.
pub const Kind = enum(u4) {
    boolean,
    byte,
    char,
    short,
    int,
    float,
    long,
    double,
    ref,
    void,

    pub fn fromDesc(c: u8) Kind {
        return switch (c) {
            'Z' => .boolean,
            'B' => .byte,
            'C' => .char,
            'S' => .short,
            'I' => .int,
            'F' => .float,
            'J' => .long,
            'D' => .double,
            'V' => .void,
            'L', '[' => .ref,
            else => unreachable,
        };
    }
    /// Number of 4-byte stack slots.
    pub fn slots(k: Kind) u2 {
        return switch (k) {
            .void => 0,
            .long, .double => 2,
            else => 1,
        };
    }
    /// Bytes used in an object field or array element.
    pub fn bytes(k: Kind) u4 {
        return switch (k) {
            .boolean, .byte => 1,
            .char, .short => 2,
            .int, .float, .ref => 4,
            .long, .double => 8,
            .void => 0,
        };
    }
    pub fn descChar(k: Kind) u8 {
        return "ZBCSIFJDLV"[@backingInt(k)];
    }
    /// newarray atype operand -> kind.
    pub fn fromAtype(t: u8) ?Kind {
        return switch (t) {
            4 => .boolean,
            5 => .char,
            6 => .float,
            7 => .double,
            8 => .byte,
            9 => .short,
            10 => .int,
            11 => .long,
            else => null,
        };
    }
    pub fn primitiveName(k: Kind) []const u8 {
        return switch (k) {
            .boolean => "boolean",
            .byte => "byte",
            .char => "char",
            .short => "short",
            .int => "int",
            .float => "float",
            .long => "long",
            .double => "double",
            .void => "void",
            .ref => unreachable,
        };
    }
};

test "header is one word" {
    try std.testing.expectEqual(@as(usize, 4), @sizeOf(Header));
    const h: Header = .{ .class = 123, .mark = true, .hash = .moved };
    const back: Header = @fromBackingInt(@backingInt(h));
    try std.testing.expectEqual(h, back);
}
