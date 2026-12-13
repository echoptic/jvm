//! A resumable DEFLATE decoder (RFC 1951, with optional RFC 1950 zlib
//! wrapper) for java.util.zip.Inflater.
//!
//! Java feeds input in arbitrary chunks and expects the decoder to stop
//! whenever input runs out or the output buffer is full, then continue on
//! the next call, and to report exactly how many input bytes it consumed
//! (GZIPInputStream reads the gzip trailer from what is left). So input is
//! pulled into the bit buffer one byte at a time, only when a step needs
//! more bits, and every step either completes or leaves the state untouched.
//! std.compress.flate.Decompress pulls from a Reader and cannot suspend.
const Inflate = @This();
const std = @import("std");

nowrap: bool,
state: State = .zlib_header,
bitbuf: u64 = 0,
bitcnt: u6 = 0,
last: bool = false,
/// Output before the current `run` call (dictionary included). The window
/// holds its last 32 KiB; output of the running call is read from `out`.
total: u64 = 0,
window: [window_len]u8 = undefined,
adler: u32 = 1,
dict_id: u32 = 0,

// Stored block.
stored_left: u16 = 0,
// Dynamic table header.
nlen: u16 = 0,
ndist: u16 = 0,
ncode: u16 = 0,
have: u16 = 0,
lens: [320]u4 = undefined,
// Current length/distance pair.
length: u16 = 0,
dist: u16 = 0,
extra: u4 = 0,

lencode: LenCode = .{},
distcode: DistCode = .{},
clcode: Huffman(7) = .{},

const window_len = 1 << 15;

pub const State = enum {
    zlib_header,
    dict_id,
    need_dict,
    block_header,
    stored_header,
    stored_copy,
    table_counts,
    table_clens,
    table_lens,
    codes,
    len_extra,
    dist_sym,
    dist_extra,
    copy,
    check,
    done,
};

pub const Error = error{DataFormat};

pub fn init(nowrap: bool) Inflate {
    return .{ .nowrap = nowrap, .state = if (nowrap) .block_header else .zlib_header };
}

pub fn reset(z: *Inflate) void {
    z.* = .init(z.nowrap);
}

pub fn finished(z: *const Inflate) bool {
    return z.state == .done;
}

pub fn needsDictionary(z: *const Inflate) bool {
    return z.state == .need_dict;
}

pub fn setDictionary(z: *Inflate, dict: []const u8) void {
    const d = dict[dict.len -| window_len..];
    for (d) |b| {
        z.window[@intCast(z.total % window_len)] = b;
        z.total += 1;
    }
    if (z.state == .need_dict) {
        z.state = .block_header;
        z.adler = 1;
    }
}

/// zlib's message for the last error.
pub var message: []const u8 = "";

fn bad(msg: []const u8) Error {
    message = msg;
    return error.DataFormat;
}

const Io = struct {
    in: []const u8,
    ip: usize = 0,
    out: []u8,
    op: usize = 0,
};

fn pull(z: *Inflate, io: *Io) bool {
    if (io.ip == io.in.len) return false;
    z.bitbuf |= @as(u64, io.in[io.ip]) << z.bitcnt;
    z.bitcnt += 8;
    io.ip += 1;
    return true;
}

fn need(z: *Inflate, io: *Io, n: u6) bool {
    while (z.bitcnt < n) if (!z.pull(io)) return false;
    return true;
}

fn take(z: *Inflate, n: u6) u32 {
    const v: u32 = @truncate(z.bitbuf & ((@as(u64, 1) << n) - 1));
    z.bitbuf >>= n;
    z.bitcnt -= n;
    return v;
}

fn put(_: *Inflate, io: *Io, b: u8) void {
    io.out[io.op] = b;
    io.op += 1;
}

/// The byte `dist` back in the output history.
fn byteAt(z: *const Inflate, io: *const Io, dist: u32) u8 {
    if (dist <= io.op) return io.out[io.op - dist];
    return z.window[@intCast((z.total + io.op - dist) % window_len)];
}

/// Append this call's output to the window.
fn commit(z: *Inflate, out: []const u8) void {
    const src = out[out.len -| window_len..];
    const start: usize = @intCast((z.total + out.len - src.len) % window_len);
    const first = @min(src.len, window_len - start);
    @memcpy(z.window[start..][0..first], src[0..first]);
    @memcpy(z.window[0 .. src.len - first], src[first..]);
    z.total += out.len;
}

/// zlib's inflate_fast: decode while at least 8 input bytes remain,
/// refilling the bit buffer a word at a time. Stops at a symbol boundary,
/// at the end of the block, or when the output is full (a match that does
/// not fit continues in the `copy` state).
fn fastCodes(z: *Inflate, io: *Io) Error!void {
    var bits = z.bitbuf;
    var cnt: u32 = z.bitcnt;
    const ip0 = io.ip;
    defer {
        // Hand back whole bytes read ahead (as zlib does): the stream may
        // end before them, and Java must then see them as unconsumed.
        const back = @min(cnt / 8, io.ip - ip0);
        io.ip -= back;
        cnt -= @intCast(back * 8);
        z.bitbuf = bits & ((@as(u64, 1) << @intCast(cnt)) - 1);
        z.bitcnt = @intCast(cnt);
    }
    while (io.ip + 8 <= io.in.len and io.op < io.out.len) {
        // At least 56 valid bits: enough for the longest length/distance pair.
        bits |= std.mem.readInt(u64, io.in[io.ip..][0..8], .little) << @intCast(cnt);
        io.ip += (63 - cnt) >> 3;
        cnt |= 56;

        const ls = (try z.lencode.decode(bits, @intCast(cnt))) orelse return bad("invalid code");
        bits >>= ls.len;
        cnt -= ls.len;
        if (ls.sym < 256) {
            io.out[io.op] = @intCast(ls.sym);
            io.op += 1;
            continue;
        }
        if (ls.sym == 256) {
            z.state = z.afterBlock();
            return;
        }
        const i = ls.sym - 257;
        if (i >= 29) return bad("invalid literal/length code");
        const le = len_extra[i];
        var n: usize = len_base[i] + @as(u32, @truncate(bits & ((@as(u64, 1) << le) - 1)));
        bits >>= le;
        cnt -= le;

        const ds = (try z.distcode.decode(bits, @intCast(cnt))) orelse return bad("invalid code");
        bits >>= ds.len;
        cnt -= ds.len;
        if (ds.sym >= 30) return bad("invalid distance code");
        const de = dist_extra[ds.sym];
        const dist: usize = dist_base[ds.sym] + @as(u32, @truncate(bits & ((@as(u64, 1) << de) - 1)));
        bits >>= de;
        cnt -= de;
        if (dist > @min(z.total + io.op, window_len)) return bad("invalid distance too far back");

        const fits = @min(n, io.out.len - io.op);
        if (fits < n) {
            z.length = @intCast(n - fits);
            z.dist = @intCast(dist);
            z.state = .copy;
            n = fits;
        }
        var dst = io.op;
        if (dist > dst) {
            // The match starts in the window of earlier calls.
            var from: usize = @intCast((z.total + dst - dist) % window_len);
            const k = @min(n, dist - dst);
            for (io.out[dst..][0..k]) |*b| {
                b.* = z.window[from];
                from = (from + 1) % window_len;
            }
            dst += k;
            n -= k;
        }
        if (n > 0) {
            const src = dst - dist;
            if (dist >= n) {
                @memcpy(io.out[dst..][0..n], io.out[src..][0..n]);
            } else {
                for (0..n) |k| io.out[dst + k] = io.out[src + k];
            }
        }
        io.op = dst + n;
        if (z.state == .copy) return;
    }
}

/// Decode one symbol, pulling input as needed. null: out of input.
fn symbol(z: *Inflate, io: *Io, h: anytype) Error!?u16 {
    while (true) {
        if (try h.decode(z.bitbuf, z.bitcnt)) |s| {
            _ = z.take(s.len);
            return s.sym;
        }
        if (!z.pull(io)) return null;
    }
}

/// Run until input is exhausted, the output is full, or the stream ends.
/// Returns the input bytes consumed and output bytes produced.
pub fn run(z: *Inflate, in: []const u8, out: []u8) Error!struct { usize, usize } {
    var io: Io = .{ .in = in, .out = out };
    var adler_mark: usize = 0;
    loop: while (true) switch (z.state) {
        .zlib_header => {
            if (!z.need(&io, 16)) break :loop;
            const cmf = z.take(8);
            const flg = z.take(8);
            if ((cmf * 256 + flg) % 31 != 0) return bad("incorrect header check");
            if (cmf & 0xf != 8) return bad("unknown compression method");
            if ((cmf >> 4) + 8 > 15) return bad("invalid window size");
            z.state = if (flg & 0x20 != 0) .dict_id else .block_header;
        },
        .dict_id => {
            if (!z.need(&io, 32)) break :loop;
            z.dict_id = @byteSwap(z.take(32));
            z.adler = z.dict_id;
            z.state = .need_dict;
        },
        .need_dict, .done => break :loop,
        .block_header => {
            if (!z.need(&io, 3)) break :loop;
            z.last = z.take(1) == 1;
            switch (z.take(2)) {
                0 => {
                    _ = z.take(z.bitcnt % 8);
                    z.state = .stored_header;
                },
                1 => {
                    z.lencode = fixed_len;
                    z.distcode = fixed_dist;
                    z.state = .codes;
                },
                2 => z.state = .table_counts,
                else => return bad("invalid block type"),
            }
        },
        .stored_header => {
            if (!z.need(&io, 32)) break :loop;
            const len: u16 = @intCast(z.take(16));
            const nlen: u16 = @intCast(z.take(16));
            if (len != ~nlen) return bad("invalid stored block lengths");
            z.stored_left = len;
            z.state = .stored_copy;
        },
        .stored_copy => {
            while (z.stored_left > 0 and io.op < io.out.len) {
                if (z.bitcnt >= 8) {
                    z.put(&io, @intCast(z.take(8)));
                } else {
                    if (io.ip == io.in.len) break :loop;
                    z.put(&io, io.in[io.ip]);
                    io.ip += 1;
                }
                z.stored_left -= 1;
            }
            if (z.stored_left > 0) break :loop;
            z.state = z.afterBlock();
        },
        .table_counts => {
            if (!z.need(&io, 14)) break :loop;
            z.nlen = @intCast(z.take(5) + 257);
            z.ndist = @intCast(z.take(5) + 1);
            z.ncode = @intCast(z.take(4) + 4);
            if (z.nlen > 286 or z.ndist > 30) return bad("too many length or distance symbols");
            z.have = 0;
            z.state = .table_clens;
        },
        .table_clens => {
            const order = [19]u8{ 16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15 };
            while (z.have < z.ncode) : (z.have += 1) {
                if (!z.need(&io, 3)) break :loop;
                z.lens[order[z.have]] = @intCast(z.take(3));
            }
            while (z.have < 19) : (z.have += 1) z.lens[order[z.have]] = 0;
            z.clcode.build(z.lens[0..19]) catch return bad("invalid code lengths set");
            z.have = 0;
            z.state = .table_lens;
        },
        .table_lens => {
            const total = z.nlen + z.ndist;
            while (z.have < total) {
                // Peek the symbol and its extra bits; consume only both.
                const s = while (true) {
                    if (try z.clcode.decode(z.bitbuf, z.bitcnt)) |s| {
                        const extra: u6 = switch (s.sym) {
                            16 => 2,
                            17 => 3,
                            18 => 7,
                            else => 0,
                        };
                        if (z.bitcnt >= s.len + extra) break s;
                    }
                    if (!z.pull(&io)) break :loop;
                };
                _ = z.take(s.len);
                if (s.sym < 16) {
                    z.lens[z.have] = @intCast(s.sym);
                    z.have += 1;
                    continue;
                }
                var len: u4 = 0;
                const rep: u16 = switch (s.sym) {
                    16 => blk: {
                        if (z.have == 0) return bad("invalid bit length repeat");
                        len = z.lens[z.have - 1];
                        break :blk @intCast(3 + z.take(2));
                    },
                    17 => @intCast(3 + z.take(3)),
                    else => @intCast(11 + z.take(7)),
                };
                if (z.have + rep > total) return bad("invalid bit length repeat");
                @memset(z.lens[z.have..][0..rep], len);
                z.have += rep;
            }
            if (z.lens[256] == 0) return bad("invalid code -- missing end-of-block");
            z.lencode.build(z.lens[0..z.nlen]) catch return bad("invalid literal/lengths set");
            z.distcode.build(z.lens[z.nlen..][0..z.ndist]) catch return bad("invalid distances set");
            z.state = .codes;
        },
        .codes => {
            try z.fastCodes(&io);
            if (z.state != .codes) continue :loop;
            while (true) {
                // Peek first: the end-of-block symbol needs no output space.
                const s = while (true) {
                    if (try z.lencode.decode(z.bitbuf, z.bitcnt)) |s| break s;
                    if (!z.pull(&io)) break :loop;
                };
                if (s.sym < 256) {
                    if (io.op == io.out.len) break :loop;
                    _ = z.take(s.len);
                    z.put(&io, @intCast(s.sym));
                } else if (s.sym == 256) {
                    _ = z.take(s.len);
                    z.state = z.afterBlock();
                    continue :loop;
                } else {
                    _ = z.take(s.len);
                    const i = s.sym - 257;
                    if (i >= 29) return bad("invalid literal/length code");
                    z.length = len_base[i];
                    z.extra = len_extra[i];
                    z.state = .len_extra;
                    continue :loop;
                }
            }
        },
        .len_extra => {
            if (!z.need(&io, z.extra)) break :loop;
            z.length += @intCast(z.take(z.extra));
            z.state = .dist_sym;
        },
        .dist_sym => {
            const sym = (try z.symbol(&io, &z.distcode)) orelse break :loop;
            if (sym >= 30) return bad("invalid distance code");
            z.dist = dist_base[sym];
            z.extra = dist_extra[sym];
            z.state = .dist_extra;
        },
        .dist_extra => {
            if (!z.need(&io, z.extra)) break :loop;
            z.dist += @intCast(z.take(z.extra));
            if (z.dist > @min(z.total + io.op, window_len)) return bad("invalid distance too far back");
            z.state = .copy;
        },
        .copy => {
            while (z.length > 0 and io.op < io.out.len) : (z.length -= 1) {
                z.put(&io, z.byteAt(&io, z.dist));
            }
            if (z.length > 0) break :loop;
            z.state = .codes;
        },
        .check => {
            if (adler_mark < io.op) {
                z.adler = std.hash.Adler32.permute(z.adler, io.out[adler_mark..io.op]);
                adler_mark = io.op;
            }
            _ = z.take(z.bitcnt % 8);
            if (!z.need(&io, 32)) break :loop;
            if (@byteSwap(z.take(32)) != z.adler) return bad("incorrect data check");
            z.state = .done;
        },
    };
    z.commit(io.out[0..io.op]);
    if (!z.nowrap and adler_mark < io.op) z.adler = std.hash.Adler32.permute(z.adler, io.out[adler_mark..io.op]);
    if (z.state == .done) {
        // Hand back whole bytes pulled past the end of the stream.
        const unused = z.bitcnt / 8;
        io.ip -= @min(unused, io.ip);
        z.bitbuf = 0;
        z.bitcnt = 0;
    }
    return .{ io.ip, io.op };
}

fn afterBlock(z: *const Inflate) State {
    if (!z.last) return .block_header;
    return if (z.nowrap) .done else .check;
}

const len_base = [29]u16{ 3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258 };
const len_extra = [29]u4{ 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0 };
const dist_base = [30]u16{ 1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577 };
const dist_extra = [30]u4{ 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13 };

const fixed_len: LenCode = blk: {
    @setEvalBranchQuota(100_000);
    var lens: [288]u4 = undefined;
    for (&lens, 0..) |*l, i| l.* = if (i < 144) 8 else if (i < 256) 9 else if (i < 280) 7 else 8;
    var h: LenCode = .{};
    h.build(&lens) catch unreachable;
    break :blk h;
};
const fixed_dist: DistCode = blk: {
    @setEvalBranchQuota(100_000);
    var h: DistCode = .{};
    h.build(&@as([30]u4, @splat(5))) catch unreachable;
    break :blk h;
};

const LenCode = Huffman(10);
const DistCode = Huffman(8);

/// Canonical Huffman code (as in zlib's puff.c). A lookup table on the
/// first `fast_bits` bits resolves short codes in one step; longer codes
/// are found from the first code of each length.
fn Huffman(comptime fast_bits: u4) type {
    return struct {
        count: [16]u16 = @splat(0),
        /// Per length: the first canonical code, and its index in `symbol`.
        first: [16]u16 = @splat(0),
        base: [16]u16 = @splat(0),
        symbol: [288]u16 = undefined,
        /// For the first `fast_bits` bits: (len << 9 | sym), or 0 if longer.
        fast: [1 << fast_bits]u16 = @splat(0),

        const Self = @This();

        fn build(h: *Self, lens: []const u4) error{Invalid}!void {
            h.count = @splat(0);
            for (lens) |l| h.count[l] += 1;
            if (h.count[0] == lens.len) {
                h.fast = @splat(0);
                return; // no codes: decoding any symbol fails
            }
            var left: i32 = 1;
            for (1..16) |len| {
                left <<= 1;
                left -= h.count[len];
                if (left < 0) return error.Invalid; // over-subscribed
            }
            var offs: [16]u16 = undefined;
            offs[1] = 0;
            for (1..15) |len| offs[len + 1] = offs[len] + h.count[len];
            var next: u16 = 0;
            for (1..16) |len| {
                next = (next + (if (len == 1) 0 else h.count[len - 1])) << 1;
                h.first[len] = next;
                h.base[len] = offs[len];
            }
            for (lens, 0..) |l, sym| if (l != 0) {
                h.symbol[offs[l]] = @intCast(sym);
                offs[l] += 1;
            };
            // Fill the fast table by enumerating canonical codes.
            h.fast = @splat(0);
            var code: u32 = 0;
            var index: u32 = 0;
            for (1..fast_bits + 1) |len| {
                for (0..h.count[len]) |_| {
                    const sym = h.symbol[index];
                    index += 1;
                    // Codes are sent MSB first; the bit buffer is LSB first.
                    const rev = @bitReverse(@as(u16, @intCast(code))) >> @intCast(16 - len);
                    var fill: u32 = rev;
                    while (fill < (1 << fast_bits)) : (fill += @as(u32, 1) << @intCast(len)) {
                        h.fast[fill] = @intCast((len << 9) | sym);
                    }
                    code += 1;
                }
                code <<= 1;
            }
        }

        const Sym = struct { sym: u16, len: u6 };

        /// Decode from the low `bitcnt` bits of `bits` without consuming.
        /// null: more bits are needed.
        inline fn decode(h: *const Self, bits: u64, bitcnt: u6) Error!?Sym {
            if (bitcnt >= fast_bits) {
                const e = h.fast[@intCast(bits & ((1 << fast_bits) - 1))];
                if (e != 0) return .{ .sym = e & 0x1ff, .len = @intCast(e >> 9) };
            }
            return h.decodeLong(bits, bitcnt);
        }

        /// Codes longer than the lookup table, or too few bits for it.
        fn decodeLong(h: *const Self, bits: u64, bitcnt: u6) Error!?Sym {
            if (bitcnt >= 15) {
                // Codes are sent MSB first; the bit buffer is LSB first.
                const rev: u32 = @bitReverse(@as(u15, @truncate(bits)));
                inline for (fast_bits + 1..16) |len| {
                    const d = (rev >> (15 - len)) -% h.first[len];
                    if (d < h.count[len]) return .{ .sym = h.symbol[h.base[len] + d], .len = len };
                }
                return bad("invalid code");
            }
            var code: i32 = 0;
            var first: i32 = 0;
            var index: i32 = 0;
            for (1..16) |len| {
                if (len > bitcnt) return null;
                code |= @intCast((bits >> @intCast(len - 1)) & 1);
                const count: i32 = h.count[len];
                if (code - count < first) return .{ .sym = h.symbol[@intCast(index + (code - first))], .len = @intCast(len) };
                index += count;
                first += count;
                first <<= 1;
                code <<= 1;
            }
            return bad("invalid code");
        }
    };
}

test "inflate in small chunks matches one-shot" {
    const gpa = std.testing.allocator;
    // Compress some data with std, then inflate it a few bytes at a time.
    var data: [20000]u8 = undefined;
    var prng: std.Random.DefaultPrng = .init(1);
    for (&data, 0..) |*b, i| b.* = if (i % 3000 < 1500) prng.random().uintLessThan(u8, 16) else @truncate((i * 7) ^ (i >> 5));
    var out: std.Io.Writer.Allocating = try .initCapacity(gpa, 4096);
    defer out.deinit();
    const window = try gpa.alloc(u8, std.compress.flate.max_window_len);
    defer gpa.free(window);
    var c = try std.compress.flate.Compress.init(&out.writer, window, .zlib, .default);
    try c.writer.writeAll(&data);
    try c.finish();
    const compressed = out.written();

    // Tiny chunks exercise the resumable slow path, large ones the fast
    // path, including matches that reach into the window of earlier calls.
    for ([_][2]usize{ .{ 3, 100 }, .{ 512, 4096 }, .{ 100_000, 300 }, .{ 100_000, 100_000 } }) |chunk| {
        var z: Inflate = .init(false);
        var result: [20000]u8 = undefined;
        var ip: usize = 0;
        var op: usize = 0;
        while (!z.finished()) {
            const in_end = @min(compressed.len, ip + chunk[0]);
            const out_end = @min(result.len, op + chunk[1]);
            const n_in, const n_out = try z.run(compressed[ip..in_end], result[op..out_end]);
            ip += n_in;
            op += n_out;
        }
        try std.testing.expectEqual(compressed.len, ip);
        try std.testing.expectEqualSlices(u8, &data, result[0..op]);
    }
}

test "raw stream followed by other data consumes exactly the stream" {
    // As in a zip file, where the next entry's header follows the data.
    const gpa = std.testing.allocator;
    var data: [5000]u8 = undefined;
    var prng: std.Random.DefaultPrng = .init(2);
    for (&data) |*b| b.* = prng.random().uintLessThan(u8, 8);
    var out: std.Io.Writer.Allocating = try .initCapacity(gpa, 4096);
    defer out.deinit();
    const window = try gpa.alloc(u8, std.compress.flate.max_window_len);
    defer gpa.free(window);
    var c = try std.compress.flate.Compress.init(&out.writer, window, .raw, .default);
    try c.writer.writeAll(&data);
    try c.finish();
    const stream_len = out.written().len;
    try out.writer.writeAll("PK\x03\x04 next entry header and more bytes");
    const input = out.written();

    // Many chunk sizes, so that some call stops on a full output buffer
    // with input read ahead and a later call ends the stream.
    var sizes: [40][2]usize = undefined;
    for (&sizes, 0..) |*sz, i| sz.* = .{ 9 + i * 53, 1 + i * 37 };
    for (sizes) |chunk| {
        var z: Inflate = .init(true);
        var result: [5000]u8 = undefined;
        var ip: usize = 0;
        var op: usize = 0;
        while (!z.finished()) {
            const n_in, const n_out = try z.run(input[ip..@min(input.len, ip + chunk[0])], result[op..@min(result.len, op + chunk[1])]);
            ip += n_in;
            op += n_out;
        }
        try std.testing.expectEqual(stream_len, ip);
        try std.testing.expectEqualSlices(u8, &data, result[0..op]);
    }
}
