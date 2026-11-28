//! Buffer spike for docs/design.html, step 9: three text buffers under one
//! workload. Not editor code: no rebalancing on delete, no UTF-8 handling,
//! one thread. Each run is one process, so peak RSS is per structure.
//!
//!   zig build-exe -OReleaseFast bench.zig
//!   ./bench gen DIR                 write 1mb.txt, 100mb.txt, line10mb.txt
//!   ./bench gap|piece|rope FILE     time the phases, print one EDN map
//!   ./bench gap|piece|rope FILE verify   check against a plain array
const std = @import("std");
const Allocator = std.mem.Allocator;

/// Fanout of the B-trees: 16 children or items per node.
const B = 16;
/// Rope chunk capacity; loads fill chunks to 3/4 so typing seldom splits.
const chunk_cap = 1024;
/// Original-file pieces are cut at this size, so a line lookup scans at most
/// one piece (VS Code keeps a line-start array per buffer instead).
const piece_cut = 4096;
/// Each timed phase stops at this many ns or its op count, whichever first.
var phase_budget_ns: u64 = 3 * std.time.ns_per_s;

// ------------------------------------------------------------ newline scans

const V = @Vector(16, u8);

fn countNl(s: []const u8) u64 {
    var n: u64 = 0;
    var i: usize = 0;
    while (i + 16 <= s.len) : (i += 16) {
        const v: V = s[i..][0..16].*;
        const m: u16 = @bitCast(v == @as(V, @splat('\n')));
        n += @popCount(m);
    }
    while (i < s.len) : (i += 1) n += @intFromBool(s[i] == '\n');
    return n;
}

/// The index just past the k-th newline of s, k >= 1; s must hold k.
fn nthNl(s: []const u8, k: u64) usize {
    std.debug.assert(k >= 1);
    var left = k;
    var i: usize = 0;
    while (i + 16 <= s.len) : (i += 16) {
        const v: V = s[i..][0..16].*;
        const m: u16 = @bitCast(v == @as(V, @splat('\n')));
        const c = @popCount(m);
        if (c >= left) break;
        left -= c;
    }
    while (i < s.len) : (i += 1) {
        if (s[i] == '\n') {
            left -= 1;
            if (left == 0) return i + 1;
        }
    }
    unreachable;
}

// ------------------------------------------------------------ gap buffer

/// Emacs's structure: one array with a hole at the last edit. Undo is a log
/// of inverse edits, as Emacs's buffer-undo-list. Line lookup counts newlines
/// from the nearer of the start and the last answer, as Emacs's newline cache.
const Gap = struct {
    gpa: Allocator,
    buf: []u8,
    gs: usize,
    ge: usize,
    log: std.ArrayList(Rec) = .empty,
    logb: std.ArrayList(u8) = .empty,
    c_line: u64 = 0,
    c_off: u64 = 0,

    const Rec = struct { ins: bool, pos: u64, len: u64, at: u64 };

    fn init(gpa: Allocator, text: []const u8) !Gap {
        const buf = try gpa.alloc(u8, text.len + 4096);
        @memcpy(buf[0..text.len], text);
        return .{ .gpa = gpa, .buf = buf, .gs = text.len, .ge = buf.len };
    }
    fn len(g: *const Gap) u64 {
        return g.buf.len - (g.ge - g.gs);
    }
    fn moveGap(g: *Gap, pos: usize) void {
        if (pos < g.gs) {
            const n = g.gs - pos;
            std.mem.copyBackwards(u8, g.buf[g.ge - n .. g.ge], g.buf[pos..g.gs]);
            g.gs = pos;
            g.ge -= n;
        } else if (pos > g.gs) {
            const n = pos - g.gs;
            std.mem.copyForwards(u8, g.buf[g.gs .. g.gs + n], g.buf[g.ge .. g.ge + n]);
            g.gs += n;
            g.ge += n;
        }
    }
    fn grow(g: *Gap, need: usize) !void {
        const cap = @max(g.buf.len * 2, g.len() + need + 4096);
        const nb = try g.gpa.alloc(u8, cap);
        const tail = g.buf.len - g.ge;
        @memcpy(nb[0..g.gs], g.buf[0..g.gs]);
        @memcpy(nb[cap - tail ..], g.buf[g.ge..]);
        g.gpa.free(g.buf);
        g.buf = nb;
        g.ge = cap - tail;
    }
    fn invalidate(g: *Gap, pos: u64) void {
        if (pos < g.c_off) {
            g.c_line = 0;
            g.c_off = 0;
        }
    }
    fn insertRaw(g: *Gap, pos: u64, text: []const u8) !void {
        g.moveGap(pos);
        if (g.ge - g.gs < text.len) try g.grow(text.len);
        @memcpy(g.buf[g.gs .. g.gs + text.len], text);
        g.gs += text.len;
        g.invalidate(pos);
    }
    fn deleteRaw(g: *Gap, pos: u64, n: u64, keep: bool) !void {
        g.moveGap(pos);
        if (keep) try g.logb.appendSlice(g.gpa, g.buf[g.ge .. g.ge + n]);
        g.ge += n;
        g.invalidate(pos);
    }
    fn insert(g: *Gap, pos: u64, text: []const u8) !void {
        try g.log.append(g.gpa, .{ .ins = true, .pos = pos, .len = text.len, .at = 0 });
        try g.insertRaw(pos, text);
    }
    fn delete(g: *Gap, pos: u64, n: u64) !void {
        try g.log.append(g.gpa, .{ .ins = false, .pos = pos, .len = n, .at = g.logb.items.len });
        try g.deleteRaw(pos, n, true);
    }
    fn undo(g: *Gap) !bool {
        const r = g.log.pop() orelse return false;
        if (r.ins) {
            try g.deleteRaw(r.pos, r.len, false);
        } else {
            try g.insertRaw(r.pos, g.logb.items[r.at .. r.at + r.len]);
            g.logb.shrinkRetainingCapacity(r.at);
        }
        return true;
    }
    /// The two halves around the gap, as logical slices.
    fn halves(g: *const Gap) [2][]const u8 {
        return .{ g.buf[0..g.gs], g.buf[g.ge..] };
    }
    fn lineStart(g: *Gap, k: u64) u64 {
        if (k == 0) return 0;
        var line: u64 = 0;
        var off: u64 = 0;
        if (g.c_line == k) return g.c_off;
        if (g.c_line < k and g.c_line > 0) {
            line = g.c_line;
            off = g.c_off;
        }
        const h = g.halves();
        var base: u64 = 0;
        for (h) |half| {
            const end = base + half.len;
            if (off < end) {
                const s = half[off - base ..];
                const c = countNl(s);
                if (line + c >= k) {
                    const r = off + nthNl(s, k - line);
                    g.c_line = k;
                    g.c_off = r;
                    return r;
                }
                line += c;
                off = end;
            }
            base = end;
        }
        unreachable;
    }
    fn visit(g: *const Gap, off: u64, n: u64) u64 {
        var sum: u64 = 0;
        const h = g.halves();
        var base: u64 = 0;
        for (h) |half| {
            const lo = @max(off, base);
            const hi = @min(off + n, base + half.len);
            if (lo < hi) sum +%= checksum(half[lo - base .. hi - base]);
            base += half.len;
        }
        return sum;
    }
    /// What a second reader (renderer thread, syntax, LSP) needs to see a
    /// stable version: a full copy.
    fn snapshot(g: *const Gap, out: []u8) void {
        const h = g.halves();
        @memcpy(out[0..h[0].len], h[0]);
        @memcpy(out[h[0].len..][0..h[1].len], h[1]);
    }
    fn memBytes(g: *const Gap) u64 {
        return g.buf.len + g.log.capacity * @sizeOf(Rec) + g.logb.capacity;
    }
};

fn checksum(s: []const u8) u64 {
    var x: u64 = 0;
    for (s) |c| x +%= @as(u64, c) * c + 1;
    return x;
}

// ------------------------------------------------------------ persistent B-tree

/// A persistent B+tree of items with byte and newline counts cached per child
/// (the summary of Zed's SumTree). Every edit copies only the path it walks,
/// so a version is a root, a snapshot is O(1) and undo is popping a root.
fn Tree(comptime Ctx: type) type {
    const Item = Ctx.Item;
    return struct {
        const Self = @This();
        const Leaf = struct { n: u32, items: [B]Item };
        const Inner = struct { n: u32, kids: [B]*anyopaque, kb: [B]u64, kn: [B]u64 };
        const Out = struct { n: u32 = 0, nodes: [2]*anyopaque = undefined, b: [2]u64 = undefined, l: [2]u64 = undefined };
        pub const Version = struct { root: *anyopaque, h: u32, bytes: u64, nl: u64 };

        arena: Allocator,
        ctx: *Ctx,
        cur: Version,
        hist: std.ArrayList(Version) = .empty,
        node_bytes: u64 = 0,

        fn leafOf(p: *anyopaque) *Leaf {
            return @ptrCast(@alignCast(p));
        }
        fn innerOf(p: *anyopaque) *Inner {
            return @ptrCast(@alignCast(p));
        }
        fn newLeaf(t: *Self) !*Leaf {
            t.node_bytes += @sizeOf(Leaf);
            return t.arena.create(Leaf);
        }
        fn newInner(t: *Self) !*Inner {
            t.node_bytes += @sizeOf(Inner);
            return t.arena.create(Inner);
        }

        fn packLeaves(t: *Self, items: []const Item) !Out {
            std.debug.assert(items.len <= 2 * B);
            var o: Out = .{};
            if (items.len == 0) return o;
            const parts: u32 = if (items.len <= B) 1 else 2;
            const half = (items.len + parts - 1) / parts;
            var i: usize = 0;
            while (i < items.len) : (i += half) {
                const end = @min(items.len, i + half);
                const l = try t.newLeaf();
                l.n = @intCast(end - i);
                @memcpy(l.items[0..l.n], items[i..end]);
                var b: u64 = 0;
                var nl: u64 = 0;
                for (items[i..end]) |it| {
                    b += Ctx.itemLen(it);
                    nl += Ctx.itemNl(it);
                }
                o.nodes[o.n] = l;
                o.b[o.n] = b;
                o.l[o.n] = nl;
                o.n += 1;
            }
            return o;
        }
        fn packInner(t: *Self, kids: []const *anyopaque, kb: []const u64, kn: []const u64) !Out {
            std.debug.assert(kids.len <= 2 * B);
            var o: Out = .{};
            if (kids.len == 0) return o;
            const parts: u32 = if (kids.len <= B) 1 else 2;
            const half = (kids.len + parts - 1) / parts;
            var i: usize = 0;
            while (i < kids.len) : (i += half) {
                const end = @min(kids.len, i + half);
                const p = try t.newInner();
                p.n = @intCast(end - i);
                @memcpy(p.kids[0..p.n], kids[i..end]);
                @memcpy(p.kb[0..p.n], kb[i..end]);
                @memcpy(p.kn[0..p.n], kn[i..end]);
                var b: u64 = 0;
                var nl: u64 = 0;
                for (kb[i..end], kn[i..end]) |x, y| {
                    b += x;
                    nl += y;
                }
                o.nodes[o.n] = p;
                o.b[o.n] = b;
                o.l[o.n] = nl;
                o.n += 1;
            }
            return o;
        }

        fn ins(t: *Self, node: *anyopaque, h: u32, pos: u64, text: []const u8) !Out {
            if (h == 0) {
                const leaf = leafOf(node);
                var tmp: [B + 3]Item = undefined;
                var n: usize = 0;
                var acc: u64 = 0;
                var done = false;
                for (leaf.items[0..leaf.n]) |it| {
                    const L = Ctx.itemLen(it);
                    if (!done and pos <= acc + L) {
                        var o: [3]Item = undefined;
                        const k = try t.ctx.insertAt(it, pos - acc, text, &o);
                        @memcpy(tmp[n .. n + k], o[0..k]);
                        n += k;
                        done = true;
                    } else {
                        tmp[n] = it;
                        n += 1;
                    }
                    acc += L;
                }
                if (!done) {
                    std.debug.assert(leaf.n == 0);
                    var o: [3]Item = undefined;
                    const k = try t.ctx.fresh(text, &o);
                    @memcpy(tmp[n .. n + k], o[0..k]);
                    n += k;
                }
                return t.packLeaves(tmp[0..n]);
            }
            const p = innerOf(node);
            var i: usize = 0;
            var acc: u64 = 0;
            while (i + 1 < p.n and pos > acc + p.kb[i]) : (i += 1) acc += p.kb[i];
            const sub = try t.ins(p.kids[i], h - 1, pos - acc, text);
            return t.splice(p, i, i + 1, &.{sub});
        }

        /// p's kids with [from, to) replaced by the nodes of subs.
        fn splice(t: *Self, p: *const Inner, from: usize, to: usize, subs: []const Out) !Out {
            var kids: [2 * B]*anyopaque = undefined;
            var kb: [2 * B]u64 = undefined;
            var kn: [2 * B]u64 = undefined;
            var n: usize = 0;
            for (0..from) |j| {
                kids[n] = p.kids[j];
                kb[n] = p.kb[j];
                kn[n] = p.kn[j];
                n += 1;
            }
            for (subs) |s| for (0..s.n) |j| {
                kids[n] = s.nodes[j];
                kb[n] = s.b[j];
                kn[n] = s.l[j];
                n += 1;
            };
            for (to..p.n) |j| {
                kids[n] = p.kids[j];
                kb[n] = p.kb[j];
                kn[n] = p.kn[j];
                n += 1;
            }
            return t.packInner(kids[0..n], kb[0..n], kn[0..n]);
        }

        /// Delete [a, b) of the subtree at node.
        fn del(t: *Self, node: *anyopaque, h: u32, a: u64, b: u64) !Out {
            std.debug.assert(a < b);
            if (h == 0) {
                const leaf = leafOf(node);
                var tmp: [B + 2]Item = undefined;
                var n: usize = 0;
                var acc: u64 = 0;
                for (leaf.items[0..leaf.n]) |it| {
                    const L = Ctx.itemLen(it);
                    const lo = @max(a, acc);
                    const hi = @min(b, acc + L);
                    if (lo < hi) {
                        var o: [2]Item = undefined;
                        const k = try t.ctx.deleteRange(it, lo - acc, hi - acc, &o);
                        @memcpy(tmp[n .. n + k], o[0..k]);
                        n += k;
                    } else {
                        tmp[n] = it;
                        n += 1;
                    }
                    acc += L;
                }
                return t.packLeaves(tmp[0..n]);
            }
            const p = innerOf(node);
            var subs: [B]Out = undefined;
            var first: ?usize = null;
            var last: usize = 0;
            var ns: usize = 0;
            var acc: u64 = 0;
            for (0..p.n) |i| {
                const lo = @max(a, acc);
                const hi = @min(b, acc + p.kb[i]);
                if (lo < hi) {
                    if (first == null) first = i;
                    last = i;
                    subs[ns] = try t.del(p.kids[i], h - 1, lo - acc, hi - acc);
                    ns += 1;
                }
                acc += p.kb[i];
            }
            return t.splice(p, first.?, last + 1, subs[0..ns]);
        }

        fn rootFrom(t: *Self, o: Out, h: u32) !Version {
            if (o.n == 0) {
                const l = try t.newLeaf();
                l.n = 0;
                return .{ .root = l, .h = 0, .bytes = 0, .nl = 0 };
            }
            if (o.n == 1) {
                var v: Version = .{ .root = o.nodes[0], .h = h, .bytes = o.b[0], .nl = o.l[0] };
                while (v.h > 0 and innerOf(v.root).n == 1) {
                    v.root = innerOf(v.root).kids[0];
                    v.h -= 1;
                }
                return v;
            }
            const r = try t.packInner(o.nodes[0..2], o.b[0..2], o.l[0..2]);
            std.debug.assert(r.n == 1);
            return .{ .root = r.nodes[0], .h = h + 1, .bytes = r.b[0], .nl = r.l[0] };
        }

        fn insert(t: *Self, pos: u64, text: []const u8) !void {
            std.debug.assert(pos <= t.cur.bytes);
            try t.hist.append(t.arena, t.cur);
            const o = try t.ins(t.cur.root, t.cur.h, pos, text);
            t.cur = try t.rootFrom(o, t.cur.h);
        }
        fn delete(t: *Self, pos: u64, n: u64) !void {
            std.debug.assert(pos + n <= t.cur.bytes);
            try t.hist.append(t.arena, t.cur);
            const o = try t.del(t.cur.root, t.cur.h, pos, pos + n);
            t.cur = try t.rootFrom(o, t.cur.h);
        }
        fn undo(t: *Self) !bool {
            t.cur = t.hist.pop() orelse return false;
            return true;
        }
        fn len(t: *const Self) u64 {
            return t.cur.bytes;
        }
        fn lineStart(t: *Self, k: u64) u64 {
            if (k == 0) return 0;
            std.debug.assert(k <= t.cur.nl);
            var node = t.cur.root;
            var h = t.cur.h;
            var base: u64 = 0;
            var rem = k;
            while (h > 0) : (h -= 1) {
                const p = innerOf(node);
                var i: usize = 0;
                while (rem > p.kn[i]) : (i += 1) {
                    rem -= p.kn[i];
                    base += p.kb[i];
                }
                node = p.kids[i];
            }
            const leaf = leafOf(node);
            for (leaf.items[0..leaf.n]) |it| {
                const nl = Ctx.itemNl(it);
                if (rem <= nl) return base + nthNl(t.ctx.slice(it), rem);
                rem -= nl;
                base += Ctx.itemLen(it);
            }
            unreachable;
        }
        fn visitRec(t: *const Self, node: *anyopaque, h: u32, a: u64, b: u64, sum: *u64) void {
            if (h == 0) {
                var acc: u64 = 0;
                for (leafOf(node).items[0..leafOf(node).n]) |it| {
                    const L = Ctx.itemLen(it);
                    const lo = @max(a, acc);
                    const hi = @min(b, acc + L);
                    if (lo < hi) sum.* +%= checksum(t.ctx.slice(it)[lo - acc .. hi - acc]);
                    acc += L;
                }
                return;
            }
            const p = innerOf(node);
            var acc: u64 = 0;
            for (0..p.n) |i| {
                const lo = @max(a, acc);
                const hi = @min(b, acc + p.kb[i]);
                if (lo < hi) t.visitRec(p.kids[i], h - 1, lo - acc, hi - acc, sum);
                acc += p.kb[i];
            }
        }
        /// Reads the bytes in place: the slices point into chunks, the file
        /// mapping or the add buffer. Nothing is copied.
        fn visit(t: *const Self, off: u64, n: u64) u64 {
            var sum: u64 = 0;
            if (n > 0) t.visitRec(t.cur.root, t.cur.h, off, off + n, &sum);
            return sum;
        }
        fn collect(t: *const Self, node: *anyopaque, h: u32, out: *std.ArrayList(u8), gpa: Allocator) !void {
            if (h == 0) {
                for (leafOf(node).items[0..leafOf(node).n]) |it| try out.appendSlice(gpa, t.ctx.slice(it));
                return;
            }
            const p = innerOf(node);
            for (p.kids[0..p.n]) |k| try t.collect(k, h - 1, out, gpa);
        }
        fn build(t: *Self, items: []const Item) !void {
            var level: std.ArrayList(Out) = .empty;
            var i: usize = 0;
            while (i < items.len) : (i += B) {
                try level.append(t.arena, try t.packLeaves(items[i..@min(items.len, i + B)]));
            }
            var h: u32 = 0;
            while (level.items.len > 1) : (h += 1) {
                var next: std.ArrayList(Out) = .empty;
                var j: usize = 0;
                while (j < level.items.len) : (j += B) {
                    var kids: [B]*anyopaque = undefined;
                    var kb: [B]u64 = undefined;
                    var kn: [B]u64 = undefined;
                    const grp = level.items[j..@min(level.items.len, j + B)];
                    for (grp, 0..) |o, x| {
                        kids[x] = o.nodes[0];
                        kb[x] = o.b[0];
                        kn[x] = o.l[0];
                    }
                    try next.append(t.arena, try t.packInner(kids[0..grp.len], kb[0..grp.len], kn[0..grp.len]));
                }
                level = next;
            }
            if (level.items.len == 0) {
                t.cur = try t.rootFrom(.{}, 0);
            } else {
                t.cur = try t.rootFrom(level.items[0], h);
            }
        }
    };
}

// ------------------------------------------------------------ rope leaves

/// Ropey's and crop's leaves: text copied into chunks of at most chunk_cap
/// bytes. Persistent here, so an edit copies its chunk.
const RopeCtx = struct {
    arena: Allocator,
    chunk_bytes: u64 = 0,
    const Chunk = struct { data: [chunk_cap]u8 };
    pub const Item = struct { c: *const Chunk, len: u32, nl: u32 };

    fn itemLen(it: Item) u64 {
        return it.len;
    }
    fn itemNl(it: Item) u64 {
        return it.nl;
    }
    fn slice(_: *const RopeCtx, it: Item) []const u8 {
        return it.c.data[0..it.len];
    }
    fn make(c: *RopeCtx, parts: []const []const u8) !Item {
        const ch = try c.arena.create(Chunk);
        c.chunk_bytes += @sizeOf(Chunk);
        var n: usize = 0;
        for (parts) |p| {
            @memcpy(ch.data[n .. n + p.len], p);
            n += p.len;
        }
        std.debug.assert(n <= chunk_cap);
        return .{ .c = ch, .len = @intCast(n), .nl = @intCast(countNl(ch.data[0..n])) };
    }
    fn fresh(c: *RopeCtx, text: []const u8, out: *[3]Item) !usize {
        out[0] = try c.make(&.{text});
        return 1;
    }
    fn insertAt(c: *RopeCtx, it: Item, off: u64, text: []const u8, out: *[3]Item) !usize {
        const s = it.c.data[0..it.len];
        if (it.len + text.len <= chunk_cap) {
            out[0] = try c.make(&.{ s[0..off], text, s[off..] });
            return 1;
        }
        var tmp: [chunk_cap * 2]u8 = undefined;
        @memcpy(tmp[0..off], s[0..off]);
        @memcpy(tmp[off .. off + text.len], text);
        @memcpy(tmp[off + text.len .. it.len + text.len], s[off..]);
        const total = it.len + text.len;
        const half = total / 2;
        out[0] = try c.make(&.{tmp[0..half]});
        out[1] = try c.make(&.{tmp[half..total]});
        return 2;
    }
    fn deleteRange(c: *RopeCtx, it: Item, a: u64, b: u64, out: *[2]Item) !usize {
        if (a == 0 and b == it.len) return 0;
        const s = it.c.data[0..it.len];
        out[0] = try c.make(&.{ s[0..a], s[b..] });
        return 1;
    }
    fn load(c: *RopeCtx, gpa: Allocator, text: []const u8) ![]Item {
        var items: std.ArrayList(Item) = .empty;
        var i: usize = 0;
        const fill = chunk_cap * 3 / 4;
        while (i < text.len) : (i += fill) {
            try items.append(gpa, try c.make(&.{text[i..@min(text.len, i + fill)]}));
        }
        return items.items;
    }
};

// ------------------------------------------------------------ piece leaves

/// VS Code's piece tree: pieces point into the original file, mapped and
/// never copied, or into an append-only add buffer.
const PieceCtx = struct {
    orig: []const u8,
    add: std.ArrayList(u8),
    gpa: Allocator,
    const add_bit: u64 = 1 << 63;
    pub const Item = struct { off: u64, len: u32, nl: u32 };

    fn itemLen(it: Item) u64 {
        return it.len;
    }
    fn itemNl(it: Item) u64 {
        return it.nl;
    }
    fn slice(c: *const PieceCtx, it: Item) []const u8 {
        if (it.off & add_bit != 0) {
            const o = it.off & ~add_bit;
            return c.add.items[o .. o + it.len];
        }
        return c.orig[it.off .. it.off + it.len];
    }
    fn sub(c: *const PieceCtx, it: Item, a: u64, b: u64) Item {
        const s = c.slice(it)[a..b];
        return .{ .off = it.off + a, .len = @intCast(b - a), .nl = @intCast(countNl(s)) };
    }
    fn append(c: *PieceCtx, text: []const u8) !Item {
        const o = c.add.items.len;
        try c.add.appendSlice(c.gpa, text);
        return .{ .off = o | add_bit, .len = @intCast(text.len), .nl = @intCast(countNl(text)) };
    }
    fn fresh(c: *PieceCtx, text: []const u8, out: *[3]Item) !usize {
        out[0] = try c.append(text);
        return 1;
    }
    fn insertAt(c: *PieceCtx, it: Item, off: u64, text: []const u8, out: *[3]Item) !usize {
        // Typing at the end of the newest piece extends it in place.
        if (off == it.len and it.off & add_bit != 0 and
            (it.off & ~add_bit) + it.len == c.add.items.len)
        {
            try c.add.appendSlice(c.gpa, text);
            out[0] = .{ .off = it.off, .len = it.len + @as(u32, @intCast(text.len)), .nl = it.nl + @as(u32, @intCast(countNl(text))) };
            return 1;
        }
        const p = try c.append(text);
        if (off == 0) {
            out[0] = p;
            out[1] = it;
            return 2;
        }
        if (off == it.len) {
            out[0] = it;
            out[1] = p;
            return 2;
        }
        out[0] = c.sub(it, 0, off);
        out[1] = p;
        out[2] = c.sub(it, off, it.len);
        return 3;
    }
    fn deleteRange(c: *PieceCtx, it: Item, a: u64, b: u64, out: *[2]Item) !usize {
        var n: usize = 0;
        if (a > 0) {
            out[n] = c.sub(it, 0, a);
            n += 1;
        }
        if (b < it.len) {
            out[n] = c.sub(it, b, it.len);
            n += 1;
        }
        return n;
    }
    fn load(c: *PieceCtx, gpa: Allocator) ![]Item {
        var items: std.ArrayList(Item) = .empty;
        var i: usize = 0;
        while (i < c.orig.len) : (i += piece_cut) {
            const e = @min(c.orig.len, i + piece_cut);
            try items.append(gpa, .{ .off = i, .len = @intCast(e - i), .nl = @intCast(countNl(c.orig[i..e])) });
        }
        return items.items;
    }
};

// ------------------------------------------------------------ workload

const Phase = struct { ops: u64 = 0, ns: u64 = 0 };

const Report = struct {
    load_ns: u64 = 0,
    typing: Phase = .{},
    ins: Phase = .{},
    del: Phase = .{},
    line: Phase = .{},
    view: Phase = .{},
    snap: Phase = .{},
    undo: Phase = .{},
    mem_load: u64 = 0,
    mem_end: u64 = 0,
};

fn rss_kb() u64 {
    const ru = std.posix.getrusage(std.posix.rusage.SELF);
    return @intCast(ru.maxrss);
}

fn randText(r: std.Random, buf: []u8) []u8 {
    const n = 1 + r.uintLessThan(usize, buf.len);
    for (buf[0..n]) |*c| c.* = if (r.uintLessThan(u8, 16) == 0) '\n' else 'a' + r.uintLessThan(u8, 26);
    return buf[0..n];
}

/// Runs the phases on any buffer with insert, delete, undo, len, lineStart,
/// visit. ref, when given, is a plain array checked after every phase.
fn run(buf: anytype, gpa: Allocator, ref: ?*std.ArrayList(u8), rep: *Report, scale: u64, contents: anytype) !void {
    var prng = std.Random.DefaultPrng.init(42);
    const r = prng.random();
    var tb: [16]u8 = undefined;
    var timer = try std.time.Timer.start();

    // typing: one byte at a cursor that jumps every 100 keys
    {
        timer.reset();
        var cur: u64 = buf.len() / 2;
        var i: u64 = 0;
        while (i < 10000 / scale) : (i += 1) {
            if (i % 100 == 0) cur = r.uintAtMost(u64, buf.len());
            const c: u8 = if (r.uintLessThan(u8, 40) == 0) '\n' else 'x';
            try buf.insert(cur, &.{c});
            if (ref) |a| try a.insertSlice(gpa, cur, &.{c});
            cur += 1;
            if (timer.read() > phase_budget_ns) break;
        }
        rep.typing = .{ .ops = i, .ns = timer.read() };
    }
    try check(buf, gpa, ref, contents);
    {
        timer.reset();
        var i: u64 = 0;
        while (i < 2000 / scale) : (i += 1) {
            const pos = r.uintAtMost(u64, buf.len());
            const t = randText(r, &tb);
            try buf.insert(pos, t);
            if (ref) |a| try a.insertSlice(gpa, pos, t);
            if (timer.read() > phase_budget_ns) {
                i += 1;
                break;
            }
        }
        rep.ins = .{ .ops = i, .ns = timer.read() };
    }
    try check(buf, gpa, ref, contents);
    {
        timer.reset();
        var i: u64 = 0;
        while (i < 2000 / scale) : (i += 1) {
            const n = 1 + r.uintLessThan(u64, 16);
            const pos = r.uintAtMost(u64, buf.len() - n);
            try buf.delete(pos, n);
            if (ref) |a| a.replaceRangeAssumeCapacity(pos, n, &.{});
            if (timer.read() > phase_budget_ns) {
                i += 1;
                break;
            }
        }
        rep.del = .{ .ops = i, .ns = timer.read() };
    }
    try check(buf, gpa, ref, contents);
    {
        const lines = countLines(buf);
        timer.reset();
        var i: u64 = 0;
        var sink: u64 = 0;
        while (i < 20000 / scale) : (i += 1) {
            const k = r.uintAtMost(u64, lines);
            const off = buf.lineStart(k);
            sink +%= off;
            if (ref) |a| std.debug.assert(off == refLineStart(a.items, k));
            if (timer.read() > phase_budget_ns) {
                i += 1;
                break;
            }
        }
        rep.line = .{ .ops = i, .ns = timer.read() };
        std.mem.doNotOptimizeAway(sink);
    }
    {
        timer.reset();
        var i: u64 = 0;
        var sink: u64 = 0;
        while (i < 20000 / scale) : (i += 1) {
            const n = @min(4096, buf.len());
            const off = r.uintAtMost(u64, buf.len() - n);
            sink +%= buf.visit(off, n);
            if (ref) |a| std.debug.assert(buf.visit(off, n) == checksum(a.items[off .. off + n]));
            if (timer.read() > phase_budget_ns) {
                i += 1;
                break;
            }
        }
        rep.view = .{ .ops = i, .ns = timer.read() };
        std.mem.doNotOptimizeAway(sink);
    }
    rep.mem_end = memOf(buf);
}

fn countLines(buf: anytype) u64 {
    const T = @TypeOf(buf.*);
    if (T == Gap) {
        const h = buf.halves();
        return countNl(h[0]) + countNl(h[1]);
    }
    return buf.cur.nl;
}

fn memOf(buf: anytype) u64 {
    const T = @TypeOf(buf.*);
    if (T == Gap) return buf.memBytes();
    return buf.node_bytes + buf.hist.capacity * @sizeOf(T.Version) + ctxBytes(buf.ctx);
}

fn ctxBytes(c: anytype) u64 {
    const T = @TypeOf(c.*);
    if (T == RopeCtx) return c.chunk_bytes;
    return c.add.capacity;
}

fn refLineStart(s: []const u8, k: u64) u64 {
    if (k == 0) return 0;
    return nthNl(s, k);
}

fn check(buf: anytype, gpa: Allocator, ref: ?*std.ArrayList(u8), contents: anytype) !void {
    const a = ref orelse return;
    const got = try contents(buf, gpa);
    if (!std.mem.eql(u8, got, a.items)) {
        std.debug.print("MISMATCH len {d} vs {d}\n", .{ got.len, a.items.len });
        return error.Mismatch;
    }
}

fn gapContents(g: *Gap, gpa: Allocator) ![]u8 {
    const out = try gpa.alloc(u8, g.len());
    g.snapshot(out);
    return out;
}

fn treeContents(t: anytype, gpa: Allocator) ![]u8 {
    var out: std.ArrayList(u8) = .empty;
    try t.collect(t.cur.root, t.cur.h, &out, gpa);
    return out.items;
}

fn undoAll(buf: anytype, rep: *Report) !void {
    var timer = try std.time.Timer.start();
    var i: u64 = 0;
    while (try buf.undo()) {
        i += 1;
        if (timer.read() > phase_budget_ns) break;
    }
    rep.undo = .{ .ops = i, .ns = timer.read() };
}

fn printReport(ds: []const u8, file: []const u8, rep: Report, verified: bool) void {
    const P = struct {
        fn per(p: Phase) f64 {
            if (p.ops == 0) return 0;
            return @as(f64, @floatFromInt(p.ns)) / @as(f64, @floatFromInt(p.ops));
        }
    };
    std.debug.print(
        "{{:ds \"{s}\" :file \"{s}\" :verified {} :load-ms {d:.2} " ++
            ":typing-ns {d:.0} :typing-ops {d} :ins-ns {d:.0} :ins-ops {d} :del-ns {d:.0} :del-ops {d} " ++
            ":line-ns {d:.0} :line-ops {d} :view-ns {d:.0} :snap-ns {d:.0} :undo-ns {d:.0} :undo-ops {d} " ++
            ":mem-load-mb {d:.2} :mem-end-mb {d:.2} :rss-mb {d:.1}}}\n",
        .{
            ds,                                                    file,                                          verified,
            @as(f64, @floatFromInt(rep.load_ns)) / 1e6,            P.per(rep.typing),                             rep.typing.ops,
            P.per(rep.ins),                                        rep.ins.ops,                                   P.per(rep.del),
            rep.del.ops,                                           P.per(rep.line),                               rep.line.ops,
            P.per(rep.view),                                       P.per(rep.snap),                               P.per(rep.undo),
            rep.undo.ops,                                          @as(f64, @floatFromInt(rep.mem_load)) / 1048576.0, @as(f64, @floatFromInt(rep.mem_end)) / 1048576.0,
            @as(f64, @floatFromInt(rss_kb())) / 1024.0,
        },
    );
}

fn gen(dir: []const u8) !void {
    var d = try std.fs.cwd().makeOpenPath(dir, .{});
    defer d.close();
    const gpa = std.heap.page_allocator;
    var prng = std.Random.DefaultPrng.init(7);
    const r = prng.random();
    const Spec = struct { name: []const u8, size: usize, lines: bool };
    for ([_]Spec{
        .{ .name = "1mb.txt", .size = 1 << 20, .lines = true },
        .{ .name = "100mb.txt", .size = 100 << 20, .lines = true },
        .{ .name = "line10mb.txt", .size = 10 << 20, .lines = false },
    }) |s| {
        const b = try gpa.alloc(u8, s.size);
        defer gpa.free(b);
        var i: usize = 0;
        while (i < s.size) {
            // A code-like line: indent, words, then a newline; mean ~40 bytes.
            const n = @min(s.size - i, r.uintLessThan(usize, 80));
            for (b[i .. i + n], 0..) |*c, j| c.* = if (j % 7 == 6) ' ' else 'a' + r.uintLessThan(u8, 26);
            i += n;
            if (i < s.size) {
                b[i] = if (s.lines) '\n' else ' ';
                i += 1;
            }
        }
        try d.writeFile(.{ .sub_path = s.name, .data = b });
    }
}

pub fn main() !void {
    const gpa = std.heap.page_allocator;
    const args = try std.process.argsAlloc(gpa);
    if (args.len >= 3 and std.mem.eql(u8, args[1], "gen")) return gen(args[2]);
    if (args.len < 3) {
        std.debug.print("usage: bench gen DIR | bench gap|piece|rope FILE [verify]\n", .{});
        return;
    }
    const ds = args[1];
    const path = args[2];
    const verify = args.len > 3 and std.mem.eql(u8, args[3], "verify");
    const file = try std.fs.cwd().openFile(path, .{});
    const size = (try file.stat()).size;
    const mapped = try std.posix.mmap(null, size, std.posix.PROT.READ, .{ .TYPE = .PRIVATE }, file.handle, 0);
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    const arena = arena_state.allocator();
    var rep: Report = .{};
    var ref_store: std.ArrayList(u8) = .empty;
    var ref: ?*std.ArrayList(u8) = null;
    if (verify) {
        try ref_store.ensureTotalCapacity(gpa, size * 2 + 65536);
        try ref_store.appendSlice(gpa, mapped);
        ref = &ref_store;
    }
    const scale: u64 = if (verify) 4 else 1;
    if (verify) phase_budget_ns = std.math.maxInt(u64);
    var timer = try std.time.Timer.start();
    if (std.mem.eql(u8, ds, "gap")) {
        var g = try Gap.init(gpa, mapped);
        rep.load_ns = timer.read();
        rep.mem_load = g.memBytes();
        try run(&g, gpa, ref, &rep, scale, gapContents);
        const snap = try gpa.alloc(u8, g.len());
        timer.reset();
        g.snapshot(snap);
        rep.snap = .{ .ops = 1, .ns = timer.read() };
        try undoAll(&g, &rep);
        if (verify) std.debug.assert(std.mem.eql(u8, try gapContents(&g, gpa), mapped));
    } else if (std.mem.eql(u8, ds, "rope")) {
        var c: RopeCtx = .{ .arena = arena };
        var t: Tree(RopeCtx) = .{ .arena = arena, .ctx = &c, .cur = undefined };
        try t.build(try c.load(arena, mapped));
        rep.load_ns = timer.read();
        rep.mem_load = memOf(&t);
        try run(&t, gpa, ref, &rep, scale, treeContents);
        timer.reset();
        const v = t.cur;
        std.mem.doNotOptimizeAway(v);
        rep.snap = .{ .ops = 1, .ns = timer.read() };
        try undoAll(&t, &rep);
        if (verify) std.debug.assert(std.mem.eql(u8, try treeContents(&t, gpa), mapped));
    } else {
        var c: PieceCtx = .{ .orig = mapped, .add = .empty, .gpa = gpa };
        try c.add.ensureTotalCapacity(gpa, 1 << 20);
        var t: Tree(PieceCtx) = .{ .arena = arena, .ctx = &c, .cur = undefined };
        try t.build(try c.load(arena));
        rep.load_ns = timer.read();
        rep.mem_load = memOf(&t);
        try run(&t, gpa, ref, &rep, scale, treeContents);
        timer.reset();
        const v = t.cur;
        std.mem.doNotOptimizeAway(v);
        rep.snap = .{ .ops = 1, .ns = timer.read() };
        try undoAll(&t, &rep);
        if (verify) std.debug.assert(std.mem.eql(u8, try treeContents(&t, gpa), mapped));
    }
    printReport(ds, std.fs.path.basename(path), rep, verify);
}
