//! The persistent piece tree. Text is a
//! sequence of pieces, each a run of bytes in a block that never changes:
//! block 0 is the file as read, later blocks are the append-only add buffer.
//! Pieces sit in the leaves of a B+ tree whose nodes hold, per child, the
//! sums of bytes, newlines and UTF-16 code units. Nodes are immutable and
//! reference counted: an edit copies the path it walks, so every older
//! root stays a valid version (undo and snapshots cost a pointer).
//!
//! Limits (TIGER_STYLE): a piece is at most piece_bytes_max long, a node
//! has at most fanout children, the tree is at most depth_max deep.
const std = @import("std");
const test_seed = @import("test_seed.zig");
const assert = std.debug.assert;

pub const fanout = 32;
pub const fanout_min = fanout / 4;
pub const depth_max = 8;
/// Pieces are cut at this size, so splitting one scans at most this many
/// bytes to count its newlines and UTF-16 units.
pub const piece_bytes_max = 4096;
pub const block_bytes_min = 64 * 1024;
pub const blocks_max = 1 << 16;

pub const Sum = struct {
    bytes: u64 = 0,
    nl: u64 = 0,
    u16s: u64 = 0,

    pub fn add(a: Sum, b: Sum) Sum {
        return .{ .bytes = a.bytes + b.bytes, .nl = a.nl + b.nl, .u16s = a.u16s + b.u16s };
    }
    pub fn sub(a: Sum, b: Sum) Sum {
        return .{ .bytes = a.bytes - b.bytes, .nl = a.nl - b.nl, .u16s = a.u16s - b.u16s };
    }
};

pub const Piece = struct {
    block: u32,
    start: u32,
    len: u32,
    nl: u32,
    u16s: u32,

    pub fn sum(p: Piece) Sum {
        return .{ .bytes = p.len, .nl = p.nl, .u16s = p.u16s };
    }
};

/// Counts of a run of UTF-8: newlines and UTF-16 code units. A UTF-16
/// unit starts at every byte that is not a continuation byte, and a
/// four-byte sequence (lead byte 0xF0 and up) takes two.
pub fn count(bytes: []const u8) struct { nl: u32, u16s: u32 } {
    assert(bytes.len <= std.math.maxInt(u32));
    const V = @Vector(16, u8);
    var nl: u32 = 0;
    var u16s: u32 = 0;
    var i: usize = 0;
    // Per-lane counters, summed across the lanes once per 255 blocks: a
    // horizontal add per block cost more than the compares.
    while (i + 16 <= bytes.len) {
        var a_nl: V = @splat(0);
        var a_u: @Vector(16, u16) = @splat(0);
        var k: usize = 0;
        while (k < 255 and i + 16 <= bytes.len) : ({
            k += 1;
            i += 16;
        }) {
            const v: V = bytes[i..][0..16].*;
            a_nl += @intFromBool(v == @as(V, @splat('\n')));
            const lead: V = @intFromBool((v & @as(V, @splat(0xC0))) != @as(V, @splat(0x80)));
            const four: V = @intFromBool(v >= @as(V, @splat(0xF0)));
            a_u += @as(@Vector(16, u16), lead + four);
        }
        nl += @reduce(.Add, @as(@Vector(16, u32), a_nl));
        u16s += @reduce(.Add, @as(@Vector(16, u32), a_u));
    }
    while (i < bytes.len) : (i += 1) {
        const c = bytes[i];
        nl += @intFromBool(c == '\n');
        u16s += @intFromBool(c & 0xC0 != 0x80);
        u16s += @intFromBool(c >= 0xF0);
    }
    return .{ .nl = nl, .u16s = u16s };
}

pub const Node = struct {
    rc: u32,
    leaf: bool,
    n: u8,
    sums: [fanout]Sum,
    kids: union {
        pieces: [fanout]Piece,
        nodes: [fanout]*Node,
    },
    /// The pool's free list.
    next: ?*Node,

    pub fn total(node: *const Node) Sum {
        var s = Sum{};
        for (node.sums[0..node.n]) |c| s = s.add(c);
        return s;
    }
};

/// Nodes come from a free list over whole pages, so an edit's few node
/// copies cost no malloc and memory is counted exactly.
pub const Pool = struct {
    free: ?*Node = null,
    live: usize = 0,
    reserved: usize = 0,

    pub fn get(pool: *Pool) !*Node {
        if (pool.free == null) {
            const chunk = 64;
            const mem = try std.heap.page_allocator.alloc(Node, chunk);
            for (mem) |*m| {
                m.next = pool.free;
                pool.free = m;
            }
            pool.reserved += chunk;
        }
        const node = pool.free.?;
        pool.free = node.next;
        pool.live += 1;
        node.* = .{ .rc = 1, .leaf = true, .n = 0, .sums = undefined, .kids = .{ .pieces = undefined }, .next = null };
        return node;
    }

    fn put(pool: *Pool, node: *Node) void {
        assert(node.rc == 0);
        node.next = pool.free;
        pool.free = node;
        pool.live -= 1;
    }

    pub fn retain(_: *Pool, node: *Node) *Node {
        assert(node.rc > 0);
        node.rc += 1;
        return node;
    }

    /// Drops one reference; a node that reaches zero releases its children.
    /// Iterative, with an explicit stack bounded by the tree's shape.
    pub fn release(pool: *Pool, root: *Node) void {
        var stack: [depth_max * fanout + 1]*Node = undefined;
        var top: usize = 0;
        stack[top] = root;
        top += 1;
        while (top > 0) {
            top -= 1;
            const node = stack[top];
            assert(node.rc > 0);
            node.rc -= 1;
            if (node.rc > 0) continue;
            if (!node.leaf) {
                for (node.kids.nodes[0..node.n]) |kid| {
                    assert(top < stack.len);
                    stack[top] = kid;
                    top += 1;
                }
            }
            pool.put(node);
        }
    }

    pub fn bytes(pool: *const Pool) usize {
        return pool.reserved * @sizeOf(Node);
    }
};

/// The blocks pieces point into. Block 0 is the original file (possibly
/// empty); the rest is the add buffer, where only the last block grows.
pub const Store = struct {
    blocks: std.ArrayList([]u8) = .empty,
    /// Bytes used of the last add block.
    used: usize = 0,
    original_owned: bool = false,
    add_bytes: usize = 0,

    pub fn init(original: []u8, owned: bool) !Store {
        var s = Store{};
        try s.blocks.append(std.heap.page_allocator, original);
        s.original_owned = owned;
        return s;
    }

    pub fn deinit(s: *Store) void {
        for (s.blocks.items, 0..) |b, i| {
            if (i == 0 and !s.original_owned) continue;
            if (b.len > 0) std.heap.page_allocator.free(b);
        }
        s.blocks.deinit(std.heap.page_allocator);
    }

    pub fn slice(s: *const Store, p: Piece) []const u8 {
        return s.blocks.items[p.block][p.start..][0..p.len];
    }

    /// Appends bytes to the add buffer and returns where they went. Never
    /// moves earlier bytes: a full block is left and a new one started.
    pub fn append(s: *Store, text: []const u8) !struct { block: u32, start: u32 } {
        assert(text.len <= piece_bytes_max);
        const last = s.blocks.items.len - 1;
        if (last == 0 or s.used + text.len > s.blocks.items[last].len) {
            assert(s.blocks.items.len < blocks_max);
            const b = try std.heap.page_allocator.alloc(u8, block_bytes_min);
            try s.blocks.append(std.heap.page_allocator, b);
            s.used = 0;
        }
        const bi = s.blocks.items.len - 1;
        @memcpy(s.blocks.items[bi][s.used..][0..text.len], text);
        const start = s.used;
        s.used += text.len;
        s.add_bytes += text.len;
        return .{ .block = @intCast(bi), .start = @intCast(start) };
    }

    /// Whether p ends exactly where the add buffer will write next n
    /// bytes, so typing them after it can grow p instead of adding a piece.
    /// Not when they do not fit: append would start a new block.
    pub fn atTail(s: *const Store, p: Piece, n: usize) bool {
        const last = s.blocks.items.len - 1;
        return p.block == last and p.block != 0 and p.start + p.len == s.used and s.used + n <= s.blocks.items[last].len;
    }
};

pub fn makePiece(s: *const Store, block: u32, start: u32, len: u32) Piece {
    const c = count(s.blocks.items[block][start..][0..len]);
    return .{ .block = block, .start = start, .len = len, .nl = c.nl, .u16s = c.u16s };
}

fn subPiece(s: *const Store, p: Piece, from: u32, to: u32) Piece {
    assert(from <= to and to <= p.len);
    return makePiece(s, p.block, p.start + from, to - from);
}

/// How many of rem entries a bulk-built node takes: three quarters full,
/// so the first edits do not split, and no last node is left nearly empty.
fn chunkSize(rem: usize) usize {
    const fill = fanout * 3 / 4;
    if (rem <= fill) return rem;
    if (rem < 2 * fill) return rem / 2;
    return fill;
}

/// One version of a text: a root and the store and pool it lives in.
pub const Tree = struct {
    pool: *Pool,
    store: *Store,

    pub fn empty(t: Tree) !*Node {
        return t.pool.get();
    }

    /// A tree over pieces, built bottom up in one pass.
    pub fn build(t: Tree, pieces: []const Piece) !*Node {
        if (pieces.len == 0) return t.empty();
        var level: std.ArrayList(*Node) = .empty;
        defer level.deinit(std.heap.page_allocator);
        var i: usize = 0;
        while (i < pieces.len) {
            const take = chunkSize(pieces.len - i);
            const node = try t.pool.get();
            node.leaf = true;
            node.kids = .{ .pieces = undefined };
            node.n = @intCast(take);
            for (0..take) |k| {
                node.kids.pieces[k] = pieces[i + k];
                node.sums[k] = pieces[i + k].sum();
            }
            try level.append(std.heap.page_allocator, node);
            i += take;
        }
        var depth: usize = 1;
        while (level.items.len > 1) : (depth += 1) {
            assert(depth < depth_max);
            var next: std.ArrayList(*Node) = .empty;
            var j: usize = 0;
            while (j < level.items.len) {
                const take = chunkSize(level.items.len - j);
                const node = try t.pool.get();
                node.leaf = false;
                node.kids = .{ .nodes = undefined };
                node.n = @intCast(take);
                for (0..take) |k| {
                    node.kids.nodes[k] = level.items[j + k];
                    node.sums[k] = level.items[j + k].total();
                }
                try next.append(std.heap.page_allocator, node);
                j += take;
            }
            level.deinit(std.heap.page_allocator);
            level = next;
        }
        return level.items[0];
    }

    /// Cuts bytes into pieces of the original block (block 0) and builds.
    pub fn fromOriginal(t: Tree) !*Node {
        const orig = t.store.blocks.items[0];
        var pieces: std.ArrayList(Piece) = .empty;
        defer pieces.deinit(std.heap.page_allocator);
        var at: usize = 0;
        while (at < orig.len) {
            const len = @min(piece_bytes_max, orig.len - at);
            try pieces.append(std.heap.page_allocator, makePiece(t.store, 0, @intCast(at), @intCast(len)));
            at += len;
        }
        return t.build(pieces.items);
    }

    /// Inserts text at byte pos: a new root; root itself is unchanged.
    pub fn insert(t: Tree, root: *Node, pos: u64, text: []const u8) !*Node {
        var r = t.pool.retain(root);
        var at = pos;
        var rest = text;
        while (rest.len > 0) {
            // Grow the piece ending at pos when it ends at the add buffer's
            // tail: typing makes no new pieces.
            const n = @min(rest.len, piece_bytes_max);
            const r2 = try t.insertPiece(r, at, rest[0..n]);
            t.pool.release(r);
            r = r2;
            at += n;
            rest = rest[n..];
        }
        return r;
    }

    fn insertPiece(t: Tree, root: *Node, pos: u64, text: []const u8) !*Node {
        assert(pos <= root.total().bytes);
        var out: [2]*Node = undefined;
        const k = try t.insertRec(root, pos, text, &out, 0);
        if (k == 1) return out[0];
        const top = try t.pool.get();
        top.leaf = false;
        top.kids = .{ .nodes = undefined };
        top.n = 2;
        top.kids.nodes[0] = out[0];
        top.kids.nodes[1] = out[1];
        top.sums[0] = out[0].total();
        top.sums[1] = out[1].total();
        return top;
    }

    /// The copy of node with text inserted, as one node or two after a
    /// split; how many.
    fn insertRec(t: Tree, node: *Node, pos: u64, text: []const u8, out: *[2]*Node, depth: usize) !usize {
        assert(depth < depth_max);
        if (node.leaf) {
            var buf: [fanout + 2]Piece = undefined;
            var m: usize = 0;
            var acc: u64 = 0;
            var done = false;
            for (node.kids.pieces[0..node.n]) |p| {
                if (!done and pos <= acc + p.len) {
                    const off: u32 = @intCast(pos - acc);
                    if (off == p.len and t.store.atTail(p, text.len) and p.len + text.len <= piece_bytes_max) {
                        const w = try t.store.append(text);
                        assert(w.start == p.start + p.len);
                        const c = count(text);
                        buf[m] = .{ .block = p.block, .start = p.start, .len = p.len + @as(u32, @intCast(text.len)), .nl = p.nl + c.nl, .u16s = p.u16s + c.u16s };
                        m += 1;
                    } else {
                        const w = try t.store.append(text);
                        const np = makePiece(t.store, w.block, w.start, @intCast(text.len));
                        if (off > 0) {
                            buf[m] = subPiece(t.store, p, 0, off);
                            m += 1;
                        }
                        buf[m] = np;
                        m += 1;
                        if (off < p.len) {
                            buf[m] = subPiece(t.store, p, off, p.len);
                            m += 1;
                        }
                    }
                    done = true;
                } else {
                    buf[m] = p;
                    m += 1;
                }
                acc += p.len;
            }
            if (!done) {
                assert(pos == acc);
                const w = try t.store.append(text);
                buf[m] = makePiece(t.store, w.block, w.start, @intCast(text.len));
                m += 1;
            }
            return t.leaves(buf[0..m], out);
        }
        var acc: u64 = 0;
        var i: usize = 0;
        while (i + 1 < node.n and pos > acc + node.sums[i].bytes) : (i += 1) acc += node.sums[i].bytes;
        var sub: [2]*Node = undefined;
        const k = try t.insertRec(node.kids.nodes[i], pos - acc, text, &sub, depth + 1);
        var kids: [fanout + 1]*Node = undefined;
        var m: usize = 0;
        for (node.kids.nodes[0..node.n], 0..) |kid, j| {
            if (j == i) {
                for (sub[0..k]) |s| {
                    kids[m] = s;
                    m += 1;
                }
            } else {
                kids[m] = t.pool.retain(kid);
                m += 1;
            }
        }
        return t.inners(kids[0..m], out);
    }

    fn leaves(t: Tree, ps: []const Piece, out: *[2]*Node) !usize {
        assert(ps.len <= 2 * fanout);
        const parts: usize = if (ps.len > fanout) 2 else 1;
        const half = if (parts == 2) ps.len / 2 else ps.len;
        var start: usize = 0;
        for (0..parts) |pi| {
            const end = if (pi + 1 == parts) ps.len else half;
            const node = try t.pool.get();
            node.leaf = true;
            node.kids = .{ .pieces = undefined };
            node.n = @intCast(end - start);
            for (ps[start..end], 0..) |p, k| {
                node.kids.pieces[k] = p;
                node.sums[k] = p.sum();
            }
            out[pi] = node;
            start = end;
        }
        return parts;
    }

    fn inners(t: Tree, ks: []const *Node, out: *[2]*Node) !usize {
        assert(ks.len <= 2 * fanout);
        const parts: usize = if (ks.len > fanout) 2 else 1;
        const half = if (parts == 2) ks.len / 2 else ks.len;
        var start: usize = 0;
        for (0..parts) |pi| {
            const end = if (pi + 1 == parts) ks.len else half;
            const node = try t.pool.get();
            node.leaf = false;
            node.kids = .{ .nodes = undefined };
            node.n = @intCast(end - start);
            for (ks[start..end], 0..) |kid, k| {
                node.kids.nodes[k] = kid;
                node.sums[k] = kid.total();
            }
            out[pi] = node;
            start = end;
        }
        return parts;
    }

    /// Deletes len bytes at pos: a new root, rebalanced so no node below
    /// the root has fewer than fanout_min children.
    pub fn delete(t: Tree, root: *Node, pos: u64, len: u64) !*Node {
        const total = root.total().bytes;
        assert(pos + len <= total);
        if (len == 0) return t.pool.retain(root);
        var out: [2]*Node = undefined;
        const k = try t.deleteRec(root, pos, pos + len, &out, 0);
        if (k == 0) return t.empty();
        var r = if (k == 2) try t.wrap(&out) else out[0];
        // A root with one inner child is replaced by the child.
        while (!r.leaf and r.n == 1) {
            const kid = t.pool.retain(r.kids.nodes[0]);
            t.pool.release(r);
            r = kid;
        }
        return r;
    }

    /// The copy of node without bytes [from, to) of it, as zero, one or
    /// two nodes of node's height; how many.
    fn deleteRec(t: Tree, node: *Node, from: u64, to: u64, out: *[2]*Node, depth: usize) !usize {
        assert(depth < depth_max);
        if (node.leaf) {
            var buf: [fanout + 1]Piece = undefined;
            var m: usize = 0;
            var acc: u64 = 0;
            for (node.kids.pieces[0..node.n]) |p| {
                const a = acc;
                const b = acc + p.len;
                acc = b;
                if (b <= from or a >= to) {
                    buf[m] = p;
                    m += 1;
                    continue;
                }
                if (a < from) {
                    buf[m] = subPiece(t.store, p, 0, @intCast(from - a));
                    m += 1;
                }
                if (b > to) {
                    buf[m] = subPiece(t.store, p, @intCast(to - a), p.len);
                    m += 1;
                }
            }
            if (m == 0) return 0;
            return t.leaves(buf[0..m], out);
        }
        var kids: [fanout + 2]*Node = undefined;
        var m: usize = 0;
        var acc: u64 = 0;
        for (node.kids.nodes[0..node.n], 0..) |kid, j| {
            const a = acc;
            const b = acc + node.sums[j].bytes;
            acc = b;
            if (b <= from or a >= to) {
                kids[m] = t.pool.retain(kid);
                m += 1;
                continue;
            }
            const lo = if (from > a) from - a else 0;
            const hi = @min(to, b) - a;
            var sub: [2]*Node = undefined;
            const k = try t.deleteRec(kid, lo, hi, &sub, depth + 1);
            for (sub[0..k]) |s| {
                kids[m] = s;
                m += 1;
            }
        }
        if (m == 0) return 0;
        try t.rebalance(&kids, &m);
        return t.inners(kids[0..m], out);
    }

    fn wrap(t: Tree, out: *[2]*Node) !*Node {
        const top = try t.pool.get();
        top.leaf = false;
        top.kids = .{ .nodes = undefined };
        top.n = 2;
        top.kids.nodes[0] = out[0];
        top.kids.nodes[1] = out[1];
        top.sums[0] = out[0].total();
        top.sums[1] = out[1].total();
        return top;
    }

    /// Merges each child that has fewer than fanout_min entries with a
    /// neighbour of the same kind, splitting the result again if it is too
    /// big. Children of mixed depth cannot appear: a subtree that lost
    /// levels is lifted by the root collapse only.
    fn rebalance(t: Tree, kids: *[fanout + 2]*Node, m: *usize) !void {
        var i: usize = 0;
        while (i < m.* and m.* > 1) {
            const kid = kids[i];
            if (kid.n >= fanout_min) {
                i += 1;
                continue;
            }
            const j = if (i + 1 < m.*) i + 1 else i - 1;
            const a = @min(i, j);
            const b = @max(i, j);
            if (kids[a].leaf != kids[b].leaf) {
                i += 1;
                continue;
            }
            var out: [2]*Node = undefined;
            var k: usize = undefined;
            if (kids[a].leaf) {
                var ps: [2 * fanout]Piece = undefined;
                var n: usize = 0;
                for ([_]*Node{ kids[a], kids[b] }) |src| {
                    for (src.kids.pieces[0..src.n]) |p| {
                        ps[n] = p;
                        n += 1;
                    }
                }
                k = try t.leaves(ps[0..n], &out);
            } else {
                var ns: [2 * fanout]*Node = undefined;
                var n: usize = 0;
                for ([_]*Node{ kids[a], kids[b] }) |src| {
                    for (src.kids.nodes[0..src.n]) |c| {
                        ns[n] = t.pool.retain(c);
                        n += 1;
                    }
                }
                k = try t.inners(ns[0..n], &out);
            }
            t.pool.release(kids[a]);
            t.pool.release(kids[b]);
            kids[a] = out[0];
            if (k == 2) {
                kids[b] = out[1];
                i = b + 1;
            } else {
                std.mem.copyForwards(*Node, kids[b .. m.* - 1], kids[b + 1 .. m.*]);
                m.* -= 1;
                i = a;
                if (kids[a].n >= fanout_min) i = a + 1;
            }
        }
    }

    pub fn length(_: Tree, root: *const Node) u64 {
        return root.total().bytes;
    }

    pub fn lineCount(_: Tree, root: *const Node) u64 {
        return root.total().nl + 1;
    }

    /// The piece holding byte pos (the last piece when pos is the end),
    /// with its first byte's offset and the sums before it.
    pub fn pieceAt(t: Tree, root: *const Node, pos: u64) ?struct { slice: []const u8, start: u64, before: Sum } {
        var node = root;
        var before = Sum{};
        var depth: usize = 0;
        while (true) : (depth += 1) {
            assert(depth < depth_max);
            if (node.n == 0) return null;
            var i: usize = 0;
            while (i + 1 < node.n and pos >= before.bytes + node.sums[i].bytes) : (i += 1) before = before.add(node.sums[i]);
            if (node.leaf) {
                const p = node.kids.pieces[i];
                return .{ .slice = t.store.slice(p), .start = before.bytes, .before = before };
            }
            node = node.kids.nodes[i];
        }
    }

    /// Byte offset where line k (from 0) starts; the length when k is past
    /// the last line.
    pub fn lineStart(t: Tree, root: *const Node, k: u64) u64 {
        if (k == 0) return 0;
        const total = root.total();
        if (k > total.nl) return total.bytes;
        var node = root;
        var before = Sum{};
        var depth: usize = 0;
        while (true) : (depth += 1) {
            assert(depth < depth_max);
            var i: usize = 0;
            // The child that holds newline number k (from 1).
            while (i + 1 < node.n and before.nl + node.sums[i].nl < k) : (i += 1) before = before.add(node.sums[i]);
            if (node.leaf) {
                const bytes = t.store.slice(node.kids.pieces[i]);
                var need = k - before.nl;
                // 16 bytes at a time: skip a block holding fewer newlines
                // than still needed, else drop need-1 set bits and take the next.
                const V = @Vector(16, u8);
                var at: usize = 0;
                while (at + 16 <= bytes.len) : (at += 16) {
                    const m: u16 = @bitCast(bytes[at..][0..16].* == @as(V, @splat('\n')));
                    const c = @popCount(m);
                    if (c >= need) {
                        var mm = m;
                        while (need > 1) : (need -= 1) mm &= mm - 1;
                        return before.bytes + at + @ctz(mm) + 1;
                    }
                    need -= c;
                }
                for (bytes[at..], at..) |c, off| {
                    if (c == '\n') {
                        need -= 1;
                        if (need == 0) return before.bytes + off + 1;
                    }
                }
                unreachable;
            }
            node = node.kids.nodes[i];
        }
    }

    /// The line (from 0) that byte pos is on.
    pub fn lineOf(t: Tree, root: *const Node, pos: u64) u64 {
        const at = t.pieceAt(root, pos) orelse return 0;
        const off: usize = @intCast(@min(pos - at.start, at.slice.len));
        return at.before.nl + count(at.slice[0..off]).nl;
    }

    /// UTF-16 units before byte pos.
    pub fn u16Of(t: Tree, root: *const Node, pos: u64) u64 {
        const at = t.pieceAt(root, pos) orelse return 0;
        const off: usize = @intCast(@min(pos - at.start, at.slice.len));
        return at.before.u16s + count(at.slice[0..off]).u16s;
    }

    /// Copies bytes [from, to) into out; how many.
    pub fn read(t: Tree, root: *const Node, from: u64, out: []u8) usize {
        var at = from;
        var n: usize = 0;
        const total = root.total().bytes;
        while (n < out.len and at < total) {
            const p = t.pieceAt(root, at).?;
            const off: usize = @intCast(at - p.start);
            const take = @min(out.len - n, p.slice.len - off);
            @memcpy(out[n..][0..take], p.slice[off..][0..take]);
            n += take;
            at += take;
        }
        return n;
    }

    /// Every piece's bytes in order, for save and for the test oracle.
    pub fn each(t: Tree, root: *const Node, ctx: anytype, f: fn (@TypeOf(ctx), []const u8) anyerror!void) !void {
        var stack: [depth_max]struct { node: *const Node, i: usize } = undefined;
        var top: usize = 1;
        stack[0] = .{ .node = root, .i = 0 };
        while (top > 0) {
            const fr = &stack[top - 1];
            if (fr.i >= fr.node.n) {
                top -= 1;
                continue;
            }
            const i = fr.i;
            fr.i += 1;
            if (fr.node.leaf) {
                try f(ctx, t.store.slice(fr.node.kids.pieces[i]));
            } else {
                assert(top < depth_max);
                stack[top] = .{ .node = fr.node.kids.nodes[i], .i = 0 };
                top += 1;
            }
        }
    }

    /// The height of root's leaves, checking they are all at one depth and
    /// every node below the root has at least fanout_min entries when its
    /// parent has more than one child.
    pub fn height(t: Tree, root: *const Node, depth: usize) !usize {
        if (depth >= depth_max) return error.TooDeep;
        if (root.leaf) return 1;
        var h: ?usize = null;
        for (root.kids.nodes[0..root.n]) |kid| {
            if (root.n > 1 and kid.n < fanout_min and !kid.leaf) return error.Underfull;
            const kh = try t.height(kid, depth + 1);
            if (h != null and h.? != kh) return error.Uneven;
            h = kh;
        }
        return h.? + 1;
    }

    /// Recomputes every count from the bytes and checks the shape: the
    /// pair assertion for tests (TIGER_STYLE).
    pub fn check(t: Tree, root: *const Node, is_root: bool, depth: usize) !Sum {
        if (depth >= depth_max) return error.TooDeep;
        if (!is_root and root.n < 1) return error.EmptyNode;
        var s = Sum{};
        for (0..root.n) |i| {
            const c = if (root.leaf) blk: {
                const p = root.kids.pieces[i];
                if (p.len == 0) return error.EmptyPiece;
                const k = count(t.store.slice(p));
                if (k.nl != p.nl or k.u16s != p.u16s) return error.BadPieceCount;
                break :blk p.sum();
            } else try t.check(root.kids.nodes[i], false, depth + 1);
            if (c.bytes != root.sums[i].bytes or c.nl != root.sums[i].nl or c.u16s != root.sums[i].u16s) return error.BadSum;
            s = s.add(c);
        }
        return s;
    }
};

// Tests: the tree against a plain array (the spike's oracle), with
// rebalancing and versions.
const testing = std.testing;

fn collect(t: Tree, root: *const Node, out: *std.ArrayList(u8)) !void {
    const Ctx = struct {
        out: *std.ArrayList(u8),
        fn f(c: @This(), s: []const u8) !void {
            try c.out.appendSlice(testing.allocator, s);
        }
    };
    out.clearRetainingCapacity();
    try t.each(root, Ctx{ .out = out }, Ctx.f);
}

test "count matches a scalar loop" {
    const s = "a\nb\u{1F600}\nc\u{e9}............................\n";
    const c = count(s);
    try testing.expectEqual(@as(u32, 3), c.nl);
    var u: u32 = 0;
    var it = (try std.unicode.Utf8View.init(s)).iterator();
    while (it.nextCodepoint()) |cp| u += if (cp >= 0x10000) 2 else 1;
    try testing.expectEqual(u, c.u16s);
}

test "count and lineStart match scalar loops on large random text" {
    const seed = test_seed.get(392);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const buf = try testing.allocator.alloc(u8, 200_000);
    defer testing.allocator.free(buf);
    for (0..20) |round| {
        // round 0 is all newlines, so every lane counter fills to its limit
        const alpha = if (round == 0) "\n" else "ab\n\n\xf0\x9f\x98\x80\xc3\xa9\x80\xff\x00";
        const n = r.uintAtMost(usize, buf.len);
        for (buf[0..n]) |*c| c.* = alpha[r.uintLessThan(usize, alpha.len)];
        const s = buf[0..n];
        var nl: u32 = 0;
        var u: u32 = 0;
        for (s) |c| {
            nl += @intFromBool(c == '\n');
            u += @intFromBool(c & 0xC0 != 0x80);
            u += @intFromBool(c >= 0xF0);
        }
        const got = count(s);
        try testing.expectEqual(nl, got.nl);
        try testing.expectEqual(u, got.u16s);

        var pool = Pool{};
        var store = try Store.init(s, false);
        defer store.deinit();
        const t = Tree{ .pool = &pool, .store = &store };
        const root = try t.fromOriginal();
        defer pool.release(root);
        var k: u64 = 1;
        for (s, 0..) |c, i| if (c == '\n') {
            try testing.expectEqual(@as(u64, i + 1), t.lineStart(root, k));
            k += 1;
        };
    }
}

test "random edits match a plain array, every version kept" {
    const seed = test_seed.get(42);
    errdefer test_seed.report(seed);
    var pool = Pool{};
    var orig_text = "hello\nworld\nthis is a file\n".*;
    var store = try Store.init(&orig_text, false);
    defer store.deinit();
    const t = Tree{ .pool = &pool, .store = &store };
    var root = try t.fromOriginal();
    var model: std.ArrayList(u8) = .empty;
    defer model.deinit(testing.allocator);
    try model.appendSlice(testing.allocator, &orig_text);
    var got: std.ArrayList(u8) = .empty;
    defer got.deinit(testing.allocator);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var versions: std.ArrayList(*Node) = .empty;
    defer versions.deinit(testing.allocator);
    var texts: std.ArrayList([]u8) = .empty;
    defer {
        for (texts.items) |x| testing.allocator.free(x);
        texts.deinit(testing.allocator);
    }
    const tokens = [_][]const u8{ "a", "b", "\n", "\xc3\xa9", "\xe6\x97\xa5", "\xf0\x9f\x98\x80", "\x00", "xyz" };
    const steps = test_seed.scale(1500);
    for (0..steps) |step| {
        const len = model.items.len;
        if (r.boolean() or len == 0) {
            const pos = r.uintAtMost(usize, len);
            var ins: std.ArrayList(u8) = .empty;
            defer ins.deinit(testing.allocator);
            const ntoks = r.uintAtMost(usize, @as(usize, if (step % 97 == 0) 20 else 4));
            for (0..ntoks) |_| try ins.appendSlice(testing.allocator, tokens[r.uintLessThan(usize, tokens.len)]);
            const nr = try t.insert(root, pos, ins.items);
            try versions.append(testing.allocator, root);
            root = nr;
            try model.insertSlice(testing.allocator, pos, ins.items);
        } else {
            const pos = r.uintLessThan(usize, len);
            const n = r.uintAtMost(usize, @min(len - pos, @as(usize, if (step % 50 == 0) 300 else 5)));
            const nr = try t.delete(root, pos, n);
            try versions.append(testing.allocator, root);
            root = nr;
            model.replaceRangeAssumeCapacity(pos, n, &.{});
        }
        try texts.append(testing.allocator, try testing.allocator.dupe(u8, model.items));
        _ = try t.check(root, true, 0);
        _ = try t.height(root, 0);
        try collect(t, root, &got);
        try testing.expectEqualStrings(model.items, got.items);
        const lines = std.mem.count(u8, model.items, "\n");
        try testing.expectEqual(@as(u64, lines + 1), t.lineCount(root));
        const k = r.uintAtMost(usize, lines);
        var want: usize = 0;
        var seen: usize = 0;
        for (model.items, 0..) |c, i| {
            if (seen == k) break;
            if (c == '\n') {
                seen += 1;
                want = i + 1;
            }
        }
        try testing.expectEqual(@as(u64, want), t.lineStart(root, k));
        if (model.items.len > 0) {
            const p = r.uintAtMost(usize, model.items.len);
            try testing.expectEqual(@as(u64, std.mem.count(u8, model.items[0..p], "\n")), t.lineOf(root, p));
            // Check u16Of against scalar count(model[0..p]).u16s
            try testing.expectEqual(@as(u64, count(model.items[0..p]).u16s), t.u16Of(root, p));
            // Check random-slice read
            const from = r.uintAtMost(usize, model.items.len);
            const want_len = r.uintAtMost(usize, 64);
            var slice_buf: [64]u8 = undefined;
            const nread = t.read(root, from, slice_buf[0..want_len]);
            const exp_len = @min(want_len, model.items.len - from);
            try testing.expectEqual(exp_len, nread);
            try testing.expectEqualStrings(model.items[from .. from + exp_len], slice_buf[0..nread]);
        }
    }
    // Older versions are intact, including version 0 (the original text).
    for (versions.items, 0..) |v, i| {
        try collect(t, v, &got);
        const want_text = if (i == 0) &orig_text else texts.items[i - 1];
        try testing.expectEqualStrings(want_text, got.items);
    }
    for (versions.items) |v| pool.release(v);
    pool.release(root);
    try testing.expectEqual(@as(usize, 0), pool.live);
}

test "large original splits and rebalances" {
    const seed = test_seed.get(7);
    errdefer test_seed.report(seed);
    var pool = Pool{};
    const big = try testing.allocator.alloc(u8, 1 << 20);
    defer testing.allocator.free(big);
    for (big, 0..) |*c, i| c.* = if (i % 41 == 40) '\n' else @as(u8, 'a') + @as(u8, @intCast(i % 26));
    var store = try Store.init(big, false);
    defer store.deinit();
    const t = Tree{ .pool = &pool, .store = &store };
    var root = try t.fromOriginal();
    var model: std.ArrayList(u8) = .empty;
    defer model.deinit(testing.allocator);
    try model.appendSlice(testing.allocator, big);
    var len: u64 = big.len;
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    while (len > 1000) {
        const pos = r.uintLessThan(u64, len - 500);
        const nr = try t.delete(root, pos, 500);
        pool.release(root);
        root = nr;
        model.replaceRangeAssumeCapacity(@intCast(pos), 500, &.{});
        len -= 500;
        _ = try t.check(root, true, 0);
        _ = try t.height(root, 0);
    }
    try testing.expectEqual(len, t.length(root));
    var got: std.ArrayList(u8) = .empty;
    defer got.deinit(testing.allocator);
    try collect(t, root, &got);
    try testing.expectEqualStrings(model.items, got.items);
    const want_lines = std.mem.count(u8, model.items, "\n") + 1;
    try testing.expectEqual(@as(u64, want_lines), t.lineCount(root));
    pool.release(root);
    try testing.expectEqual(@as(usize, 0), pool.live);
}

test "typing on across the end of an add block keeps every byte" {
    // Typing grows the piece that ends at the add buffer's tail in place.
    // When the text does not fit in the block, append starts a new
    // one, so that piece cannot grow: Bombadil hit this as a panic.
    const seed = test_seed.get(265);
    errdefer test_seed.report(seed);
    var pool = Pool{};
    var orig_text = "start\n".*;
    var store = try Store.init(&orig_text, false);
    defer store.deinit();
    const t = Tree{ .pool = &pool, .store = &store };
    var root = try t.fromOriginal();
    var model: std.ArrayList(u8) = .empty;
    defer model.deinit(testing.allocator);
    try model.appendSlice(testing.allocator, &orig_text);
    var got: std.ArrayList(u8) = .empty;
    defer got.deinit(testing.allocator);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var at: usize = model.items.len;
    var buf: [700]u8 = undefined;
    while (store.add_bytes < 4 * block_bytes_min) {
        // Mostly typing on where the last insert ended, sometimes elsewhere.
        if (r.uintLessThan(u8, 8) == 0) at = r.uintAtMost(usize, model.items.len);
        const n = 1 + r.uintLessThan(usize, buf.len);
        for (buf[0..n]) |*c| c.* = 'a' + r.uintLessThan(u8, 26);
        const nr = try t.insert(root, at, buf[0..n]);
        pool.release(root);
        root = nr;
        try model.insertSlice(testing.allocator, at, buf[0..n]);
        at += n;
        _ = try t.check(root, true, 0);
        try collect(t, root, &got);
        try testing.expectEqualStrings(model.items, got.items);
    }
    pool.release(root);
    try testing.expectEqual(@as(usize, 0), pool.live);
}
