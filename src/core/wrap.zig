//! Soft wrap: a line drawn as visual rows
//! no wider than the window's text area, broken after the last blank that
//! fits, as Emacs's visual-line-mode, or at the cell when one word is wider
//! than the row. Display only: the text never changes.
//!
//! A line is laid out in blocks of "block" bytes, each edge a forced row
//! break, so the row holding any position is found by reading one block:
//! j, k and drawing stay inside the keystroke budget on a line of any
//! length, and the layout depends on nothing but the text, the width and
//! the tabstop. Lines under a block, nearly all, are one block.
const std = @import("std");
const text = @import("text.zig");
const Buffer = @import("buffer.zig").Buffer;
const fold = @import("fold.zig");

pub const block: u64 = 16 * 1024;

const Char = struct { cp: u21, len: usize };

fn decode(s: []const u8, i: usize) Char {
    const n: usize = text.seqLen(s[i]);
    if (n == 1 or i + n > s.len) return .{ .cp = s[i], .len = 1 };
    const cp = std.unicode.utf8Decode(s[i .. i + n]) catch return .{ .cp = s[i], .len = 1 };
    return .{ .cp = cp, .len = n };
}

/// Bytes a mode hides when drawing (bit 4, as draw.zig's hl_buf: Org's
/// link markup) take no cells.
fn hidden_at(hide: []const u8, i: usize) bool {
    return i < hide.len and hide[i] & 4 != 0;
}

fn blank(cp: u21) bool {
    return cp == ' ' or cp == '\t';
}

/// Where the row that starts at s[from] ends: the index the next row
/// starts at, or s.len when the rest fits. Columns count from the row's
/// start, as draw.zig draws it. A blank that would cross the edge stays
/// on this row, hanging past it unseen, as Emacs leaves it.
pub fn rowEnd(s: []const u8, hide: []const u8, from: usize, width: u64, ts: u64) usize {
    const wd = @max(width, 1);
    var i = from;
    var col: u64 = 0;
    var brk: usize = from;
    while (i < s.len) {
        const c = decode(s, i);
        if (hidden_at(hide, i)) {
            i += c.len;
            continue;
        }
        const cw = text.drawCells(c.cp, col, ts);
        if (col + cw > wd and i > from) {
            if (blank(c.cp)) return i + c.len;
            return if (brk > from) brk else i;
        }
        col += cw;
        i += c.len;
        if (blank(c.cp)) brk = i;
    }
    return s.len;
}

/// A cursor over the visual rows of a buffer: the current row and the
/// block holding it. Moving costs a block read at most.
pub const Rows = struct {
    b: *const Buffer,
    width: u64,
    ts: u64,
    a: std.mem.Allocator,
    /// Lines folds hide: next and prev step over them.
    hidden: []const fold.Range = &.{},
    line: u64 = 0,
    ls: u64 = 0,
    nul: u64 = 0,
    k: u64 = 0,
    /// The block [bs, be) of line: its bytes and its rows' starts.
    bs: u64 = 0,
    be: u64 = 0,
    bytes: std.ArrayList(u8) = .empty,
    starts: std.ArrayList(u64) = .empty,
    i: usize = 0,
    /// Marks what drawing hides on a line (org.concealLinks), so rows are
    /// laid out by what shows; not on line reveal, where drawing shows it
    /// all. Applied to lines of one block, as drawing applies it to lines
    /// it lexes.
    conceal: ?*const fn ([]const u8, []u8) void = null,
    reveal: u64 = std.math.maxInt(u64),
    hide: std.ArrayList(u8) = .empty,

    pub fn init(a: std.mem.Allocator, b: *const Buffer, width: u64, ts: u64) Rows {
        return .{ .a = a, .b = b, .width = @max(width, 1), .ts = ts };
    }

    pub fn deinit(r: *Rows) void {
        r.bytes.deinit(r.a);
        r.starts.deinit(r.a);
        r.hide.deinit(r.a);
    }

    /// Reuses r's memory for another buffer or width.
    pub fn reset(r: *Rows, b: *const Buffer, width: u64, ts: u64) void {
        r.b = b;
        r.hidden = &.{};
        r.conceal = null;
        r.reveal = std.math.maxInt(u64);
        r.width = @max(width, 1);
        r.ts = ts;
    }

    fn blockStart(r: *const Rows, k: u64) u64 {
        var p = r.ls + k * block;
        if (p >= r.nul) return r.nul;
        var guard: u8 = 0;
        while (p < r.nul and guard < 3 and r.b.byteAt(p) & 0xC0 == 0x80) : (guard += 1) p += 1;
        return p;
    }

    fn blockOf(r: *const Rows, pos: u64) u64 {
        var k = (@max(pos, r.ls) - r.ls) / block;
        while (k > 0 and (r.blockStart(k) > pos or r.blockStart(k) >= r.nul)) k -= 1;
        return k;
    }

    fn load(r: *Rows, line: u64, k: u64) !void {
        r.line = line;
        r.ls = text.start(r.b, line);
        r.nul = text.nul(r.b, line);
        r.k = k;
        r.bs = r.blockStart(k);
        r.be = if (r.ls + (k + 1) * block >= r.nul) r.nul else r.blockStart(k + 1);
        const n: usize = @intCast(r.be - r.bs);
        try r.bytes.resize(r.a, n);
        const s = r.b.read(r.bs, r.bytes.items[0..n]);
        r.hide.clearRetainingCapacity();
        if (r.conceal) |f| if (line != r.reveal and r.bs == r.ls and r.be == r.nul) {
            try r.hide.resize(r.a, n);
            @memset(r.hide.items, 0);
            f(s, r.hide.items);
        };
        r.starts.clearRetainingCapacity();
        var at_: usize = 0;
        while (true) {
            try r.starts.append(r.a, r.bs + at_);
            const e = rowEnd(s, r.hide.items, at_, r.width, r.ts);
            if (e >= s.len) break;
            at_ = e;
        }
    }

    /// Moves to the row holding pos (a line's NUL is on its last row).
    pub fn at(r: *Rows, pos: u64) !void {
        const p = @min(pos, r.b.len());
        const line = text.lineOf(r.b, p);
        r.line = line;
        r.ls = text.start(r.b, line);
        r.nul = text.nul(r.b, line);
        try r.load(line, r.blockOf(@min(p, r.nul)));
        r.i = 0;
        while (r.i + 1 < r.starts.items.len and r.starts.items[r.i + 1] <= p) r.i += 1;
    }

    pub fn start(r: *const Rows) u64 {
        return r.starts.items[r.i];
    }

    /// Where the next row starts; on a line's last row, its NUL, which
    /// the row also holds.
    pub fn end(r: *const Rows) u64 {
        return if (r.i + 1 < r.starts.items.len) r.starts.items[r.i + 1] else r.be;
    }

    pub fn firstOfLine(r: *const Rows) bool {
        return r.start() == r.ls;
    }

    pub fn lastOfLine(r: *const Rows) bool {
        return r.i + 1 == r.starts.items.len and r.be == r.nul;
    }

    /// Whether pos is drawn on this row.
    pub fn holds(r: *const Rows, pos: u64) bool {
        return pos >= r.start() and (pos < r.end() or (r.lastOfLine() and pos == r.nul));
    }

    /// The current row's bytes.
    pub fn bytesOf(r: *const Rows) []const u8 {
        return r.bytes.items[@intCast(r.start() - r.bs)..@intCast(r.end() - r.bs)];
    }

    /// The hidden marks of the current row's bytes, or none.
    fn hideOf(r: *const Rows) []const u8 {
        if (r.hide.items.len == 0) return &.{};
        return r.hide.items[@intCast(r.start() - r.bs)..@intCast(r.end() - r.bs)];
    }

    pub fn next(r: *Rows) !bool {
        if (r.i + 1 < r.starts.items.len) {
            r.i += 1;
            return true;
        }
        if (r.be < r.nul) {
            try r.load(r.line, r.k + 1);
        } else {
            const nl = fold.next(r.hidden, r.line);
            if (nl > text.lastLine(r.b)) return false;
            try r.load(nl, 0);
        }
        r.i = 0;
        return true;
    }

    pub fn prev(r: *Rows) !bool {
        if (r.i > 0) {
            r.i -= 1;
            return true;
        }
        if (r.k > 0) {
            try r.load(r.line, r.k - 1);
        } else if (r.line > 0) {
            const pl = fold.prev(r.hidden, r.line);
            if (pl == r.line) return false;
            try r.at(text.nul(r.b, pl));
        } else return false;
        r.i = r.starts.items.len - 1;
        return true;
    }

    /// The display column of pos on the current row.
    pub fn colOf(r: *const Rows, pos: u64) u64 {
        const s = r.bytesOf();
        const hide = r.hideOf();
        const n: usize = @intCast(@min(pos -| r.start(), s.len));
        var i: usize = 0;
        var col: u64 = 0;
        while (i < n) {
            const c = decode(s, i);
            if (!hidden_at(hide, i)) col += text.drawCells(c.cp, col, r.ts);
            i += c.len;
        }
        return col;
    }

    /// The position on the current row nearest display column want: on
    /// its last character at most, or the NUL of an empty line, or the
    /// NUL itself when past_end (Insert mode, Visual mode after $).
    pub fn atCol(r: *const Rows, want: u64, past_end: bool) u64 {
        const s = r.bytesOf();
        const hide = r.hideOf();
        var i: usize = 0;
        var col: u64 = 0;
        var last: usize = 0;
        while (i < s.len) {
            const c = decode(s, i);
            if (hidden_at(hide, i)) {
                i += c.len;
                continue;
            }
            const cw = text.drawCells(c.cp, col, r.ts);
            if (col + cw > want) return r.start() + i;
            last = i;
            col += cw;
            i += c.len;
        }
        if (s.len == 0) return r.start();
        if (r.lastOfLine() and past_end) return r.nul;
        return r.start() + last;
    }
};

const piece = @import("piece.zig");
const test_seed = @import("test_seed.zig");
const testing = std.testing;

test "property: Rows partitions every visible line, next/prev are exact inverses (with folds), and colOf/atCol roundtrip" {
    const a = testing.allocator;
    const seed = test_seed.get(515);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const rnd = prng.random();
    const toks = [_][]const u8{ "a", "word", " ", "\t", "\n", "\xc3\xa9", "\xe6\x97\xa5", "\xf0\x9f\x98\x80", "longword12345" };
    const tabstops = [_]u64{ 1, 2, 4, 8 };
    const trials = test_seed.scale(150);

    const Span = struct { line: u64, start: u64, end: u64 };
    var doc: std.ArrayList(u8) = .empty;
    defer doc.deinit(a);
    var fwd: std.ArrayList(Span) = .empty;
    defer fwd.deinit(a);
    var bwd: std.ArrayList(Span) = .empty;
    defer bwd.deinit(a);
    var reassembled: std.ArrayList(u8) = .empty;
    defer reassembled.deinit(a);
    var hidden_list: std.ArrayList(fold.Range) = .empty;
    defer hidden_list.deinit(a);

    for (0..trials) |trial| {
        doc.clearRetainingCapacity();
        const nt = 1 + rnd.uintLessThan(usize, 60);
        for (0..nt) |_| try doc.appendSlice(a, toks[rnd.uintLessThan(usize, toks.len)]);
        var pool = piece.Pool{};
        const b = try Buffer.initBytes(&pool, doc.items, false);
        defer b.deinit();

        const width = 1 + rnd.uintLessThan(u64, 20);
        const ts = tabstops[rnd.uintLessThan(usize, tabstops.len)];
        const nlines = text.lines(b);

        // Build random normalized hidden ranges (sometimes hiding line 0, leaving at least 1 visible line).
        hidden_list.clearRetainingCapacity();
        if (nlines > 1 and rnd.boolean()) {
            const nfolds = 1 + rnd.uintLessThan(usize, 3);
            for (0..nfolds) |_| {
                const f0 = if (trial % 3 == 0) @as(u64, 0) else rnd.uintLessThan(u64, nlines);
                const f1 = f0 + rnd.uintLessThan(u64, @min(nlines - f0, 3));
                try hidden_list.append(a, .{ .a = f0, .z = f1 });
            }
            fold.normalize(&hidden_list);
        }
        // Find first visible line (if all lines ended up hidden, clear folds).
        var first_vis: ?u64 = null;
        for (0..nlines) |ln| {
            if (fold.at(hidden_list.items, ln) == null) {
                first_vis = ln;
                break;
            }
        }
        if (first_vis == null) {
            hidden_list.clearRetainingCapacity();
            first_vis = 0;
        }

        var rows = Rows.init(a, b, width, ts);
        defer rows.deinit();
        rows.hidden = hidden_list.items;

        // 1. Forward walk from first visible line -> records every visual row; verify partition per line.
        fwd.clearRetainingCapacity();
        try rows.at(text.start(b, first_vis.?));
        var cur_line: u64 = rows.line;
        reassembled.clearRetainingCapacity();
        while (true) {
            try testing.expect(fold.at(hidden_list.items, rows.line) == null);
            if (rows.line != cur_line) {
                const want = try text.dupe(a, b, text.start(b, cur_line), text.nul(b, cur_line));
                defer a.free(want);
                try testing.expectEqualStrings(want, reassembled.items);
                reassembled.clearRetainingCapacity();
                cur_line = rows.line;
            }
            try reassembled.appendSlice(a, rows.bytesOf());
            try fwd.append(a, .{ .line = rows.line, .start = rows.start(), .end = rows.end() });

            // colOf / atCol roundtrip on this row
            const s = rows.bytesOf();
            var off: usize = 0;
            while (off < s.len) {
                const pos = rows.start() + off;
                try testing.expect(rows.holds(pos));
                const col = rows.colOf(pos);
                try testing.expectEqual(pos, rows.atCol(col, false));
                off += text.decodeAt(s, off).len;
            }
            if (rows.lastOfLine()) {
                try testing.expect(rows.holds(rows.nul));
                try testing.expectEqual(rows.nul, rows.atCol(100_000, true));
            }
            if (!try rows.next()) break;
        }
        // Check last visited line's reassembled bytes
        {
            const want = try text.dupe(a, b, text.start(b, cur_line), text.nul(b, cur_line));
            defer a.free(want);
            try testing.expectEqualStrings(want, reassembled.items);
        }

        // 2. Backward walk via prev() must visit the exact reverse of fwd!
        bwd.clearRetainingCapacity();
        while (true) {
            try bwd.append(a, .{ .line = rows.line, .start = rows.start(), .end = rows.end() });
            if (!try rows.prev()) break;
        }
        std.mem.reverse(Span, bwd.items);
        try testing.expectEqualSlices(Span, fwd.items, bwd.items);

        // 3. Random r.at(pos) lands on a row holding pos.
        for (0..8) |_| {
            const p = rnd.uintAtMost(u64, b.len());
            try rows.at(p);
            const ln = text.lineOf(b, p);
            try testing.expectEqual(ln, rows.line);
            if (p <= rows.nul) try testing.expect(rows.holds(p));
        }
    }
}

test "scale probe: wrap.block (16 KiB) UTF-8 multi-byte boundaries never split codepoints" {
    const a = testing.allocator;
    // Construct a single line > 3 * block filled with 3-byte (日) and 4-byte (😀) UTF-8 so
    // block boundaries (16384, 32768, 49152) fall mid-codepoint.
    var line: std.ArrayList(u8) = .empty;
    defer line.deinit(a);
    const pat = "\xe6\x97\xa5\xf0\x9f\x98\x80x"; // 3 + 4 + 1 = 8 bytes (and shift by 1 at start!)
    try line.append(a, 'Z'); // offset by 1 so 16384 falls inside a multi-byte sequence
    while (line.items.len < block * 3 + 500) try line.appendSlice(a, pat);

    var pool = piece.Pool{};
    const b = try Buffer.initBytes(&pool, line.items, false);
    defer b.deinit();

    var rows = Rows.init(a, b, 40, 8);
    defer rows.deinit();
    try rows.at(0);
    var reassembled: std.ArrayList(u8) = .empty;
    defer reassembled.deinit(a);
    var count_rows: usize = 0;
    while (true) {
        const s = rows.bytesOf();
        // Every row slice must be valid UTF-8 (no split code points at block boundaries!)
        try testing.expect(std.unicode.utf8ValidateSlice(s));
        try reassembled.appendSlice(a, s);
        count_rows += 1;
        if (!try rows.next()) break;
    }
    try testing.expectEqualStrings(line.items, reassembled.items);
    // Walk back to start via prev() and verify exact row count.
    var back_rows: usize = 1;
    while (try rows.prev()) back_rows += 1;
    try testing.expectEqual(count_rows, back_rows);
    try testing.expectEqual(@as(u64, 0), rows.start());
    // Probe r.at() directly at every block edge +/- 4 bytes.
    for ([_]u64{ block, block * 2, block * 3 }) |edge| {
        var delta: i64 = -4;
        while (delta <= 4) : (delta += 1) {
            const p: u64 = @intCast(@as(i64, @intCast(edge)) + delta);
            try rows.at(p);
            try testing.expect(rows.holds(p));
            try testing.expect(std.unicode.utf8ValidateSlice(rows.bytesOf()));
        }
    }
}

fn spans(b: *const Buffer, width: u64) ![]const u8 {
    var r = Rows.init(testing.allocator, b, width, 8);
    defer r.deinit();
    var out: std.ArrayList(u8) = .empty;
    try r.at(0);
    while (true) {
        try out.appendSlice(testing.allocator, r.bytesOf());
        try out.append(testing.allocator, '|');
        if (!try r.next()) break;
    }
    return out.toOwnedSlice(testing.allocator);
}

test "rows break after the last blank that fits, a long word at the cell" {
    var pool = piece.Pool{};
    var t = "the quick brown fox\nabcdefghij\n\nab cd\n".*;
    const b = try Buffer.initBytes(&pool, &t, false);
    defer b.deinit();
    const got = try spans(b, 10);
    defer testing.allocator.free(got);
    try testing.expectEqualStrings("the quick |brown fox|abcdefghij||ab cd|", got);
    const narrow = try spans(b, 4);
    defer testing.allocator.free(narrow);
    try testing.expectEqualStrings("the |quic|k |brow|n |fox|abcd|efgh|ij||ab |cd|", narrow);
}

test "rows move both ways across lines and find the row of a position" {
    var pool = piece.Pool{};
    var t = "aaa bbb ccc\nxy\n".*;
    const b = try Buffer.initBytes(&pool, &t, false);
    defer b.deinit();
    var r = Rows.init(testing.allocator, b, 4, 8);
    defer r.deinit();
    try r.at(9); // the second c
    try testing.expectEqual(@as(u64, 8), r.start());
    try testing.expectEqual(@as(u64, 1), r.colOf(9));
    try testing.expect(r.lastOfLine());
    try testing.expect(r.holds(11)); // the NUL
    try testing.expect(try r.next());
    try testing.expectEqualStrings("xy", r.bytesOf());
    try testing.expectEqual(@as(u64, 13), r.atCol(5, false));
    try testing.expect(!try r.next());
    try testing.expect(try r.prev());
    try testing.expectEqual(@as(u64, 8), r.start());
    try testing.expect(try r.prev());
    try testing.expectEqualStrings("bbb ", r.bytesOf());
    try testing.expectEqual(@as(u64, 6), r.atCol(2, false));
    try testing.expectEqual(@as(u64, 7), r.atCol(9, false));
}

test "a line past a block breaks at the block edge and is read a block at a time" {
    var pool = piece.Pool{};
    const n: usize = block * 3 + 100;
    const t = try testing.allocator.alloc(u8, n);
    defer testing.allocator.free(t);
    @memset(t, 'x');
    const b = try Buffer.initBytes(&pool, t, false);
    defer b.deinit();
    var r = Rows.init(testing.allocator, b, 80, 8);
    defer r.deinit();
    try r.at(n - 1);
    try testing.expect(r.lastOfLine());
    try testing.expectEqual(@as(u64, block * 3), r.bs);
    try testing.expectEqual(@as(usize, 100), r.bytes.items.len);
    try r.at(block * 2 + 5);
    try testing.expectEqual(@as(u64, block * 2), r.start());
    try testing.expect(try r.prev());
    try testing.expectEqual(@as(u64, block * 2 - (block % 80)), r.start());
}
