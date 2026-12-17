//! Avy jumps, as Doom with evil-snipe off binds them on s and S
//! (evil-avy-goto-char-2-below and -above, desktop/configs/doom/
//! keybindings.el): two characters, then a home-row label drawn at each
//! visible match; typing a label lands there. Pure over a buffer and a
//! view, so the engine, the drawing and the tests share one definition of
//! a candidate and of the labels.
const std = @import("std");
const test_seed = @import("../core/test_seed.zig");
const text = @import("../core/text.zig");
const Buffer = @import("../core/buffer.zig").Buffer;
const folds = @import("../core/fold.zig");
const wrap = @import("../core/wrap.zig");

/// avy-keys' default, in avy's order.
pub const label_keys = "asdfghjkl";
/// Nine keys reach 9^8 matches in 8 keys; a screen holds under 9^6.
pub const depth_max = 8;

/// What a window draws: text rows from line top, display columns from
/// left (bytes on a line longer than text.long_line_bytes, as draw.zig).
/// Lines in hidden are folded away and take no row. With wrap,
/// rows are visual rows (core/wrap.zig) from the one at byte skip of line
/// top, and left is 0.
pub const View = struct { top: u64, rows: u64, left: u64, cols: u64, tabstop: u64, hidden: []const folds.Range = &.{}, wrap: bool = false, skip: u64 = 0 };

/// A match: where it starts, and the cell it is drawn at in the view.
pub const Cand = struct { pos: u64, row: u32, col: u32 };

/// A label: indices into label_keys, the first key first.
pub const Label = struct {
    k: [depth_max]u8 = undefined,
    n: u8 = 0,

    fn with(l: Label, key: u8) Label {
        var r = l;
        r.k[r.n] = key;
        r.n += 1;
        return r;
    }

    /// Whether l starts with prefix p.
    pub fn startsWith(l: Label, p: Label) bool {
        return l.n >= p.n and std.mem.eql(u8, l.k[0..p.n], p.k[0..p.n]);
    }
};

/// avy-case-fold-search is t: matches ignore case (ASCII and Latin-1 here).
fn fold(c: u21) u21 {
    if (c >= 'A' and c <= 'Z') return c + 32;
    if (c >= 0xC0 and c <= 0xDE and c != 0xD7) return c + 32;
    return c;
}

/// The visible matches of c1 followed by c2: from the cursor to the
/// view's end (s), or from its start to the cursor, ending at or before it
/// (S), in buffer order. A match counts when its first character is drawn;
/// a newline counts when its line's end is on screen. Reads only what the
/// view shows, so the cost is the screen's, not the file's.
pub fn candidates(b: *const Buffer, view: View, cursor: u64, c1: u21, c2: u21, back: bool, out: *std.ArrayList(Cand), scratch: *std.ArrayList(u8), a: std.mem.Allocator) !void {
    out.clearRetainingCapacity();
    const f1 = fold(c1);
    const f2 = fold(c2);
    if (view.wrap) return candidatesWrapped(b, view, cursor, f1, f2, back, out, a);
    const nlines = text.lines(b);
    var row: u64 = 0;
    var l: u64 = view.top;
    while (row < view.rows and l < nlines) : ({
        row += 1;
        l = folds.next(view.hidden, l);
    }) {
        const ls = text.start(b, l);
        const llen = text.lineLen(b, l);
        if (!back and ls + llen < cursor) continue;
        if (back and ls >= cursor) break;
        const long = llen > text.long_line_bytes;
        const from: u64 = if (long) @min(view.left, llen) else 0;
        const n = @min(llen - from, if (long) view.cols * 4 + 8 else llen);
        try scratch.resize(a, n);
        const s = b.read(ls + from, scratch.items[0..n]);
        // The line's newline, when it has one and the read reached it.
        const nl = from + s.len == llen and ls + llen < b.len();
        var col: u64 = if (long) view.left else 0;
        var i: usize = 0;
        while (i <= s.len) {
            if (col >= view.left + view.cols) break;
            const at_end = i == s.len;
            if (at_end and !nl) break;
            const ch = if (at_end) Char{ .cp = '\n', .len = 1 } else decode(s, i);
            if (col >= view.left and fold(ch.cp) == f1) {
                const nxt = i + ch.len;
                const second: ?Char = if (nxt < s.len) decode(s, nxt) else if (nxt == s.len and nl) Char{ .cp = '\n', .len = 1 } else if (at_end) firstOfNext(b, ls + llen + 1) else null;
                if (second) |c| if (fold(c.cp) == f2) {
                    const pos = ls + from + i;
                    const end = pos + ch.len + c.len;
                    if ((!back and pos >= cursor) or (back and end <= cursor)) {
                        try out.append(a, .{ .pos = pos, .row = @intCast(row), .col = @intCast(col - view.left) });
                    }
                };
            }
            if (at_end) break;
            col += text.drawCells(ch.cp, col, view.tabstop);
            i += ch.len;
        }
    }
}

/// candidates over visual rows: a row's characters from column 0, a
/// line's newline on its last row.
fn candidatesWrapped(b: *const Buffer, view: View, cursor: u64, f1: u21, f2: u21, back: bool, out: *std.ArrayList(Cand), a: std.mem.Allocator) !void {
    var r = wrap.Rows.init(a, b, view.cols, view.tabstop);
    defer r.deinit();
    r.hidden = view.hidden;
    const top = @min(view.top, text.lastLine(b));
    try r.at(@min(text.start(b, top) + view.skip, text.nul(b, top)));
    var row: u64 = 0;
    while (row < view.rows) : (row += 1) {
        if (back and r.start() >= cursor) break;
        if (back or r.end() >= cursor) {
            const s = r.bytesOf();
            const nl = r.lastOfLine() and r.nul < b.len();
            var col: u64 = 0;
            var i: usize = 0;
            while (i <= s.len and col < view.cols) {
                const at_end = i == s.len;
                if (at_end and !nl) break;
                const ch = if (at_end) Char{ .cp = '\n', .len = 1 } else decode(s, i);
                if (fold(ch.cp) == f1) {
                    const pos = r.start() + i;
                    const second: ?Char = if (at_end) firstOfNext(b, pos + 1) else if (pos + ch.len < r.nul) firstOfNext(b, pos + ch.len) else if (pos + ch.len < b.len()) Char{ .cp = '\n', .len = 1 } else null;
                    if (second) |c| if (fold(c.cp) == f2) {
                        const end = pos + ch.len + c.len;
                        if ((!back and pos >= cursor) or (back and end <= cursor)) {
                            try out.append(a, .{ .pos = pos, .row = @intCast(row), .col = @intCast(col) });
                        }
                    };
                }
                if (at_end) break;
                col += text.drawCells(ch.cp, col, view.tabstop);
                i += ch.len;
            }
        }
        if (!try r.next()) break;
    }
}

const Char = struct { cp: u21, len: usize };

fn decode(s: []const u8, i: usize) Char {
    const n: usize = text.seqLen(s[i]);
    if (n == 1 or i + n > s.len) return .{ .cp = s[i], .len = 1 };
    const cp = std.unicode.utf8Decode(s[i .. i + n]) catch return .{ .cp = s[i], .len = 1 };
    return .{ .cp = cp, .len = n };
}

/// The character at pos, the start of the line after a newline.
fn firstOfNext(b: *const Buffer, pos: u64) ?Char {
    if (pos >= b.len()) return null;
    const c = text.charAt(b, pos);
    return .{ .cp = c.cp, .len = c.len };
}

/// avy-subdiv: n leaves spread over k keys, as evenly as a tree of
/// minimal depth allows.
fn subdiv(n: usize, k: usize, out: []usize) []usize {
    var x1: usize = 1;
    var x2: usize = k;
    while (x2 <= n / k) {
        x1 = x2;
        x2 *= k;
    }
    const n2 = (n - x2) / (x2 - x1);
    const n1 = k - n2 - 1;
    var i: usize = 0;
    while (i < n1) : (i += 1) out[i] = x1;
    out[i] = n - n1 * x1 - n2 * x2;
    i += 1;
    while (i < k) : (i += 1) out[i] = x2;
    return out[0..k];
}

/// avy-tree's labels for n candidates in order, into out[0..n].
pub fn labels(out: []Label) void {
    tree(out, .{});
}

fn tree(ls: []Label, prefix: Label) void {
    const k = label_keys.len;
    if (ls.len < k) {
        for (ls, 0..) |*l, i| l.* = prefix.with(@intCast(i));
        return;
    }
    var sizes: [label_keys.len]usize = undefined;
    var at: usize = 0;
    for (subdiv(ls.len, k, &sizes), 0..) |s, i| {
        const p = prefix.with(@intCast(i));
        if (s == 1) ls[at] = p else tree(ls[at .. at + s], p);
        at += s;
    }
}

pub const Step = union(enum) { narrowed, land: usize, miss };

/// Key c typed with typed already chosen: lands on the candidate whose
/// label it completes, narrows to the labels it continues, or misses.
pub fn step(ls: []const Label, typed: *Label, c: u21) Step {
    const idx = std.mem.indexOfScalar(u8, label_keys, if (c < 128) @intCast(c) else 0) orelse return .miss;
    if (typed.n >= depth_max) return .miss;
    const p = typed.with(@intCast(idx));
    var any = false;
    for (ls, 0..) |l, i| if (l.startsWith(p)) {
        if (l.n == p.n) return .{ .land = i };
        any = true;
    };
    if (!any) return .miss;
    typed.* = p;
    return .narrowed;
}

// Tests: the label tree against avy's own output, and properties of
// candidates and labels over random buffers and views.

const Editor = @import("../editor.zig").Editor;
const gpa = std.heap.page_allocator;

test "labels: avy-tree's paths, as Emacs prints them" {
    // emacs --batch: avy-traverse over (avy-tree (number-sequence 1 n) avy-keys).
    const cases = [_]struct { n: usize, want: []const u8 }{
        .{ .n = 3, .want = "a s d" },
        .{ .n = 9, .want = "a s d f g h j k l" },
        .{ .n = 10, .want = "a s d f g h j k la ls" },
        .{ .n = 12, .want = "a s d f g h j k la ls ld lf" },
        .{ .n = 20, .want = "a s d f g h j ka ks kd kf la ls ld lf lg lh lj lk ll" },
        .{ .n = 81, .want = "aa as ad af ag ah aj ak al sa ss sd sf sg sh sj sk sl da ds dd df dg dh dj dk dl fa fs fd ff fg fh fj fk fl ga gs gd gf gg gh gj gk gl ha hs hd hf hg hh hj hk hl ja js jd jf jg jh jj jk jl ka ks kd kf kg kh kj kk kl la ls ld lf lg lh lj lk ll" },
        .{ .n = 82, .want = "aa as ad af ag ah aj ak al sa ss sd sf sg sh sj sk sl da ds dd df dg dh dj dk dl fa fs fd ff fg fh fj fk fl ga gs gd gf gg gh gj gk gl ha hs hd hf hg hh hj hk hl ja js jd jf jg jh jj jk jl ka ks kd kf kg kh kj kk kl la ls ld lf lg lh lj lk lla lls" },
    };
    var ls: [100]Label = undefined;
    var got: std.ArrayList(u8) = .empty;
    defer got.deinit(gpa);
    for (cases) |c| {
        labels(ls[0..c.n]);
        got.clearRetainingCapacity();
        for (ls[0..c.n], 0..) |l, i| {
            if (i > 0) try got.append(gpa, ' ');
            for (l.k[0..l.n]) |x| try got.append(gpa, label_keys[x]);
        }
        try std.testing.expectEqualStrings(c.want, got.items);
    }
}

fn bufferOf(ed: *Editor, contents: []const u8) !*Buffer {
    const h = try ed.scratch("jump.txt", contents);
    return ed.buffer(h).?;
}

test "candidates: below, above, case, newline, what shows" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const b = try bufferOf(ed, "ab xAB ab\nzab\n\tab\n");
    var out: std.ArrayList(Cand) = .empty;
    defer out.deinit(gpa);
    var sc: std.ArrayList(u8) = .empty;
    defer sc.deinit(gpa);
    const all: View = .{ .top = 0, .rows = 10, .left = 0, .cols = 80, .tabstop = 8 };
    // Below from 0 includes the match under the cursor; AB matches ab.
    try candidates(b, all, 0, 'a', 'b', false, &out, &sc, gpa);
    try std.testing.expectEqual(@as(usize, 5), out.items.len);
    try std.testing.expectEqual(@as(u64, 4), out.items[1].pos);
    // The tab draws 8 columns, so its ab is at column 8.
    try std.testing.expectEqual(@as(u32, 8), out.items[4].col);
    try std.testing.expectEqual(@as(u32, 2), out.items[4].row);
    // Above from 7 (the ab at 7 ends at 9, past it): 0 and 4 only.
    try candidates(b, all, 7, 'A', 'b', true, &out, &sc, gpa);
    try std.testing.expectEqual(@as(usize, 2), out.items.len);
    // b then newline, and the newline then z.
    try candidates(b, all, 0, 'b', '\n', false, &out, &sc, gpa);
    try std.testing.expectEqual(@as(usize, 3), out.items.len);
    try candidates(b, all, 0, '\n', 'z', false, &out, &sc, gpa);
    try std.testing.expectEqual(@as(usize, 1), out.items.len);
    try std.testing.expectEqual(@as(u64, 9), out.items[0].pos);
    // Scrolled four columns right and one row down: only what is drawn.
    const part: View = .{ .top = 1, .rows = 1, .left = 2, .cols = 2, .tabstop = 8 };
    try candidates(b, part, 0, 'a', 'b', false, &out, &sc, gpa);
    try std.testing.expectEqual(@as(usize, 0), out.items.len);
    const part2: View = .{ .top = 1, .rows = 1, .left = 1, .cols = 2, .tabstop = 8 };
    try candidates(b, part2, 0, 'a', 'b', false, &out, &sc, gpa);
    try std.testing.expectEqual(@as(usize, 1), out.items.len);
    try std.testing.expectEqual(@as(u32, 0), out.items[0].col);
}

/// Brute force over UTF-8 code points: every match in the buffer, filtered by
/// the same rules stated plainly (on a shown row, start column inside the view,
/// on the cursor's side).
fn naive(contents: []const u8, view: View, cursor: u64, c1: u21, c2: u21, back: bool, out: *std.ArrayList(u64), a: std.mem.Allocator) !void {
    out.clearRetainingCapacity();
    const f1 = fold(c1);
    const f2 = fold(c2);
    var line: u64 = 0;
    var col: u64 = 0;
    var i: usize = 0;
    while (i < contents.len) {
        const ch = decode(contents, i);
        const shown = line >= view.top and line < view.top + view.rows and col >= view.left and col < view.left + view.cols;
        if (shown and i + ch.len < contents.len and fold(ch.cp) == f1) {
            const ch2 = decode(contents, i + ch.len);
            if (fold(ch2.cp) == f2) {
                const end = i + ch.len + ch2.len;
                if ((!back and i >= cursor) or (back and end <= cursor)) try out.append(a, i);
            }
        }
        if (ch.cp == '\n') {
            line += 1;
            col = 0;
        } else {
            col += text.drawCells(ch.cp, col, view.tabstop);
        }
        i += ch.len;
    }
}

test "property: candidates are exactly the shown matches (UTF-8/CJK/Latin-1); labels are prefix-free and reject invalid keys" {
    const a = std.testing.allocator;
    const seed = test_seed.get(2026);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const pieces = [_][]const u8{ "a", "b", "A", "B", " ", "\t", "\n", "x", "\xc3\xa9", "\xc3\x89", "\xe6\x97\xa5", "\xf0\x9f\x98\x80" };
    const targets = [_]u21{ 'a', 'b', 'A', 'B', ' ', '\n', 0xe9, 0xc9, 0x65e5, 0x1f600 };
    const tabstops = [_]u64{ 1, 2, 4, 8 };
    var text_buf: std.ArrayList(u8) = .empty;
    defer text_buf.deinit(a);
    var out: std.ArrayList(Cand) = .empty;
    defer out.deinit(a);
    var sc: std.ArrayList(u8) = .empty;
    defer sc.deinit(a);
    var want: std.ArrayList(u64) = .empty;
    defer want.deinit(a);
    var ls: std.ArrayList(Label) = .empty;
    defer ls.deinit(a);
    var zero_hits: usize = 0;
    var one_hits: usize = 0;
    var multi_hits: usize = 0;
    const trials = test_seed.scale(400);
    var trial: usize = 0;
    while (trial < trials) : (trial += 1) {
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        text_buf.clearRetainingCapacity();
        const np = 1 + r.uintLessThan(usize, 180);
        for (0..np) |_| try text_buf.appendSlice(a, pieces[r.uintLessThan(usize, pieces.len)]);
        const b = try bufferOf(ed, text_buf.items);
        const ts = tabstops[r.uintLessThan(usize, tabstops.len)];
        const view: View = .{ .top = r.uintLessThan(u64, 4), .rows = 1 + r.uintLessThan(u64, 12), .left = r.uintLessThan(u64, 6), .cols = 1 + r.uintLessThan(u64, 30), .tabstop = ts };
        const cursor = r.uintLessThan(u64, text_buf.items.len + 1);
        const back = r.boolean();
        const c1 = targets[r.uintLessThan(usize, targets.len)];
        const c2 = targets[r.uintLessThan(usize, targets.len)];
        try candidates(b, view, cursor, c1, c2, back, &out, &sc, a);
        try naive(text_buf.items, view, cursor, c1, c2, back, &want, a);
        try std.testing.expectEqual(want.items.len, out.items.len);
        for (want.items, out.items) |w, c| try std.testing.expectEqual(w, c.pos);
        if (out.items.len == 0) zero_hits += 1 else if (out.items.len == 1) one_hits += 1 else multi_hits += 1;
        // Labels: one per candidate, home-row keys only, none a prefix of
        // another, typing one lands on its own candidate, and invalid keys miss.
        try ls.resize(a, out.items.len);
        labels(ls.items);
        // Reject direction: non-label keys always return .miss without mutating typed.
        for ([_]u21{ 'z', 'q', '1', ' ', 0xe9, 0x65e5 }) |bad_key| {
            var typed: Label = .{};
            try std.testing.expectEqual(Step.miss, step(ls.items, &typed, bad_key));
            try std.testing.expectEqual(@as(u8, 0), typed.n);
        }
        // Reject direction: empty candidate list misses even valid label keys.
        if (ls.items.len == 0) {
            var typed: Label = .{};
            try std.testing.expectEqual(Step.miss, step(ls.items, &typed, 'a'));
            try std.testing.expectEqual(@as(u8, 0), typed.n);
        }
        for (ls.items, 0..) |l, i| {
            try std.testing.expect(l.n >= 1 and l.n <= depth_max);
            for (ls.items, 0..) |m, j| if (i != j) try std.testing.expect(!m.startsWith(l));
            var typed: Label = .{};
            var t: usize = 0;
            while (t < l.n) : (t += 1) {
                const s = step(ls.items, &typed, label_keys[l.k[t]]);
                if (t + 1 < l.n) try std.testing.expect(s == .narrowed) else try std.testing.expectEqual(Step{ .land = i }, s);
            }
            // Any prefix that matches no label returns .miss.
            if (ls.items.len < label_keys.len) {
                var typed_u: Label = .{};
                try std.testing.expectEqual(Step.miss, step(ls.items, &typed_u, label_keys[ls.items.len]));
                try std.testing.expectEqual(@as(u8, 0), typed_u.n);
            }
        }
        // Up to nine candidates take one key each, as avy.
        if (ls.items.len <= label_keys.len) for (ls.items) |l| try std.testing.expectEqual(@as(u8, 1), l.n);
    }
    try std.testing.expect(zero_hits > 0 and one_hits > 0 and multi_hits > 0);
}

test "jump labels and subdiv at power-of-9 boundaries (9, 81, 729, 531440)" {
    const a = std.testing.allocator;
    // Direct subdiv boundary checks up to 9^6 - 1 = 531440 and 9^6 = 531441.
    for ([_]usize{ 9, 10, 80, 81, 82, 728, 729, 730, 531440, 531441 }) |n| {
        var sizes: [label_keys.len]usize = undefined;
        const sub = subdiv(n, label_keys.len, &sizes);
        var total: usize = 0;
        for (sub) |s| {
            try std.testing.expect(s >= 1);
            total += s;
        }
        try std.testing.expectEqual(n, total);
    }
    // Full label tree verification on 0, 1, 9, 10, 80, 81, 82, 729.
    for ([_]usize{ 0, 1, 9, 10, 80, 81, 82, 729 }) |n| {
        const ls = try a.alloc(Label, n);
        defer a.free(ls);
        labels(ls);
        for (ls, 0..) |l, i| {
            try std.testing.expect(l.n >= 1 and l.n <= depth_max);
            var typed: Label = .{};
            for (l.k[0..l.n], 0..) |key, step_i| {
                const st = step(ls, &typed, label_keys[key]);
                if (step_i + 1 < l.n) try std.testing.expect(st == .narrowed) else try std.testing.expectEqual(Step{ .land = i }, st);
            }
        }
    }
}

test "property: candidatesWrapped matches visual rows over UTF-8 and varied widths" {
    const a = std.testing.allocator;
    const seed = test_seed.get(2027);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const pieces = [_][]const u8{ "a", "b", "A", " ", "\t", "\n", "x", "\xc3\xa9", "\xe6\x97\xa5" };
    const targets = [_]u21{ 'a', 'b', ' ', '\n', 0xe9, 0x65e5 };
    const tabstops = [_]u64{ 2, 4, 8 };
    var text_buf: std.ArrayList(u8) = .empty;
    defer text_buf.deinit(a);
    var out: std.ArrayList(Cand) = .empty;
    defer out.deinit(a);
    var sc: std.ArrayList(u8) = .empty;
    defer sc.deinit(a);
    const trials = test_seed.scale(150);
    for (0..trials) |_| {
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        text_buf.clearRetainingCapacity();
        const np = 2 + r.uintLessThan(usize, 120);
        for (0..np) |_| try text_buf.appendSlice(a, pieces[r.uintLessThan(usize, pieces.len)]);
        const b = try bufferOf(ed, text_buf.items);
        const ts = tabstops[r.uintLessThan(usize, tabstops.len)];
        const view: View = .{
            .top = r.uintLessThan(u64, @min(text.lines(b), 4)),
            .rows = 1 + r.uintLessThan(u64, 10),
            .left = 0,
            .cols = 3 + r.uintLessThan(u64, 18),
            .tabstop = ts,
            .wrap = true,
        };
        const cursor = r.uintLessThan(u64, text_buf.items.len + 1);
        const back = r.boolean();
        const c1 = targets[r.uintLessThan(usize, targets.len)];
        const c2 = targets[r.uintLessThan(usize, targets.len)];
        try candidates(b, view, cursor, c1, c2, back, &out, &sc, a);
        // Every returned candidate is in bounds, strictly ordered, matches (c1, c2) on cursor's side, and fits view.
        var prev_pos: ?u64 = null;
        for (out.items) |cand| {
            try std.testing.expect(cand.row < view.rows and cand.col < view.cols);
            if (prev_pos) |pp| try std.testing.expect(cand.pos > pp);
            prev_pos = cand.pos;
            const ch1 = text.charAt(b, cand.pos);
            try std.testing.expectEqual(fold(c1), fold(ch1.cp));
            try std.testing.expect(cand.pos + ch1.len < b.len());
            const ch2 = text.charAt(b, cand.pos + ch1.len);
            try std.testing.expectEqual(fold(c2), fold(ch2.cp));
            const end = cand.pos + ch1.len + ch2.len;
            try std.testing.expect(if (back) end <= cursor else cand.pos >= cursor);
        }
    }
}
