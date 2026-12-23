//! Pointer selection in a native surface, through the InputRing Kaj writes
//! and the frames Tern publishes (select.zig, sgtg2.zig).
const std = @import("std");
const linux = std.os.linux;
const test_seed = @import("../core/test_seed.zig");
const proto = @import("sgtg2");
const draw = @import("draw.zig");
const doc = @import("doc.zig");
const doc_sgtg2 = @import("doc_sgtg2.zig");
const select = @import("select.zig");
const Backend = @import("sgtg2.zig").Backend;
const t = std.testing;

const rows = 30;
const cols = 90;
const cw = 11;
const ch = 23;

/// What the frame was made from: each character once, where it starts.
const Char = struct { col: u16, w: u16, bytes: []const u8, word: u32 };
const Row = struct {
    chars: [cols]Char = undefined,
    n: usize = 0,

    /// S from COL: a code point of no width joins the character before it.
    fn add(r: *Row, col: u16, s: []const u8, word: u32) u16 {
        var c = col;
        var it = (std.unicode.Utf8View.init(s) catch unreachable).iterator();
        while (it.nextCodepointSlice()) |b| {
            const w = doc.cols(b);
            if (w == 0) {
                const last = &r.chars[r.n - 1];
                last.bytes = last.bytes.ptr[0 .. last.bytes.len + b.len];
                continue;
            }
            r.chars[r.n] = .{ .col = c, .w = w, .bytes = b, .word = word };
            r.n += 1;
            c += w;
        }
        return c;
    }

    fn at(r: *const Row, col: u16) ?Char {
        for (r.chars[0..r.n]) |c| if (col >= c.col and col < c.col + c.w) return c;
        return null;
    }
};

/// The text of the characters that touch columns [from, to] of R, blanks
/// between them, none at the end.
fn rowText(r: *const Row, from: u16, to: u16, w: *std.Io.Writer) !void {
    var col = from;
    for (r.chars[0..r.n]) |c| {
        if (c.col + c.w <= from or c.col > to) continue;
        while (col < c.col) : (col += 1) try w.writeByte(' ');
        try w.writeAll(c.bytes);
        col = c.col + c.w;
    }
}

const words = [_][]const u8{ "thread", "T763", "e\u{301}tude", "漢字", "🎉🚀", "~/a-b/c.zig:12", "x", "naïve" };
const marks = [_][]const u8{ "(", "*", "|", "," };

fn send(b: *Backend, kind: proto.InputKind, down: bool, clicks: u32, col: u16, row: u16, r: std.Random) !void {
    try t.expect(b.input_ring.?.push(.{
        .kind = @backingInt(kind),
        .state = @intFromBool(down),
        .button = 0x110,
        .keycode = clicks,
        .x_px = (@as(f32, @floatFromInt(col)) + r.float(f32) * 0.98) * cw,
        .y_px = (@as(f32, @floatFromInt(row)) + r.float(f32) * 0.98) * ch,
    }));
}

test "property: what the pointer is dragged over is highlighted and copied, in cells and in docs (T763)" {
    // Oracle (model): the characters each row was built from, by column. A
    // drag between two cells, whichever way and through whatever cells, copies
    // the characters from one to the other; a double-click its word; a triple
    // its row; a click alone, or a key typed after, nothing. The highlighted
    // cells of the published frame are the ones the copied text stands on.
    const seed = test_seed.get(763);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var sv: [2]i32 = undefined;
    try t.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv));
    defer _ = linux.close(sv[1]);
    var b: Backend = .{ .cell_w = cw, .cell_h = ch };
    try t.expect(b.attachSocket(sv[0], true));
    defer b.deinit();
    const grid = try t.allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer t.allocator.destroy(grid);
    const prev = try t.allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer t.allocator.destroy(prev);
    const out = try t.allocator.create(doc.Out);
    defer t.allocator.destroy(out);
    out.* = .{};
    var d: doc.Doc = .{};
    defer d.deinit(t.allocator);
    const model = try t.allocator.create([rows]Row);
    defer t.allocator.destroy(model);
    var reach: struct { doc: usize = 0, wide_edge: usize = 0, back: usize = 0, many_rows: usize = 0, word: usize = 0, unlit: usize = 0 } = .{};
    for (0..test_seed.scale(1500)) |_| {
        for (grid[0..rows]) |*row| row.* = @splat(.{});
        model.* = @splat(.{});
        const as_doc = r.boolean();
        if (as_doc) {
            const lines = try doc.genDoc(r, &d, t.allocator);
            const top = r.uintLessThan(u64, lines);
            doc.layout(&d, .{ .w = cols, .h = rows, .top = top }, out);
            // In column order, as the row's text reads.
            std.mem.sort(doc.Text, out.texts[0..out.n_text], {}, struct {
                fn lt(_: void, x: doc.Text, y: doc.Text) bool {
                    return x.col < y.col;
                }
            }.lt);
            for (out.textsSlice()) |x| _ = model[x.row].add(x.col, x.bytes, 0);
            var pv = false;
            b.publishGridSlice(grid, prev, &pv, 0, rows, cols, 0, 0, 2, false, &.{.{ .d = &d, .x = 0, .y = 0, .w = cols, .h = rows, .top = top }});
            reach.doc += 1;
        } else {
            var id: u32 = 1;
            // Swarm: how full the rows are, and whether words touch marks.
            const gap = r.uintLessThan(u16, 12);
            const mark = r.boolean();
            for (model) |*row| {
                var c: u16 = r.uintAtMost(u16, gap);
                while (c + 20 < cols and r.uintLessThan(u8, 12) != 0) {
                    c = row.add(c, words[r.uintLessThan(usize, words.len)], id);
                    if (mark and r.boolean()) c = row.add(c, marks[r.uintLessThan(usize, marks.len)], 0) else c += 1 + r.uintAtMost(u16, gap);
                    id += 1;
                }
            }
            // The grid keeps one code point a cell, so a combining mark is not in it.
            for (model, grid[0..rows]) |*row, *cells| for (row.chars[0..row.n]) |*x| {
                x.bytes = x.bytes[0..try std.unicode.utf8ByteSequenceLength(x.bytes[0])];
                cells[x.col].cp = try std.unicode.utf8Decode(x.bytes);
                for (1..x.w) |k| cells[x.col + k] = .{ .cp = ' ', .cont = true };
            };
            var pv = false;
            b.publishGridSlice(grid, prev, &pv, 0, rows, cols, 0, 0, 2, false, &.{});
        }
        const a = select.Pos{ .row = r.uintLessThan(u16, rows), .col = r.uintLessThan(u16, cols) };
        var z = select.Pos{ .row = r.uintLessThan(u16, rows), .col = r.uintLessThan(u16, cols) };
        if (r.boolean()) z.row = a.row;
        const clicks = r.intRangeAtMost(u32, 1, 3);
        const drags = clicks == 1 and r.uintLessThan(u8, 8) != 0;
        try send(&b, .pointer_button, true, clicks, a.col, a.row, r);
        if (drags) {
            for (0..r.uintAtMost(usize, 4)) |_| try send(&b, .pointer_motion, true, 1, r.uintLessThan(u16, cols), r.uintLessThan(u16, rows), r);
            // Off the first character, so there is a drag to speak of.
            try send(&b, .pointer_motion, true, 1, if (a.col < cols / 2) cols - 1 else 0, a.row, r);
            try send(&b, .pointer_motion, true, 1, z.col, z.row, r);
        }
        try send(&b, .pointer_button, false, clicks, z.col, z.row, r);
        // The button is up: motion is nothing to it.
        try send(&b, .pointer_motion, true, 1, r.uintLessThan(u16, cols), r.uintLessThan(u16, rows), r);
        try t.expect(b.nextKey() == null);
        try t.expectEqual(@as(?Backend.Pointer, .selected), b.takePointer());

        // The model's selection: whole characters, first to last.
        const backwards = drags and (z.row < a.row or (z.row == a.row and z.col < a.col));
        var lo = if (backwards) z else a;
        var hi = if (!drags) a else if (backwards) a else z;
        if (clicks == 3) {
            lo.col = 0;
            hi.col = cols - 1;
        }
        const first = model[lo.row].at(lo.col);
        const last = model[hi.row].at(hi.col);
        // A word in a doc is not the generator's to know: skip that check.
        const known = clicks != 2 or (!as_doc and first != null and first.?.word != 0);
        if (clicks == 2 and known) {
            const row = &model[lo.row];
            // Words that touch have a mark between them, so the id is the word.
            for (row.chars[0..row.n]) |x| if (x.word == first.?.word) {
                lo.col = @min(lo.col, x.col);
                hi.col = @max(hi.col, x.col + x.w - 1);
            };
            reach.word += 1;
        } else {
            if (first) |x| lo.col = x.col;
            if (last) |x| hi.col = x.col + x.w - 1;
        }
        var want_buf: [32768]u8 = undefined;
        var w: std.Io.Writer = .fixed(&want_buf);
        const nothing = clicks == 1 and !drags;
        if (!nothing) for (lo.row..hi.row + 1) |y| {
            if (y > lo.row) try w.writeByte('\n');
            const from = w.end;
            try rowText(&model[y], if (y == lo.row) lo.col else 0, if (y == hi.row) hi.col else cols - 1, &w);
            while (w.end > from and want_buf[w.end - 1] == ' ') w.end -= 1;
        };
        var got_buf: [32768]u8 = undefined;
        const got = b.selectedText(&got_buf);
        if (known) try t.expectEqualStrings(w.buffered(), got orelse "");
        if (nothing) {
            try t.expect(got == null);
            reach.unlit += 1;
        }

        // Drawn again, the frame shows it.
        var pv = true;
        const view = [_]doc_sgtg2.View{.{ .d = &d, .x = 0, .y = 0, .w = cols, .h = rows }};
        const gen = b.slab.?.hdr.pub_gen;
        b.publishGridSlice(grid, prev, &pv, 0, rows, cols, 0, 0, 2, false, if (as_doc) &view else &.{});
        if (!nothing) try t.expect(b.slab.?.hdr.pub_gen > gen);
        if (known) {
            const slot = &b.slab.?.slots[b.slab.?.hdr.published_slot];
            for (0..rows) |y| for (0..cols) |x| {
                const i = y * cols + x;
                const in = !nothing and i >= @as(usize, lo.row) * cols + lo.col and i <= @as(usize, hi.row) * cols + hi.col;
                try t.expectEqual(in, slot.cells[i].bg_rgba == select.bg_rgba);
            };
        }
        if (first) |x| reach.wide_edge += @intFromBool(x.w == 2);
        reach.back += @intFromBool(backwards);
        reach.many_rows += @intFromBool(drags and hi.row > lo.row);

        // Kaj's copy key asks for the copy, once, and a scroll lets go.
        try t.expect(b.input_ring.?.push(.{ .kind = @backingInt(proto.InputKind.key), .state = 1, .keysym = 0x1008FF57 }));
        try t.expect(b.nextKey() == null);
        try t.expectEqual(@as(?Backend.Pointer, .copy), b.takePointer());
        try t.expectEqual(@as(?Backend.Pointer, null), b.takePointer());
        try t.expect(b.input_ring.?.push(.{ .kind = @backingInt(proto.InputKind.pointer_scroll), .dy_px = ch }));
        while (b.nextKey()) |_| {}
        try t.expect(b.selectedText(&got_buf) == null);
        b.scroll_y_px = 0;
    }
    inline for (@typeInfo(@TypeOf(reach)).@"struct".field_names) |f| try t.expect(@field(reach, f) > 20);
}

test "select.Screen caches per pub_gen, clamps out-of-range span coords, and clears peer selection in a pair" {
    const sgtg2 = @import("sgtg2.zig");
    var sv0: [2]i32 = undefined;
    var sv1: [2]i32 = undefined;
    try t.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv0));
    defer _ = linux.close(sv0[1]);
    try t.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv1));
    defer _ = linux.close(sv1[1]);

    var b0: Backend = .{ .cell_w = cw, .cell_h = ch };
    var b1: Backend = .{ .cell_w = cw, .cell_h = ch, .sid_hi = 0x54455250_00000000 };
    b0.peer = &b1;
    b1.peer = &b0;
    try t.expect(b0.attachSocket(sv0[0], true));
    defer b0.deinit();
    try t.expect(b1.attachSocket(sv1[0], true));
    defer b1.deinit();

    const grid = try t.allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer t.allocator.destroy(grid);
    const prev = try t.allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer t.allocator.destroy(prev);
    for (grid[0..rows]) |*row| row.* = @splat(.{});
    for ("hello world", 0..) |c, i| grid[0][i].cp = c;

    var pv0 = false;
    var pv1 = false;
    b0.publishGridSlice(grid, prev, &pv0, 0, rows, cols, 0, 0, 2, false, &.{});
    b1.publishGridSlice(grid, prev, &pv1, 0, rows, cols, 0, 0, 2, false, &.{});

    // 1. Out-of-range / NaN / Inf span coordinates never panic.
    const slot = &b0.slab.?.slots[b0.slab.?.hdr.published_slot];
    const orig_spans = slot.meta.span_count;
    const orig_utf8 = slot.meta.utf8_len;
    @memcpy(slot.utf8_arena[0..2], "ok");
    slot.meta.utf8_len = 2;
    const bad_coords = [_][2]f32{
        .{ std.math.nan(f32), 0 },
        .{ 0, std.math.nan(f32) },
        .{ std.math.inf(f32), 0 },
        .{ 0, std.math.inf(f32) },
        .{ -std.math.inf(f32), -std.math.inf(f32) },
        .{ 1e12, 1e12 },
        .{ -100, 0 },
        .{ 0, -100 },
    };
    for (bad_coords, 0..) |xy, idx| {
        slot.spans[idx] = .{ .x_px = xy[0], .y_px = xy[1], .utf8_off = 0, .utf8_len = 2 };
    }
    slot.meta.span_count = bad_coords.len;
    const scr = try t.allocator.create(select.Screen);
    defer t.allocator.destroy(scr);
    scr.read(slot);
    _ = scr.at(std.math.nan(f32), std.math.inf(f32));
    slot.meta.span_count = orig_spans;
    slot.meta.utf8_len = orig_utf8;

    // 2. Repeated pointer_motion events on the same pub_gen rebuild Screen only once.
    var prng = std.Random.DefaultPrng.init(42);
    const rnd = prng.random();
    const reads0 = sgtg2.screen_reads;
    try send(&b0, .pointer_button, true, 1, 0, 0, rnd);
    for (1..50) |col| try send(&b0, .pointer_motion, true, 1, @intCast(col % 11), 0, rnd);
    try send(&b0, .pointer_button, false, 1, 4, 0, rnd);
    try t.expect(b0.nextKey() == null);
    try t.expectEqual(reads0 + 1, sgtg2.screen_reads);

    var buf: [64]u8 = undefined;
    try t.expectEqualStrings("hello", b0.selectedText(&buf).?);
    try t.expectEqual(reads0 + 1, sgtg2.screen_reads);

    // 3. Starting a selection in peer b1 clears b0's selection immediately.
    try send(&b1, .pointer_button, true, 2, 6, 0, rnd);
    try send(&b1, .pointer_button, false, 2, 6, 0, rnd);
    try t.expect(b1.nextKey() == null);
    try t.expect(b0.sel.range() == null);
    try t.expectEqualStrings("world", b1.selectedText(&buf).?);
}
