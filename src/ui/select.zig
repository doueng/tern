//! Selecting text in a native surface with the pointer.
//!
//! Under Kaj a native pane's text is only in the frames Tern publishes, so
//! Kaj forwards the gesture (sgtg2.zig nextKey) and Tern selects over the
//! last published frame: what the person sees, whether it was drawn as cells
//! or as a doc's spans. A selection is linear, as a terminal's.
const std = @import("std");
const proto = @import("sgtg2");
const doc = @import("doc.zig");

/// Catppuccin Mocha's surface2: it shows on a doc's cards, whose own fill is
/// the colour Kaj selects with.
pub const bg_rgba: u32 = 0xFF705B58;

pub const Pos = struct {
    row: u16 = 0,
    col: u16 = 0,

    fn order(p: Pos) u32 {
        return @as(u32, p.row) << 16 | p.col;
    }
};

/// From lo to hi, both included.
pub const Range = struct { lo: Pos, hi: Pos };

/// One cell: its character's bytes (with any combining marks) as an offset
/// into the arena, or as cp when len is 0. A wide character's second cell is
/// its tail, with the same cp.
const Glyph = struct { cp: u21 = ' ', tail: bool = false, len: u16 = 0, off: u32 = 0 };

fn isWord(cp: u21) bool {
    return switch (cp) {
        // As Kaj's text panes: a path or a URL is one word.
        'a'...'z', 'A'...'Z', '0'...'9', '_', '-', '.', '/', ':', '~', '@', '+', '%', '=', '?', '&' => true,
        else => cp >= 0x80,
    };
}

/// Whether a double-click on A takes B beside it: a word, or a run of blanks.
fn joined(a: u21, b: u21) bool {
    return if (a == ' ') b == ' ' else isWord(a) and isWord(b);
}

/// A published frame's text by cell.
pub const Screen = struct {
    rows: u16 = 0,
    cols: u16 = 0,
    cell_w: f32 = 1,
    cell_h: f32 = 1,
    scroll_y: f32 = 0,
    /// The frame's own, so good until the next one is published.
    arena: []const u8 = &.{},
    glyphs: [proto.MAX_CELLS]Glyph = undefined,

    pub fn read(s: *Screen, slot: *const proto.FrameSlot) void {
        const m = &slot.meta;
        s.rows = m.rows;
        s.cols = m.cols;
        s.cell_w = @floatFromInt(@max(m.cell_w, 1));
        s.cell_h = @floatFromInt(@max(m.cell_h, 1));
        s.scroll_y = m.scroll_y_px;
        s.arena = slot.utf8_arena[0..m.utf8_len];
        const n = @as(usize, s.rows) * s.cols;
        for (s.glyphs[0..n], slot.cells[0..n], 0..) |*g, c, i| {
            const tail = c.attrs & proto.ATTR_SPACER != 0;
            g.* = .{
                .cp = if (tail and i > 0) s.glyphs[i - 1].cp else if (c.cp == 0 or c.cp > 0x10ffff) ' ' else @intCast(c.cp),
                .tail = tail,
            };
        }
        for (slot.spans[0..m.span_count]) |sp| s.span(sp);
    }

    fn span(s: *Screen, sp: proto.TextSpan) void {
        const yf = sp.y_px / s.cell_h;
        if (!std.math.isFinite(yf) or yf < 0 or yf >= @as(f32, @floatFromInt(s.rows))) return;
        const y: u16 = @intFromFloat(yf);
        if (y >= s.rows) return;
        const xf = @round(sp.x_px / s.cell_w);
        if (!std.math.isFinite(xf) or xf >= @as(f32, @floatFromInt(s.cols))) return;
        var col: usize = if (xf <= 0) 0 else @intFromFloat(xf);
        const line = s.glyphs[@as(usize, y) * s.cols ..][0..s.cols];
        var last: ?*Glyph = null;
        var i: usize = sp.utf8_off;
        const end = @min(i +| sp.utf8_len, s.arena.len);
        while (i < end) {
            const c = doc.decode(s.arena[0..end], i);
            const w = doc.cpCols(c.cp);
            if (w == 0) {
                if (last) |g| g.len += @intCast(c.n);
            } else {
                if (col + w > s.cols) return;
                line[col] = .{ .cp = c.cp, .len = @intCast(c.n), .off = @intCast(i) };
                for (line[col + 1 .. col + w]) |*t| t.* = .{ .cp = c.cp, .tail = true };
                last = &line[col];
                col += w;
            }
            i += c.n;
        }
    }

    /// The cell at a pixel of the surface; one past an edge is at that edge.
    pub fn at(s: *const Screen, x_px: f32, y_px: f32) Pos {
        const f = struct {
            fn cell(px: f32, size: f32, n: u16) u16 {
                if (!std.math.isFinite(px) or !std.math.isFinite(size) or size <= 0 or n == 0) return 0;
                const c = @floor(px / size);
                return if (!(c > 0)) 0 else if (c >= @as(f32, @floatFromInt(n))) n -| 1 else @intFromFloat(c);
            }
        };
        return .{ .row = f.cell(y_px + s.scroll_y, s.cell_h, s.rows), .col = f.cell(x_px, s.cell_w, s.cols) };
    }

    fn row(s: *const Screen, r: u16) []const Glyph {
        return s.glyphs[@as(usize, r) * s.cols ..][0..s.cols];
    }

    /// What one press at P takes: a character, a word or a row.
    fn unitAt(s: *const Screen, p: Pos, unit: Unit) Range {
        const line = s.row(p.row);
        if (unit == .line) return .{ .lo = .{ .row = p.row }, .hi = .{ .row = p.row, .col = s.cols -| 1 } };
        var a: usize = p.col;
        while (a > 0 and line[a].tail) a -= 1;
        var z: usize = a + 1;
        const cp = line[a].cp;
        if (unit == .word) {
            while (a > 0 and joined(cp, line[a - 1].cp)) a -= 1;
            while (z < line.len and joined(cp, line[z].cp)) z += 1;
        }
        while (z < line.len and line[z].tail) z += 1;
        return .{ .lo = .{ .row = p.row, .col = @intCast(a) }, .hi = .{ .row = p.row, .col = @intCast(z - 1) } };
    }

    /// R's text into OUT, as a terminal copies it: a newline between rows,
    /// no blanks at a row's end.
    pub fn text(s: *const Screen, r: Range, out: []u8) []const u8 {
        var w: std.Io.Writer = .fixed(out);
        var y = r.lo.row;
        while (y <= r.hi.row and y < s.rows) : (y += 1) {
            if (y > r.lo.row) w.writeByte('\n') catch break;
            const line = s.row(y);
            const a = if (y == r.lo.row) r.lo.col else 0;
            var z = @min(line.len, if (y == r.hi.row) @as(usize, r.hi.col) + 1 else line.len);
            while (z > a and line[z - 1].cp == ' ') z -= 1;
            if (a >= z) continue;
            for (line[a..z]) |g| {
                if (g.tail) continue;
                if (g.len > 0) w.writeAll(s.arena[g.off..][0..g.len]) catch break else w.print("{u}", .{g.cp}) catch break;
            }
        }
        return w.buffered();
    }
};

const Unit = enum(u8) { char, word, line };

pub const Selection = struct {
    unit: Unit = .char,
    held: bool = false,
    /// A plain click selects nothing until it is dragged off its character.
    on: bool = false,
    anchor: Range = .{ .lo = .{}, .hi = .{} },
    head: Range = .{ .lo = .{}, .hi = .{} },

    pub fn press(s: *Selection, t: *const Screen, p: Pos, clicks: u32) void {
        const unit: Unit = if (clicks >= 3) .line else if (clicks == 2) .word else .char;
        const r = t.unitAt(p, unit);
        s.* = .{ .unit = unit, .held = true, .on = unit != .char, .anchor = r, .head = r };
    }

    pub fn drag(s: *Selection, t: *const Screen, p: Pos) void {
        if (!s.held) return;
        s.head = t.unitAt(p, s.unit);
        s.on = s.on or !std.meta.eql(s.head, s.anchor);
    }

    pub fn range(s: *const Selection) ?Range {
        if (!s.on) return null;
        return .{
            .lo = if (s.head.lo.order() < s.anchor.lo.order()) s.head.lo else s.anchor.lo,
            .hi = if (s.head.hi.order() > s.anchor.hi.order()) s.head.hi else s.anchor.hi,
        };
    }
};

/// R's cells highlighted in SLOT. The host draws cell backgrounds over a
/// doc's cards and under its text, so this marks both kinds of window.
pub fn paint(slot: *proto.FrameSlot, r: Range) void {
    const cols: usize = slot.meta.cols;
    const a = @as(usize, r.lo.row) * cols + r.lo.col;
    const z = @min(@as(usize, r.hi.row) * cols + r.hi.col + 1, slot.meta.cell_count);
    if (a >= z) return;
    for (slot.cells[a..z]) |*c| {
        c.bg_rgba = bg_rgba;
        c.attrs |= proto.ATTR_BG_CUSTOM;
    }
}
