//! Drawing: the editor into a cell grid, then only the cells that differ
//! from the last frame out to the terminal (damage tracking: a
//! typed letter rewrites one row). Text is read from the
//! piece tree a visible line at a time; a line longer than the screen is
//! read only as far as it shows.
const std = @import("std");
const test_seed = @import("../core/test_seed.zig");
const trace = @import("trace");
const sys = @import("sys");
const term = @import("term.zig");
const keys = @import("../keys.zig");
const sgtg2_backend = @import("sgtg2.zig");
const doc = @import("doc.zig");
const doc_sgtg2 = @import("doc_sgtg2.zig");
const text = @import("../core/text.zig");
const Buffer = @import("../core/buffer.zig").Buffer;
const ed_mod = @import("../editor.zig");
const Editor = ed_mod.Editor;
const engine = @import("../vim/engine.zig");
const Vim = engine.Vim;
const search = @import("../vim/search.zig");
const lex = @import("../syntax/lex.zig");
const jump = @import("../vim/jump.zig");
const fold = @import("../core/fold.zig");
const org = @import("../syntax/org.zig");
const wrap = @import("../core/wrap.zig");
const motion_kernel = @import("../vim/motion_kernel_malm.zig");

const gpa = std.heap.page_allocator;

pub const rows_max = 300;
pub const cols_max = 600;

pub const Rgb = u24;
/// One screen cell, packed into 128 bits: the frame's diff compares a cell
/// as one integer and an unchanged row as one block of memory (T412).
pub const Cell = packed struct(u128) {
    cp: u21 = ' ',
    fg: Rgb = 0xbbc2cf,
    bg: Rgb = 0x282c34,
    bold: bool = false,
    under: bool = false,
    italic: bool = false,
    strike: bool = false,
    /// The right half of a wide character: not drawn.
    cont: bool = false,
    /// Written with the terminal's default background rather than bg: a
    /// glass buffer's plain cells, which a translucent terminal shows
    /// the desktop through.
    clear: bool = false,
    /// The cursor, drawn as this cell's underline in the cursor face:
    /// for a terminal that shows no cursor of its own (TERN_CELL_CURSOR).
    caret: bool = false,
    /// A Kitty image placeholder: row + 1 (0: not one) and column of the
    /// picture this cell shows, written out as diacritics.
    img_row: u16 = 0,
    img_col: u16 = 0,
    _pad: u20 = 0,
};

/// The Kitty protocol's row and column marks: the Nth names row or column N.
pub const img_diacritics = [_]u21{
    0x0305, 0x030D, 0x030E, 0x0310, 0x0312, 0x033D, 0x033E, 0x033F, 0x0346, 0x034A, 0x034B, 0x034C, 0x0350, 0x0351, 0x0352, 0x0357,
    0x035B, 0x0363, 0x0364, 0x0365, 0x0366, 0x0367, 0x0368, 0x0369, 0x036A, 0x036B, 0x036C, 0x036D, 0x036E, 0x036F, 0x0483, 0x0484,
    0x0485, 0x0486, 0x0487, 0x0592, 0x0593, 0x0594, 0x0595, 0x0597, 0x0598, 0x0599, 0x059C, 0x059D, 0x059E, 0x059F, 0x05A0, 0x05A1,
    0x05A8, 0x05A9, 0x05AB, 0x05AC, 0x05AF, 0x05C4, 0x0610, 0x0611, 0x0612, 0x0613, 0x0614, 0x0615, 0x0616, 0x0617, 0x0657, 0x0658,
    0x0659, 0x065A, 0x065B, 0x065D, 0x065E, 0x06D6, 0x06D7, 0x06D8, 0x06D9, 0x06DA, 0x06DB, 0x06DC, 0x06DF, 0x06E0, 0x06E1, 0x06E2,
    0x06E4, 0x06E7, 0x06E8, 0x06EB, 0x06EC, 0x0730, 0x0732, 0x0733, 0x0735, 0x0736, 0x073A, 0x073D, 0x073F, 0x0740, 0x0741, 0x0743,
    0x0745, 0x0747, 0x0749, 0x074A, 0x07EB, 0x07EC, 0x07ED, 0x07EE, 0x07EF, 0x07F0, 0x07F1, 0x07F3, 0x0816, 0x0817, 0x0818, 0x0819,
    0x081B, 0x081C, 0x081D, 0x081E, 0x081F, 0x0820, 0x0821, 0x0822, 0x0823, 0x0825, 0x0826, 0x0827, 0x0829, 0x082A, 0x082B, 0x082C,
};
pub const img_placeholder: u21 = 0x10EEEE;

/// Faces, as Doom One. Config sets them with (tern.core/set-face! ...).
pub const Face = enum(u8) { text, comment, string, number, keyword, constant, def, type_, builtin, punct, paren1, paren2, paren3, heading, link, code, bg, cursorline, linenr, linenr_cur, status, status_inactive, status_mode, visual, search, popup, popup_sel, err, warn, info, added, changed, removed, message, which_key, nontext, jump_lead, jump_lead0, jump_lead2, h2, h3, h4, todo, done, tag, date, strong, emph, under, strike, verbatim, orgcode, table, meta, hide, cursor };
pub var faces = [_]Rgb{
    0xbbc2cf, 0x5b6268, 0x98be65, 0xda8548, 0x51afef, 0xa9a1e1, 0xc678dd, 0xecbe7b, 0x46d9ff, 0x9ca0a4, 0x51afef, 0xc678dd, 0x98be65, 0x51afef, 0x46d9ff, 0x98be65,
    0x282c34, 0x2c323c, 0x3f444a, 0xbbc2cf, 0x1c1f24, 0x21242b, 0x51afef, 0x3e4451, 0x387aa7, 0x21242b, 0x3e4451, 0xff6c6b, 0xecbe7b, 0x46d9ff, 0x98be65, 0xda8548,
    0xff6c6b, 0xbbc2cf, 0xc678dd, 0x5b6268,
    // avy-lead-face, -0 and -2 in doom-one: highlight, lightened 0.3 and 0.9.
    0x51afef, 0x85c7f4, 0xeef7fd,
    // Org, as doom-one draws it: outline-2 to -4, org-todo, org-done,
    // org-tag, org-date, bold, italic, underline, strike-through,
    // org-verbatim, org-code, org-table, org-meta-line, org-hide.
    0xc678dd, 0xa9a1e1, 0x7cc3f3, 0x98be65, 0x5b6268, 0x83898d, 0xecbe7b, 0xbbc2cf, 0xbbc2cf,
    0xbbc2cf, 0xbbc2cf, 0x98be65, 0xda8548, 0xa9a1e1, 0x5b6268, 0x282c34,
    // The cursor TERN_CELL_CURSOR draws: doom-one's cursor.
    0x51afef,
};
pub fn face(f: Face) Rgb {
    return faces[@backingInt(f)];
}
pub fn faceByName(name: []const u8) ?Face {
    inline for (@typeInfo(Face).@"enum".field_names, @typeInfo(Face).@"enum".field_values) |f_name, f_value| {
        if (std.mem.eql(u8, f_name, name)) return @fromBackingInt(@intCast(f_value));
    }
    return null;
}

var grid: [rows_max][cols_max]Cell = undefined;
var prev: [rows_max][cols_max]Cell = undefined;
var prev_valid = false;
var prev_pair_valid = false;
var rows: u16 = 0;
var cols: u16 = 0;
/// The cursor as the terminal last showed it: a frame that changes no
/// cell and moves no cursor writes nothing.
var shown_cursor: ?struct { y: u16, x: u16, mode: []const u8 } = null;
/// Whether this frame has opened its synchronized update, on each terminal.
var began = false;
var began_on = [2]bool{ false, false };
/// With a pair (term.zig): the first row the pair's terminal shows, else
/// rows (every row is Tern's own terminal's).
var split: u16 = 0;

/// The terminal screen row R is on, and its row there.
fn ttyOf(r: u16) u1 {
    return if (r >= split) 1 else 0;
}
fn rowOn(r: u16) u16 {
    return if (r >= split) r - split else r;
}
/// Frames go inside synchronized output unless TERN_SYNC_OUTPUT=0: for a
/// test driver that reads a screen per completed synchronized frame and so
/// needs one frame per key (Bombadil 0.8.0, test/bombadil/run.sh).
var sync_output: ?bool = null;

/// TERN_CELL_CURSOR=1: the terminal's own cursor stays hidden and Tern
/// draws the cursor as a cell, so a terminal that paints before Tern's first
/// frame shows no cursor of its own (the Cmd+I popup, whose Ghostty starts
/// with cursor-opacity=0, T579).
pub var cell_cursor: ?bool = null;

fn cellCursor() bool {
    if (cell_cursor == null) cell_cursor = std.mem.eql(u8, sys.getenv("TERN_CELL_CURSOR") orelse "0", "1");
    return cell_cursor.?;
}

fn syncOutput() bool {
    if (sync_output == null) sync_output = !std.mem.eql(u8, sys.getenv("TERN_SYNC_OUTPUT") orelse "1", "0");
    return sync_output.?;
}

pub fn invalidate() void {
    prev_valid = false;
    prev_pair_valid = false;
    shown_cursor = null;
}

/// Opens the frame once, at its first write: the terminal shows it only
/// whole (DEC mode 2026, synchronized output), never half drawn or half
/// scrolled, and the cursor stays hidden while cells change.
fn begin() void {
    began = true;
    if (began_on[term.out_to]) return;
    began_on[term.out_to] = true;
    if (syncOutput()) term.write("\x1b[?2026h");
    term.writeSetup();
    term.write("\x1b[?25l");
}

/// Output to terminal T, its frame opened.
fn beginOn(t: u1) void {
    term.to(t);
    begin();
}

fn put(r: u16, c: u16, cell: Cell) void {
    if (r >= rows or c >= cols) return;
    grid[r][c] = cell;
}

fn fill(r: u16, c0: u16, c1: u16, bg: Rgb) void {
    var c = c0;
    while (c < c1 and c < cols) : (c += 1) put(r, c, .{ .bg = bg });
}

/// Writes s at (r, c) until max columns; returns the column after it.
fn str(r: u16, c0: u16, max: u16, s: []const u8, fg: Rgb, bg: Rgb, bold: bool) u16 {
    var c = c0;
    var i: usize = 0;
    while (i < s.len) {
        const d = text.decodeAt(s, i);
        i += d.len;
        const cp = d.cp;
        const w = text.width(cp);
        if (c + w > max) break;
        put(r, c, .{ .cp = cp, .fg = fg, .bg = bg, .bold = bold });
        if (w == 2) put(r, c + 1, .{ .cont = true, .fg = fg, .bg = bg });
        c += @max(w, 1);
    }
    return c;
}

const class_faces = blk: {
    const info = @typeInfo(lex.Class).@"enum";
    var t: [info.field_names.len]Face = undefined;
    for (info.field_names, info.field_values) |name, v| t[v] = @field(Face, name);
    break :blk t;
};

fn classFace(c: lex.Class) Face {
    return class_faces[@backingInt(c)];
}

const Style = struct { bold: bool = false, italic: bool = false, under: bool = false, strike: bool = false };

fn classStyle(c: lex.Class) Style {
    return switch (c) {
        .heading, .h2, .h3, .h4, .todo, .done, .strong => .{ .bold = true },
        .emph => .{ .italic = true },
        .under => .{ .under = true },
        .strike => .{ .strike = true },
        else => .{},
    };
}

/// Keeps the cursor on screen, scrolloff lines from the edges.
fn scroll(ed: *Editor, w: *ed_mod.Window, text_w: u16) void {
    const b = ed.buffer(w.buf) orelse return;
    const h: u64 = ed.textRows(w);
    if (h == 0) return;
    const line = text.lineOf(b, @min(w.cursor, b.len()));
    // A cursor moved into a fold opens it, as org-reveal.
    ed.foldReveal(w.buf, line);
    const hid = ed.hidden(w.buf);
    const so: u64 = @min(ed.opts.scrolloff, (h -| 1) / 2);
    // Rows count visible lines, so a closed fold takes one row; with no
    // folds these are up = line - so and down = line + so + 1 - h.
    const top = if (fold.at(hid, w.top)) |r| r.a -| 1 else w.top;
    const last = text.lastLine(b);
    // scrolloff near the end stops at the last line, as in Vim, so a view
    // that follows its end (a transcript) shows no empty rows under it.
    const last_shown = if (fold.at(hid, last)) |r| r.a -| 1 else last;
    const col = if (text.lineLen(b, line) > text.long_line_bytes) w.cursor - text.start(b, line) else text.column(b, @min(w.cursor, b.len()), ed.opts.tabstop);
    // The clamp itself is vim/motion_kernel.malm's clamp-scroll. A new
    // kernel goes live by rebuilding Tern: it restarts in place on the new
    // build (SPC q r, tern.reload) with its files back.
    var st: motion_kernel.ScrollState = .{
        .top = top,
        .up = fold.back(hid, line, so),
        .down = fold.back(hid, line, h - 1 - so),
        .cap = fold.back(hid, last_shown, h - 1),
        .last = last,
        .col = col,
        .left = w.left,
        .width = text_w,
    };
    motion_kernel.clamp_scroll(&st);
    w.top = st.top;
    w.left = st.left;
}

/// The rows cursor drawing and scrolling share, reset for each window.
var rows_cur: ?wrap.Rows = null;

fn wrapRows(ed: *Editor, w: *const ed_mod.Window, b: *const Buffer, width: u64) *wrap.Rows {
    const z = trace.zone(@src(), "layout");
    defer z.end();
    if (rows_cur == null) rows_cur = wrap.Rows.init(gpa, b, width, ed.opts.tabstop);
    const r = &rows_cur.?;
    r.reset(b, width, ed.opts.tabstop);
    r.hidden = ed.hidden(w.buf);
    return r;
}

/// Org's links show only their description off the cursor's line and
/// outside a jump (prepLine), so rows are laid out by what shows.
fn concealRows(r: *wrap.Rows, ed: *Editor, w: *const ed_mod.Window, b: *const Buffer, active: bool, jumping: bool) void {
    const s = ed.slot(w.buf) orelse return;
    if (s.lang != .org or (active and jumping)) return;
    r.conceal = org.concealLinks;
    if (active) r.reveal = text.lineOf(b, @min(w.cursor, b.len()));
}

/// Where the first row of a wrapped window starts: in line top, or the
/// heading above when a fold hides top.
fn topPos(ed: *Editor, w: *ed_mod.Window, b: *const Buffer) u64 {
    var top = @min(w.top, text.lastLine(b));
    if (fold.at(ed.hidden(w.buf), top)) |r| top = r.a -| 1;
    const skip = if (w.skip_line == top) w.top_skip else 0;
    return @min(text.start(b, top) + skip, text.nul(b, top));
}

/// With wrap on: keeps the cursor's visual row on screen, scrolloff rows
/// from the edges, as scroll does with lines; near the end scrolloff
/// stops at the last row. Walks at most the window's rows, a block read
/// each (core/wrap.zig).
fn scrollWrap(ed: *Editor, w: *ed_mod.Window, text_w: u16, jumping: bool) void {
    const b = ed.buffer(w.buf) orelse return;
    const h: u64 = ed.textRows(w);
    if (h == 0) return;
    const cur = @min(w.cursor, b.len());
    // A cursor moved into a fold opens it, as org-reveal.
    ed.foldReveal(w.buf, text.lineOf(b, cur));
    const so: u64 = @min(ed.opts.scrolloff, (h -| 1) / 2);
    const r = wrapRows(ed, w, b, text_w);
    concealRows(r, ed, w, b, w == ed.win(), jumping);
    w.left = 0;
    r.at(cur) catch return;
    const cur_start = r.start();
    var after: u64 = 0;
    while (after < so and (r.next() catch false)) after += 1;
    const top_pos = topPos(ed, w, b);
    var target: ?u64 = null;
    if (top_pos > cur_start) {
        target = so;
    } else {
        r.at(top_pos) catch return;
        var d: u64 = 0;
        while (r.start() != cur_start and d <= h) : (d += 1) {
            if (!(r.next() catch false)) break;
        }
        if (r.start() != cur_start or d + 1 + after > h) target = h - 1 - after else if (d < so) target = so;
    }
    if (target) |t| {
        r.at(cur) catch return;
        var k: u64 = 0;
        while (k < t and (r.prev() catch false)) k += 1;
    } else r.at(top_pos) catch return;
    w.top = r.line;
    w.top_skip = r.start() - r.ls;
    w.skip_line = r.line;
}

/// What a window's rows depend on besides its top and its text: the
/// width and height of its text, its buffer and wrap. Any of them changes
/// with a resize, a split opened or closed, a buffer shown or wrap turned
/// on or off (T442).
fn geometryKey(ed: *Editor, w: *const ed_mod.Window, text_w: u16, wrapped: bool) u64 {
    var hs = std.hash.Wyhash.init(0x7442);
    std.hash.autoHash(&hs, .{ text_w, ed.textRows(w), w.buf.int(), wrapped });
    return hs.final();
}

/// The buffer's text and folds, as far as its rows go.
fn textKey(b: *const Buffer) u64 {
    var hs = std.hash.Wyhash.init(0x7442);
    std.hash.autoHash(&hs, .{ b.edits, b.fold_gen });
    return hs.final();
}

/// The buffer's last line as drawn: the heading of a fold that hides it.
fn lastShown(ed: *Editor, w: *const ed_mod.Window, b: *const Buffer) u64 {
    const last = text.lastLine(b);
    return if (fold.at(ed.hidden(w.buf), last)) |r| r.a -| 1 else last;
}

/// The rows from w's first row to its buffer's last, counting at most
/// limit: fewer than the window's rows leaves blank rows under the end.
fn rowsToEnd(ed: *Editor, w: *ed_mod.Window, b: *const Buffer, text_w: u16, wrapped: bool, jumping: bool, limit: u64) u64 {
    if (wrapped) {
        const r = wrapRows(ed, w, b, text_w);
        concealRows(r, ed, w, b, w == ed.win(), jumping);
        r.at(topPos(ed, w, b)) catch return limit;
        var n: u64 = 1;
        while (n < limit and (r.next() catch false)) n += 1;
        return n;
    }
    const hid = ed.hidden(w.buf);
    const last = text.lastLine(b);
    var l = @min(w.top, last);
    if (fold.at(hid, l)) |r| l = r.a -| 1;
    var n: u64 = 1;
    while (n < limit) : (n += 1) {
        const nl = fold.next(hid, l);
        if (nl > last) break;
        l = nl;
    }
    return n;
}

/// Whether w's first row is its buffer's first.
fn atStart(ed: *Editor, w: *ed_mod.Window, b: *const Buffer, wrapped: bool) bool {
    if (wrapped) return topPos(ed, w, b) == 0;
    const top = @min(w.top, text.lastLine(b));
    return top == 0 or (if (fold.at(ed.hidden(w.buf), top)) |r| r.a <= 1 else false);
}

/// Scrolls w so its buffer's last row is on its bottom row, or its first
/// row is the buffer's first when the text is shorter than the window. With
/// only_up it scrolls up and never down: it fills blank rows under the end.
fn toEnd(ed: *Editor, w: *ed_mod.Window, b: *const Buffer, text_w: u16, wrapped: bool, jumping: bool, only_up: bool) void {
    const h: u64 = ed.textRows(w);
    if (h == 0) return;
    const end = lastShown(ed, w, b);
    if (wrapped) {
        const top_pos = topPos(ed, w, b);
        const r = wrapRows(ed, w, b, text_w);
        concealRows(r, ed, w, b, w == ed.win(), jumping);
        r.at(text.nul(b, end)) catch return;
        var k: u64 = 0;
        while (k + 1 < h and (r.prev() catch false)) k += 1;
        if (r.start() < top_pos or (!only_up and r.start() != top_pos)) {
            w.top = r.line;
            w.top_skip = r.start() - r.ls;
            w.skip_line = r.line;
        }
        return;
    }
    const t = fold.back(ed.hidden(w.buf), end, h - 1);
    if (t < w.top or (!only_up and t != w.top)) {
        w.top = t;
        w.top_skip = 0;
    }
}

/// Lays out window w for drawing, then keeps its cursor in view as Vim
/// does. First, when its rows changed under it (T442):
///   - its size, buffer or wrap changed (a resize, a split opened or
///     closed, a buffer shown again): no blank rows are left under its end
///     that lines above could fill, and a bottom-anchored window
///     (Window.anchored) puts its end back on its bottom row;
///   - its text or folds changed: a bottom-anchored window fills the blank
///     rows under its end, while one that is not keeps its top, as in Vim.
/// Afterwards w is anchored when it shows its end with no blank row it
/// could fill. Bottom-anchored views (varv's transcripts and detail pane)
/// stay so through resizes, splits and new or shorter text, while a view
/// scrolled past its end on purpose (zt, C-e) stays put until one of those.
pub fn layout(ed: *Editor, w: *ed_mod.Window, text_w: u16, jumping: bool) void {
    const slot = ed.slot(w.buf) orelse return;
    const b = slot.buf orelse return;
    const wrapped = ed.wraps(slot);
    const h: u64 = ed.textRows(w);
    const geo = geometryKey(ed, w, text_w, wrapped);
    const txt = textKey(b);
    if (geo != w.layout_key) {
        toEnd(ed, w, b, text_w, wrapped, jumping, !w.anchored);
    } else if (w.anchored and txt != w.text_key) {
        toEnd(ed, w, b, text_w, wrapped, jumping, true);
    }
    if (wrapped) scrollWrap(ed, w, text_w, jumping) else scroll(ed, w, text_w);
    const n = rowsToEnd(ed, w, b, text_w, wrapped, jumping, h + 1);
    w.anchored = h > 0 and n <= h and (n == h or atStart(ed, w, b, wrapped));
    w.layout_key = geo;
    w.text_key = txt;
}

var line_buf: std.ArrayList(u8) = .empty;
var cls_buf: std.ArrayList(lex.Class) = .empty;
var hl_buf: std.ArrayList(u8) = .empty;
/// The paint (set-paints!) on the line prepLine read last, its bytes
/// [a, z) of line_buf: drawChars colours them over the lexer's classes.
var line_paint: ?struct { a: usize, z: usize, fg: Rgb, bold: bool } = null;
/// The lexer cache's own buffers: it runs while line_buf holds the line
/// being drawn.
var lex_line: std.ArrayList(u8) = .empty;
var lex_cls: std.ArrayList(lex.Class) = .empty;

/// The lexer state at line l's start, from the buffer's cache.
fn lexState(slot: *ed_mod.BufSlot, b: *Buffer, l: u64) lex.State {
    if (slot.lex_edits != b.edits) {
        slot.lex_valid = @min(slot.lex_valid, b.dirty_line);
        slot.lex_edits = b.edits;
        // Caught up: the next edit marks its own line. Left at the lowest
        // line ever changed (0 for a new buffer), every keystroke re-lexed
        // the file from the top down to the screen (T412: 11 ms a letter
        // at line 10,000).
        b.dirty_line = std.math.maxInt(u64);
    }
    if (slot.lang == .text) return 0;
    // Far below what is known: start fresh rather than lex a whole file.
    if (l > slot.lex_valid + 20_000) return 0;
    if (slot.lex.items.len < slot.lex_valid + 1) slot.lex_valid = slot.lex.items.len -| 1;
    if (slot.lex.items.len == 0) {
        slot.lex.append(gpa, 0) catch return 0;
        slot.lex_valid = 0;
    }
    var k = slot.lex_valid;
    while (k < l) : (k += 1) {
        const ls = text.start(b, k);
        const n = @min(text.lineLen(b, k), 4096);
        lex_line.resize(gpa, n) catch return 0;
        const s = b.read(ls, lex_line.items[0..n]);
        lex_cls.resize(gpa, s.len) catch return 0;
        const st = lex.line(slot.lang, s, slot.lex.items[k], lex_cls.items);
        if (slot.lex.items.len <= k + 1) slot.lex.append(gpa, st) catch return 0 else slot.lex.items[k + 1] = st;
    }
    slot.lex_valid = @max(slot.lex_valid, l);
    return slot.lex.items[l];
}

const Sel = struct { on: bool = false, r: engine.Region = undefined };

/// What drawing one window's rows needs.
const Ctx = struct {
    ed: *Editor,
    slot: *ed_mod.BufSlot,
    b: *Buffer,
    w: *ed_mod.Window,
    gut: u16,
    sign_w: u16,
    num_w: u16,
    text_w: u16,
    relative: bool,
    cur_line: u64,
    active: bool,
    jumping: bool,
    sel: Sel,
    re: ?*search.Regex,
    ts: u64,
    hid: []const fold.Range,
};

fn drawWindow(ed: *Editor, v: *Vim, wi: usize, active: bool) void {
    const w = &ed.wins[wi];
    const slot = ed.slot(w.buf) orelse return;
    const b = slot.buf orelse return;
    slot.sniffAgain();
    const num_w = ed.numberWidth(slot);
    const sign_w = ed.signWidth();
    const gut = num_w + sign_w;
    const text_w = w.w -| gut;
    const wrapped = ed.wraps(slot);
    // Every window keeps its cursor in view, as in Vim, so one that is not
    // current still follows its cursor: a varv transcript above its input box
    // follows what append! adds.
    layout(ed, w, text_w, v.pending == .jump);
    var re: ?search.Regex = null;
    defer if (re) |*r| r.deinit();
    if (ed.opts.hlsearch and !ed.hl_off and ed.search_len > 0) {
        re = search.compile(ed.search[0..ed.search_len], ed.opts.ignorecase, ed.opts.smartcase) catch null;
    }
    var c = Ctx{
        .ed = ed,
        .slot = slot,
        .b = b,
        .w = w,
        .gut = gut,
        .sign_w = sign_w,
        .num_w = num_w,
        .text_w = text_w,
        .relative = ed.numbers(slot).relative,
        .cur_line = text.lineOf(b, @min(w.cursor, b.len())),
        .active = active,
        .jumping = v.pending == .jump,
        .sel = if (active and v.isVisual()) .{ .on = true, .r = v.selection() } else .{},
        .re = if (re) |*r| r else null,
        .ts = ed.opts.tabstop,
        .hid = ed.hidden(w.buf),
    };
    if (wrapped) drawRows(&c) else drawLines(&c);
    if (active and v.pending == .jump and v.jmp.phase == .label) drawLabels(v, w, gut, text_w);
    if (ed.local(slot, "status")) drawStatus(ed, v, wi, active);
    if (ed.local(slot, "glass")) clearBg(w.y, w.y + w.h, w.x, w.x + w.w);
}

/// Cells in rows y0..y1, columns x0..x1 on the plain background take the
/// terminal's default one instead (glass). Text drawn in the background's
/// own colour, as Org hides a heading's leading stars, is a blank there,
/// or it would show against the desktop.
fn clearBg(y0: u16, y1: u16, x0: u16, x1: u16) void {
    var y = y0;
    while (y < y1 and y < rows) : (y += 1) {
        for (grid[y][x0..@min(x1, cols)]) |*cell| {
            if (cell.bg != face(.bg)) continue;
            cell.clear = true;
            if (cell.fg == cell.bg and cell.img_row == 0) cell.cp = ' ';
        }
    }
}

/// Without wrap: a row per visible line, from column w.left.
fn drawLines(c: *Ctx) void {
    const w = c.w;
    const b = c.b;
    const nlines = text.lines(b);
    const h = c.ed.textRows(w);
    var row: u16 = 0;
    var l: u64 = w.top;
    while (row < h) : ({
        row += 1;
        l = fold.next(c.hid, l);
    }) {
        const y = w.y + row;
        if (l >= nlines) {
            tilde(c, y);
            continue;
        }
        const line_bg = lineBg(c, l);
        fill(y, w.x, w.x + w.w, line_bg);
        drawGutter(c, y, l, line_bg, true);
        // The text: from column w.left, as far as the window shows.
        const ls = text.start(b, l);
        const llen = text.lineLen(b, l);
        const long = llen > text.long_line_bytes;
        // A long line is read from the byte the view starts at.
        const from: u64 = if (long) @min(w.left, llen) else 0;
        const want: u64 = if (long) @as(u64, c.text_w) * 4 + 8 else llen;
        const s = prepLine(c, l, ls, llen, from, @min(llen - from, want)) orelse return;
        var img_col: u16 = 0;
        const col = drawChars(c, y, s, 0, s.len, ls + from, l, if (long) w.left else 0, w.left, line_bg, imageOf(c, l), &img_col);
        foldEllipsis(c, y, l, col, w.left, line_bg);
        // A selection that includes the newline shows one cell past it.
        if (!long) newlineSel(c, y, ls + llen, col, w.left);
    }
}

/// With wrap: rows of each visible line no wider than the text area, from
/// the row at w.top_skip in line w.top (core/wrap.zig). The cursor's cell
/// is left in w.cell_y and w.cell_x.
fn drawRows(c: *Ctx) void {
    const w = c.w;
    const b = c.b;
    const h = c.ed.textRows(w);
    const r = wrapRows(c.ed, w, b, c.text_w);
    concealRows(r, c.ed, w, b, c.active, c.jumping);
    r.at(topPos(c.ed, w, b)) catch return;
    const cur = @min(w.cursor, b.len());
    w.cell_y = w.y;
    w.cell_x = w.x + c.gut;
    var loaded: ?u64 = null;
    var from: u64 = 0;
    var s: []const u8 = &.{};
    var img: ?ed_mod.ImageMark = null;
    var img_col: u16 = 0;
    var more = true;
    var row: u16 = 0;
    while (row < h) : (row += 1) {
        const y = w.y + row;
        if (!more) {
            tilde(c, y);
            continue;
        }
        const l = r.line;
        const llen = r.nul - r.ls;
        const long = llen > text.long_line_bytes;
        // A line is read once for all its rows; a long one a block at a time.
        if (loaded != l or (long and from != r.bs - r.ls)) {
            from = if (long) r.bs - r.ls else 0;
            s = prepLine(c, l, r.ls, llen, from, if (long) r.be - r.bs else llen) orelse return;
            img = imageOf(c, l);
            img_col = 0;
            loaded = l;
        }
        const line_bg = lineBg(c, l);
        fill(y, w.x, w.x + w.w, line_bg);
        drawGutter(c, y, l, line_bg, r.firstOfLine());
        const base = r.ls + from;
        const col = drawChars(c, y, s, @intCast(r.start() - base), @intCast(r.end() - base), base, l, 0, 0, line_bg, img, &img_col);
        if (r.holds(cur)) {
            w.cell_y = y;
            w.cell_x = w.x + c.gut + @as(u16, @intCast(@min(r.colOf(cur), c.text_w -| 1)));
        }
        if (r.lastOfLine()) {
            foldEllipsis(c, y, l, col, 0, line_bg);
            if (!long) newlineSel(c, y, r.nul, col, 0);
        }
        more = r.next() catch false;
    }
}

fn tilde(c: *const Ctx, y: u16) void {
    fill(y, c.w.x, c.w.x + c.w.w, face(.bg));
    if (!c.ed.local(c.slot, "eob")) return;
    put(y, c.w.x + c.gut, .{ .cp = '~', .fg = face(.nontext), .bg = face(.bg) });
}

fn lineBg(c: *const Ctx, l: u64) Rgb {
    return if (l == c.cur_line and c.active and c.ed.local(c.slot, "cursorline")) face(.cursorline) else face(.bg);
}

fn imageOf(c: *const Ctx, l: u64) ?ed_mod.ImageMark {
    var img: ?ed_mod.ImageMark = null;
    for (c.slot.images.items) |m| if (m.line == l) {
        img = m;
    };
    return img;
}

/// Signs (diagnostics first, then the jj gutter) and, when number, the
/// line's number; a wrapped line's later rows leave the gutter blank.
fn drawGutter(c: *const Ctx, y: u16, l: u64, line_bg: Rgb, number: bool) void {
    const w = c.w;
    if (c.sign_w > 0 and number) {
        var sign: ?struct { cp: u21, f: Face } = null;
        for (c.slot.gutter.items) |g| if (g.line == l) {
            sign = .{ .cp = if (g.kind == '-') '_' else '│', .f = switch (g.kind) {
                '+' => .added,
                '-' => .removed,
                else => .changed,
            } };
        };
        // The most severe diagnostic on the line gives the sign.
        var worst: u8 = 255;
        for (c.slot.diags.items) |d| if (d.line == l and d.severity < worst) {
            worst = d.severity;
            sign = .{ .cp = if (d.severity <= 1) '●' else '◦', .f = if (d.severity <= 1) .err else if (d.severity == 2) .warn else .info };
        };
        if (sign) |s| put(y, w.x, .{ .cp = s.cp, .fg = face(s.f), .bg = line_bg });
    }
    if (c.num_w > 0 and number) {
        var nb: [24]u8 = undefined;
        const cl = c.cur_line;
        const n = if (c.relative and l != cl) (if (l > cl) l - cl else cl - l) else l + 1;
        const s = std.fmt.bufPrint(&nb, "{d}", .{n}) catch "";
        const x0 = w.x + c.sign_w + (c.num_w - 1) -| @as(u16, @intCast(s.len));
        _ = str(y, x0, w.x + c.gut, s, face(if (l == cl) .linenr_cur else .linenr), line_bg, false);
    }
}

/// Line l, just lexed, ends in state next: the cache takes it, and the
/// lines below it are relexed when it changed.
fn noteLexed(slot: *ed_mod.BufSlot, l: u64, next: lex.State) void {
    if (slot.lex.items.len > l + 1) {
        if (slot.lex.items[l + 1] != next and slot.lex_valid > l) slot.lex_valid = l + 1;
        slot.lex.items[l + 1] = next;
    }
}

/// Reads n bytes of line l from byte from into line_buf, its classes into
/// cls_buf (lexed when the line is short), and into hl_buf search matches
/// (1), diagnostics (2) and concealed Org link text (4).
fn prepLine(c: *Ctx, l: u64, ls: u64, llen: u64, from: u64, n: u64) ?[]const u8 {
    const slot = c.slot;
    const b = c.b;
    const long = llen > text.long_line_bytes;
    line_buf.resize(gpa, @intCast(n)) catch return null;
    const s = b.read(ls + from, line_buf.items[0..@intCast(n)]);
    const st: lex.State = if (!long and slot.lang != .text) lexState(slot, b, l) else 0;
    cls_buf.resize(gpa, s.len) catch return null;
    if (!long and slot.lang != .text) {
        noteLexed(slot, l, lex.line(slot.lang, s, st, cls_buf.items));
    } else @memset(cls_buf.items, .text);
    // Search matches on this line.
    hl_buf.resize(gpa, s.len) catch return null;
    @memset(hl_buf.items, 0);
    if (c.re) |r| {
        var at: usize = 0;
        var guard: usize = 0;
        while (r.find(s, at)) |m| : (guard += 1) {
            if (guard > 1000) break;
            @memset(hl_buf.items[m[0]..m[1]], 1);
            at = if (m[1] > m[0]) m[1] else m[1] + 1;
            if (at > s.len) break;
        }
    }
    for (slot.diags.items) |d| if (d.line <= l and l <= d.end_line) {
        const a = if (d.line == l) @min(d.col, s.len) else 0;
        const z = if (d.end_line == l) @min(@max(d.end_col, a + 1), s.len) else s.len;
        for (hl_buf.items[a..z]) |*x| x.* |= 2;
    };
    // Org links show only their description, as org-link-descriptive,
    // except on the cursor's line and during a jump, whose labels
    // count raw columns (Vim's conceallevel 2).
    if (slot.lang == .org and !long and !(c.active and (l == c.cur_line or c.jumping))) org.concealLinks(s, hl_buf.items);
    // A paint keys on the whole line, so a line read in part (a long one
    // scrolled sideways) shows none.
    line_paint = null;
    if (from == 0 and s.len == llen) if (slot.paints.get(l, s)) |p| {
        const a = @min(p.col, s.len);
        line_paint = .{ .a = a, .z = @min(@max(p.end, a), s.len), .fg = if (p.face) |f| face(@fromBackingInt(f)) else p.rgb, .bold = p.bold };
    };
    return s;
}

/// Draws s[from_i..to_i], bytes of line l with s[0] at buffer position
/// base, at row y from display column col0, showing columns [left, left +
/// text_w). Returns the column after the last one drawn.
fn drawChars(c: *const Ctx, y: u16, s: []const u8, from_i: usize, to_i: usize, base: u64, l: u64, col0: u64, left: u64, line_bg: Rgb, img: ?ed_mod.ImageMark, img_col: *u16) u64 {
    const w = c.w;
    const ts = c.ts;
    var col = col0;
    var i = from_i;
    const end = @min(to_i, s.len);
    while (i < end) {
        const blen: usize = @min(text.seqLen(s[i]), s.len - i);
        // A sequence cut by the line's end is its lead byte: utf8Decode asserts on a short one.
        const ch = if (blen == text.seqLen(s[i])) std.unicode.utf8Decode(s[i .. i + blen]) catch s[i] else s[i];
        if (hl_buf.items[i] & 4 != 0) {
            i += @max(blen, 1);
            continue;
        }
        const cw: u64 = text.drawCells(ch, col, ts);
        if (col >= left + c.text_w) break;
        const pos = base + i;
        var fg = face(classFace(cls_buf.items[i]));
        var cbg = line_bg;
        if (hl_buf.items[i] & 1 != 0) cbg = face(.search);
        if (c.sel.on and inSel(c.sel.r, c.b, pos, l, col, ts)) cbg = face(.visual);
        var style = classStyle(cls_buf.items[i]);
        if (line_paint) |p| if (i >= p.a and i < p.z) {
            fg = p.fg;
            style.bold = style.bold or p.bold;
        };
        const under = hl_buf.items[i] & 2 != 0 or style.under;
        if (ch == '\t' or ch < 0x20) fg = face(.nontext);
        var k: u64 = 0;
        while (k < @max(cw, 1)) : (k += 1) {
            const cc = col + k;
            if (cc < left or cc >= left + c.text_w) continue;
            const x: u16 = w.x + c.gut + @as(u16, @intCast(cc - left));
            const glyph: u21 = if (ch == '\t') (if (c.ed.opts.list and k == 0) '›' else ' ') else if (ch < 0x20) '?' else if (k == 0) ch else ' ';
            if (img != null and ch == img_placeholder) {
                put(y, x, .{ .cp = ch, .fg = @intCast(img.?.id & 0xffffff), .bg = cbg, .img_row = img.?.row + 1, .img_col = img_col.* });
            } else put(y, x, .{ .cp = glyph, .fg = fg, .bg = cbg, .under = under, .bold = style.bold, .italic = style.italic, .strike = style.strike, .cont = k > 0 and cw == 2 and ch != '\t' });
        }
        if (ch == img_placeholder) img_col.* += 1;
        col += @max(cw, 1);
        i += @max(blen, 1);
    }
    return col;
}

/// A closed fold shows org-ellipsis after its line.
fn foldEllipsis(c: *const Ctx, y: u16, l: u64, col: u64, left: u64, line_bg: Rgb) void {
    if (fold.at(c.hid, l + 1)) |r| if (r.a == l + 1 and col >= left) {
        var x: u64 = col - left + 1;
        for ("...") |ch| {
            if (x < c.text_w) put(y, c.w.x + c.gut + @as(u16, @intCast(x)), .{ .cp = ch, .fg = face(.comment), .bg = line_bg });
            x += 1;
        }
    };
}

/// A selection that includes the newline at nulpos shows one cell past it.
fn newlineSel(c: *const Ctx, y: u16, nulpos: u64, col: u64, left: u64) void {
    const sel = c.sel;
    if (!sel.on or sel.r.kind == .block) return;
    if (nulpos >= sel.r.from and nulpos < sel.r.to and col >= left and col < left + c.text_w) {
        put(y, c.w.x + c.gut + @as(u16, @intCast(col - left)), .{ .bg = face(.visual) });
    }
}

/// The jump's labels over the text, avy's at-full style: what is left of
/// each label after the keys typed so far, from the match's first cell,
/// in avy-lead-face, -0 and -2 by position, clipped at the window's edge.
fn drawLabels(v: *Vim, w: *const ed_mod.Window, gut: u16, text_w: u16) void {
    const j = &v.jmp;
    const lead = [_]Face{ .jump_lead, .jump_lead0, .jump_lead2 };
    const x0 = w.x + gut;
    const x_end = x0 + text_w;
    for (j.cands.items, j.labels.items) |c, l| {
        if (!l.startsWith(j.typed)) continue;
        const y = w.y + @as(u16, @intCast(c.row));
        var x: u32 = x0 + c.col;
        var i: usize = j.typed.n;
        while (i < l.n and x < x_end) : (i += 1) {
            put(y, @intCast(x), .{ .cp = jump.label_keys[l.k[i]], .fg = face(.bg), .bg = face(lead[(i - j.typed.n) % lead.len]), .bold = true });
            x += 1;
        }
        // A wide character half covered: blank its other half.
        if (x < x_end and y < rows and x < cols and grid[y][x].cont) grid[y][x] = .{ .bg = grid[y][x].bg };
    }
}

fn inSel(r: engine.Region, b: *const Buffer, pos: u64, l: u64, col: u64, ts: u64) bool {
    _ = b;
    _ = ts;
    return switch (r.kind) {
        .line => l >= r.l1 and l <= r.l2,
        .char => pos >= r.from and pos < r.to,
        .block => l >= r.l1 and l <= r.l2 and col >= r.c1 and col < r.c2,
    };
}

fn modeName(v: *Vim) []const u8 {
    return switch (v.mode) {
        .normal => if (v.rec_reg != null) " REC " else " NORMAL ",
        .insert => " INSERT ",
        .replace => " REPLACE ",
        .visual => " VISUAL ",
        .visual_line => " V-LINE ",
        .visual_block => " V-BLOCK ",
        .cmdline => " COMMAND ",
    };
}

fn drawStatus(ed: *Editor, v: *Vim, wi: usize, active: bool) void {
    const w = &ed.wins[wi];
    const y = w.y + w.h -| 1;
    const bg = face(if (active) .status else .status_inactive);
    fill(y, w.x, w.x + w.w, bg);
    const slot = ed.slot(w.buf) orelse return;
    const b = slot.buf orelse return;
    var c = w.x;
    if (active) c = str(y, c, w.x + w.w, modeName(v), face(.bg), face(.status_mode), true);
    c = str(y, c + 1, w.x + w.w, ed.bufName(w.buf), face(.text), bg, true);
    if (b.dirty()) c = str(y, c, w.x + w.w, " ●", face(.err), bg, false);
    if (b.readonly) c = str(y, c, w.x + w.w, " [RO]", face(.warn), bg, false);
    var nb: [160]u8 = undefined;
    const line = text.lineOf(b, @min(w.cursor, b.len()));
    const col = w.cursor -| text.start(b, line);
    var errs: usize = 0;
    var warns: usize = 0;
    for (slot.diags.items) |d| {
        if (d.severity <= 1) errs += 1 else if (d.severity == 2) warns += 1;
    }
    const extra = if (active) ed.status_extra[0..ed.status_extra_len] else "";
    const diag = if (errs + warns > 0) std.fmt.bufPrint(nb[100..], " E{d} W{d}", .{ errs, warns }) catch "" else "";
    const right = std.fmt.bufPrint(nb[0..100], "{s}{s}  {s}  {d}:{d} ", .{ extra, diag, @tagName(slot.lang), line + 1, col + 1 }) catch "";
    const rw: u16 = @intCast(@min(right.len, w.w));
    if (w.x + w.w > rw and w.x + w.w - rw > c) _ = str(y, w.x + w.w - rw, w.x + w.w, right, face(.text), bg, false);
}

/// Whether the windows over the command line are all glass: it is then
/// glass too, so a varv pane is see-through to its last row.
fn glassAbove(ed: *Editor) bool {
    var any = false;
    for (&ed.wins) |*w| {
        if (!w.used or w.y + w.h != rows - 1) continue;
        const s = ed.slot(w.buf) orelse return false;
        if (!ed.local(s, "glass")) return false;
        any = true;
    }
    return any;
}

fn drawBottom(ed: *Editor, v: *Vim) ?u16 {
    const y = rows - 1;
    fill(y, 0, cols, face(.bg));
    if (v.mode == .cmdline) {
        var pre: [1]u8 = .{v.cmd_kind};
        var c = str(y, 0, cols, &pre, face(.text), face(.bg), false);
        const before = v.cmd.items[0..@min(v.cmd_at, v.cmd.items.len)];
        _ = str(y, c, cols, v.cmd.items, face(.text), face(.bg), false);
        c += @intCast(@min(std.unicode.utf8CountCodepoints(before) catch before.len, cols));
        return c;
    }
    // noecho (a varv surface): errors only, no echo line of routine messages.
    if (!ed.msg_error and !ed.local(ed.curSlot(), "echo")) return null;
    const m = ed.msg[0..ed.msg_len];
    _ = str(y, 0, cols, m, face(if (ed.msg_error) .err else .message), face(.bg), false);
    return null;
}

/// Rows the popup above the status line takes, its title's included.
fn popupRows(p: *const ed_mod.Popup) u16 {
    const n: u16 = @intCast(@min(p.lines.items.len, rows -| 4));
    return @min(n + @intFromBool(p.title.len > 0), rows -| 3);
}

fn drawPopup(ed: *Editor, cursor_y: u16, cursor_x: u16) void {
    const p = &ed.popup;
    if (!p.visible) return;
    if (p.at_cursor) {
        // Completion and hover: below the cursor, or above when there is
        // no room, at most p.room rows.
        const m: u16 = @intCast(@min(p.lines.items.len, p.room(rows)));
        var wmax: u16 = 10;
        const lo = @min(p.top, p.lines.items.len);
        for (p.lines.items[lo..@min(lo + m, p.lines.items.len)]) |l| wmax = @max(wmax, @as(u16, @intCast(@min(l.len + 2, 60))));
        const below = cursor_y + 1 + m < rows - 1;
        const y0: u16 = if (below) cursor_y + 1 else cursor_y -| m;
        const x0: u16 = @min(cursor_x, cols -| wmax);
        var i: u16 = 0;
        while (i < m) : (i += 1) {
            const sel = @as(i32, i) + @as(i32, @intCast(p.top)) == p.selected;
            const bg = face(if (sel) .popup_sel else .popup);
            fill(y0 + i, x0, x0 + wmax, bg);
            const idx = i + p.top;
            if (idx < p.lines.items.len) {
                const pt = popupPaint(p, idx);
                _ = str(y0 + i, x0 + 1, x0 + wmax, p.lines.items[idx], pt.fg, bg, pt.bold);
            }
        }
        return;
    }
    // Above the status line, the width of the screen: which-key, M-x. The
    // status line stays, as Emacs keeps the mode line above the minibuffer;
    // a long list (M-x over 100 commands) scrolls instead.
    const title_rows: u16 = if (p.title.len > 0) 1 else 0;
    const total = popupRows(p);
    const y0 = rows - 2 - total;
    if (title_rows == 1) {
        fill(y0, 0, cols, face(.status));
        _ = str(y0, 1, cols, p.title, face(.which_key), face(.status), true);
    }
    var i: u16 = 0;
    while (i + title_rows < total) : (i += 1) {
        const idx = i + p.top;
        const sel = @as(i32, @intCast(idx)) == p.selected;
        const bg = face(if (sel) .popup_sel else .popup);
        fill(y0 + title_rows + i, 0, cols, bg);
        if (idx < p.lines.items.len) {
            if (idx < p.paints.items.len and p.paints.items[idx] != null) {
                const pt = popupPaint(p, idx);
                _ = str(y0 + title_rows + i, 1, cols, p.lines.items[idx], pt.fg, bg, pt.bold);
            } else drawPopupLine(y0 + title_rows + i, p.lines.items[idx], bg);
        }
    }
}

/// Popup line idx's colour: its paint (popup! [text color bold?]), else text.
fn popupPaint(p: *const ed_mod.Popup, idx: usize) struct { fg: Rgb, bold: bool } {
    const pt = (if (idx < p.paints.items.len) p.paints.items[idx] else null) orelse return .{ .fg = face(.text), .bold = false };
    return .{ .fg = if (pt.face) |f| face(@fromBackingInt(f)) else pt.rgb, .bold = pt.bold };
}

/// A popup line may hold columns split by tabs (which-key's grid); each
/// tab starts the next column at a multiple of the column width.
fn drawPopupLine(y: u16, s: []const u8, bg: Rgb) void {
    var it = std.mem.splitScalar(u8, s, '\t');
    var x: u16 = 1;
    var first = true;
    while (it.next()) |part| {
        if (!first) x = ((x + 27) / 28) * 28;
        first = false;
        // "key  desc": the key in the which-key face.
        const sp = std.mem.indexOf(u8, part, "  ");
        if (sp) |k| {
            const c = str(y, x, cols, part[0..k], face(.which_key), bg, true);
            x = str(y, c, cols, part[k..], face(.text), bg, false);
        } else x = str(y, x, cols, part, face(.text), bg, false);
    }
}

fn drawSeparators(ed: *Editor) void {
    for (&ed.wins) |*w| {
        if (!w.used) continue;
        // A window not touching the right edge gets a bar after it.
        if (w.x + w.w < cols) {
            var r: u16 = 0;
            while (r < w.h) : (r += 1) put(w.y + r, w.x + w.w, .{ .cp = '│', .fg = face(.linenr), .bg = face(.bg) });
        }
    }
}

/// Syncs ed.cur with any terminal focus-in report (\x1b[I]) from a pair
/// terminal, so ed.cur is the single source of truth for focus. Leaving a
/// window that was in Insert or Replace returns it to Normal mode cleanly.
pub fn syncFocus(ed: *Editor, v: *Vim) void {
    const on = term.takeFocus() orelse return;
    const split_at = ed.pair_split;
    if (split_at == 0 or @intFromBool(ed.wins[ed.cur].y >= split_at) == on) return;
    for (&ed.wins, 0..) |*w, i| if (w.used and @intFromBool(w.y >= split_at) == on) {
        if (v.mode == .insert or v.mode == .replace) v.feed(keys.esc, true, false) catch {};
        ed.cur = @intCast(i);
        return;
    };
}

/// The windows in rows [r0..r1) whose buffer has a doc (set-doc!) that
/// still says what its lines are, for SGTG v2 to lay out in place of their
/// cells. None while text is being inserted or selected: those show the
/// buffer's own text, where the change and the region are. Nor under a
/// popup at the cursor, which sits by the cursor's cell; one above the
/// status line keeps its rows and the layout shows down to it. A window too
/// narrow for a layout keeps its cells.
var doc_views: [ed_mod.wins_max]doc_sgtg2.View = undefined;
fn docViews(ed: *Editor, r0: u16, r1: u16, editing_text: bool) []const doc_sgtg2.View {
    const p = &ed.popup;
    if (editing_text or (p.visible and p.at_cursor)) return &.{};
    const free = if (p.visible) rows -| 2 -| popupRows(p) else rows;
    var shown: usize = 0;
    for (&ed.wins) |*w| shown += @intFromBool(w.used);
    var n: usize = 0;
    for (&ed.wins, 0..) |*w, i| {
        if (!w.used or w.y < r0 or w.y >= r1 or w.y >= free or w.w < doc.min_cols) continue;
        const s = ed.slot(w.buf) orelse continue;
        const b = s.buf orelse continue;
        if (!s.doc.ok or s.doc.edits != b.edits) continue;
        doc_views[n] = .{
            .d = &s.doc,
            .x = w.x,
            .y = w.y - r0,
            .w = w.w,
            .h = @min(ed.textRows(w), r1 - w.y),
            .shown = free - w.y,
            .top = w.top,
            .cursor = text.lineOf(b, @min(w.cursor, b.len())),
            .select = ed.local(s, "cursorline"),
            .focus = if (shown == 1) .alone else if (i == ed.cur) .keys else .other,
            .hidden = ed.hidden(w.buf),
        };
        n += 1;
    }
    return doc_views[0..n];
}

/// Draws everything and writes what changed.
pub fn frame(ed: *Editor, v: *Vim) void {
    const z = trace.zone(@src(), "frame");
    defer z.end();
    defer trace.frame();
    const sz = term.size();
    // A pair: the screen is Tern's terminal over the pair's, as wide as
    // the narrower.
    const two = term.sizeOf(1);
    // A native surface (Kaj's SGTG v2) shows one terminal unless the pair's
    // pane also handed over its KAJ_NATIVE_FD. Without a pair surface, give
    // the top surface back so both draw as text (T582).
    if (two != null and sgtg2_backend.global.isActive() and !sgtg2_backend.pair.active) {
        sgtg2_backend.global.deinit();
        invalidate();
    }
    const top_rows = @min(sz.rows, rows_max -| 2);
    const r = if (two) |p| @min(top_rows + p.rows, rows_max) else @min(sz.rows, rows_max);
    const c = if (two) |p| @min(@min(sz.cols, p.cols), cols_max) else @min(sz.cols, cols_max);
    const sp: u16 = if (two != null) top_rows else r;
    if (r != rows or c != cols or r != ed.rows or c != ed.cols or sp != split) {
        rows = r;
        cols = c;
        ed.rows = r;
        ed.cols = c;
        split = sp;
        ed.pair_split = if (two != null) sp else 0;
        prev_valid = false;
        prev_pair_valid = false;
    }
    // Every frame: a split or close made from code (an ex command a
    // module runs) changes the layout without a resize. A walk of at
    // most 64 windows.
    ed.arrange();
    syncFocus(ed, v);
    for (grid[0..rows]) |*row| @memset(row[0..cols], .{});
    for (&ed.wins, 0..) |*w, i| if (w.used) drawWindow(ed, v, i, i == ed.cur);
    drawSeparators(ed);
    // The cursor: in the window, or on the command line.
    const w = ed.win();
    const b = ed.curBuf();
    const line = text.lineOf(b, @min(w.cursor, b.len()));
    const ts = ed.opts.tabstop;
    const gut = ed.gutter(ed.curSlot());
    const long = text.lineLen(b, line) > text.long_line_bytes;
    const col = if (long) w.cursor - text.start(b, line) else text.column(b, @min(w.cursor, b.len()), ts);
    const wrapped = ed.wraps(ed.curSlot());
    var cy: u16 = if (wrapped) w.cell_y else w.y + @as(u16, @intCast(@min(fold.count(ed.hidden(w.buf), w.top, line), ed.textRows(w) -| 1)));
    var cx: u16 = if (wrapped) w.cell_x else w.x + gut + @as(u16, @intCast(@min(col -| w.left, w.w)));
    const bottom = drawBottom(ed, v);
    if (glassAbove(ed)) clearBg(rows - 1, rows, 0, cols);
    drawPopup(ed, cy, cx);
    if (bottom) |x| {
        cy = rows - 1;
        cx = x;
    }
    if (sgtg2_backend.global.isActive()) {
        const cur_vis = switch (v.mode) {
            .insert, .replace => false,
            .cmdline => true,
            else => ed.local(ed.curSlot(), "cursor"),
        };
        const cur_style: u8 = switch (v.mode) {
            .cmdline => 1, // CURSOR_BAR
            else => 2, // CURSOR_UNDERLINE
        };
        if (term.cellSizeOf(0)) |px| sgtg2_backend.global.syncMetrics(px.w, px.h);
        sgtg2_backend.global.glass = ed.opts.glass;
        const editing_text = (v.mode == .insert or v.mode == .replace or v.mode == .visual or v.mode == .visual_line or v.mode == .visual_block);
        if (two != null and sgtg2_backend.pair.active) {
            const top_r = @min(split, rows);
            const bot_r = rows -| top_r;
            if (term.cellSizeOf(1)) |px| sgtg2_backend.pair.syncMetrics(px.w, px.h);
            sgtg2_backend.pair.glass = ed.opts.glass;
            sgtg2_backend.global.publishGridSlice(&grid, &prev, &prev_valid, 0, top_r, cols, cy, cx, cur_style, cur_vis and cy < top_r, docViews(ed, 0, top_r, editing_text));
            sgtg2_backend.pair.publishGridSlice(&grid, &prev, &prev_pair_valid, top_r, bot_r, cols, cy -| top_r, cx, cur_style, cur_vis and cy >= top_r, docViews(ed, top_r, rows, editing_text));
        } else {
            sgtg2_backend.global.publishGridSlice(&grid, &prev, &prev_valid, 0, rows, cols, cy, cx, cur_style, cur_vis, docViews(ed, 0, rows, editing_text));
        }
        return;
    }
    began = false;
    began_on = .{ false, false };
    // The cursor: an underscore, hidden while inserting; a bar on the
    // command line. With TERN_CELL_CURSOR, an underscore drawn in the cell
    // and the terminal's own cursor hidden throughout.
    const own = cellCursor();
    if (own and cy < rows and cx < cols and !grid[cy][cx].cont) grid[cy][cx].caret = switch (v.mode) {
        .insert, .replace => false,
        .cmdline => true,
        else => ed.local(ed.curSlot(), "cursor"),
    };
    if (prev_valid) scrollBands(ed);
    flushGrid();
    const mode: []const u8 = if (own) "\x1b[?25l" else switch (v.mode) {
        .insert, .replace => "\x1b[4 q\x1b[?25l",
        .cmdline => "\x1b[6 q\x1b[?25h",
        // nocursor: hidden; the cursor line marks the place.
        else => if (ed.local(ed.curSlot(), "cursor")) "\x1b[4 q\x1b[?25h" else "\x1b[4 q\x1b[?25l",
    };
    const same_cursor = if (shown_cursor) |s| s.y == cy and s.x == cx and s.mode.ptr == mode.ptr else false;
    if (began or !same_cursor) {
        // With a pair, the other terminal shows no cursor: hidden by begin.
        const cur_t = ttyOf(cy);
        if (split < rows) beginOn(cur_t ^ 1);
        beginOn(cur_t);
        term.print("\x1b[{d};{d}H", .{ rowOn(cy) + 1, cx + 1 });
        term.write(mode);
        shown_cursor = .{ .y = cy, .x = cx, .mode = mode };
    }
    // Each frame opened closes and goes out in one write, the cursor's
    // terminal last.
    const cur_t = ttyOf(cy);
    for ([_]u1{ cur_t ^ 1, cur_t }) |t| {
        if (syncOutput() and began_on[t]) {
            term.to(t);
            term.write("\x1b[?2026l");
        }
        term.flushTo(t);
    }
    term.to(0);
}

fn sgr(cell: Cell) void {
    term.print("\x1b[0;38;2;{d};{d};{d};", .{ cell.fg >> 16, (cell.fg >> 8) & 0xff, cell.fg & 0xff });
    sgrBg(cell);
    term.print("{s}{s}{s}{s}", .{
        if (cell.bold) ";1" else "",  if (cell.caret) ";4:1" else if (cell.under) ";4:3" else "", if (cell.italic) ";3" else "",
        if (cell.strike) ";9" else "",
    });
    const k = face(.cursor);
    if (cell.caret) term.print(";58:2::{d}:{d}:{d}", .{ k >> 16, (k >> 8) & 0xff, k & 0xff });
    term.write("m");
}

/// The background's SGR parameters: the terminal's default (49) for a
/// clear cell, else bg as 24-bit colour.
fn sgrBg(cell: Cell) void {
    if (cell.clear) term.write("49") else term.print("48;2;{d};{d};{d}", .{ cell.bg >> 16, (cell.bg >> 8) & 0xff, cell.bg & 0xff });
}

fn same(a: Cell, b: Cell) bool {
    return @as(u128, @bitCast(a)) == @as(u128, @bitCast(b));
}

/// A cell no frame draws: rows the terminal scrolled in are unknown
/// until written, so they hold this and differ from any cell.
const unknown = Cell{ .cp = std.math.maxInt(u21), .cont = true };

fn rowHash(row: []const Cell) u64 {
    var h = std.hash.Wyhash.init(0);
    for (row) |c| {
        const flags: u8 = @as(u8, @intFromBool(c.bold)) | @as(u8, @intFromBool(c.under)) << 1 | @as(u8, @intFromBool(c.italic)) << 2 | @as(u8, @intFromBool(c.strike)) << 3 | @as(u8, @intFromBool(c.cont)) << 4 | @as(u8, @intFromBool(c.clear)) << 5 | @as(u8, @intFromBool(c.caret)) << 6;
        const v = [_]u64{ c.cp, c.fg, c.bg, flags, c.img_row, c.img_col };
        h.update(std.mem.asBytes(&v));
    }
    return h.final();
}

/// A window across the whole width whose text rows are the last frame's
/// moved up or down (k, j, C-e, C-y, a transcript growing) is scrolled
/// by the terminal: DECSTBM sets the band, SD or SU moves it, and the
/// last frame's cells move with it, so damage tracking then writes only
/// the rows that came in and what truly changed (the cursor line, the
/// status line), not the whole window again.
fn scrollBands(ed: *Editor) void {
    var gh: [rows_max]u64 = undefined;
    var ph: [rows_max]u64 = undefined;
    for (&ed.wins) |*w| {
        if (!w.used or w.x != 0 or w.w != cols or w.h < 4) continue;
        const top: u16 = w.y;
        const n: u16 = @min(ed.textRows(w), rows -| top);
        // A band scrolls on one terminal: none across a pair's cut.
        if (top < split and top + n > split) continue;
        if (n < 3) continue;
        // Rows match by their text, not the gutter: relative numbers change
        // on every row a key moves, and the cell diff writes just those.
        const slot = ed.slot(w.buf) orelse continue;
        const gut = @min(ed.numberWidth(slot) + ed.signWidth(), cols - 1);
        for (0..n) |i| {
            gh[i] = rowHash(grid[top + i][gut..cols]);
            ph[i] = rowHash(prev[top + i][gut..cols]);
        }
        // Rows that already match where they are.
        var still: u16 = 0;
        for (0..n) |i| still += @intFromBool(gh[i] == ph[i]);
        if (still + 2 >= n) continue;
        // The shift d (rows moved down when positive) that leaves the
        // most rows matching; small shifts first, as a key moves one.
        var best_d: i32 = 0;
        var best: u16 = still;
        var d: i32 = 1;
        while (d < n) : (d += 1) {
            for ([_]i32{ d, -d }) |s| {
                var m: u16 = 0;
                for (0..n) |i| {
                    const from = @as(i32, @intCast(i)) - s;
                    if (from >= 0 and from < n and gh[i] == ph[@intCast(from)]) m += 1;
                }
                if (m > best) {
                    best = m;
                    best_d = s;
                }
            }
            // No larger shift can keep more rows than remain.
            if (best >= n - @as(u16, @intCast(d))) break;
        }
        // Worth it when it saves more than the scroll costs.
        if (best_d == 0 or best < still + 3) continue;
        const k: u16 = @intCast(@abs(best_d));
        beginOn(ttyOf(top));
        term.print("\x1b[{d};{d}r\x1b[{d}{s}\x1b[r", .{ rowOn(top) + 1, rowOn(top) + n, k, if (best_d > 0) "T" else "S" });
        if (best_d > 0) {
            var i: u16 = n;
            while (i > k) {
                i -= 1;
                @memcpy(prev[top + i][0..cols], prev[top + i - k][0..cols]);
            }
            for (0..k) |j| @memset(prev[top + j][0..cols], unknown);
        } else {
            for (0..n - k) |i| @memcpy(prev[top + i][0..cols], prev[top + i + k][0..cols]);
            for (n - k..n) |j| @memset(prev[top + j][0..cols], unknown);
        }
    }
}

fn flushGrid() void {
    const z = trace.zone(@src(), "flush");
    defer z.end();
    var last: ?Cell = null;
    var r: u16 = 0;
    while (r < rows) : (r += 1) {
        // Most rows of a frame are as they were: one compare skips them.
        if (prev_valid and std.mem.eql(u8, std.mem.sliceAsBytes(grid[r][0..cols]), std.mem.sliceAsBytes(prev[r][0..cols]))) continue;
        var c: u16 = 0;
        var at: ?u16 = null;
        while (c < cols) : (c += 1) {
            const cell = grid[r][c];
            if (prev_valid and same(cell, prev[r][c])) {
                at = null;
                continue;
            }
            if (cell.cont) continue;
            if (term.out_to != ttyOf(r)) last = null;
            beginOn(ttyOf(r));
            if (at == null or at.? != c) term.print("\x1b[{d};{d}H", .{ rowOn(r) + 1, c + 1 });
            if (last) |l| {
                if (l.bold != cell.bold or l.under != cell.under or l.italic != cell.italic or l.strike != cell.strike or l.caret != cell.caret) {
                    sgr(cell);
                } else if (l.fg != cell.fg and (l.bg != cell.bg or l.clear != cell.clear)) {
                    term.print("\x1b[38;2;{d};{d};{d};", .{ cell.fg >> 16, (cell.fg >> 8) & 0xff, cell.fg & 0xff });
                    sgrBg(cell);
                    term.write("m");
                } else if (l.fg != cell.fg) {
                    term.print("\x1b[38;2;{d};{d};{d}m", .{ cell.fg >> 16, (cell.fg >> 8) & 0xff, cell.fg & 0xff });
                } else if (l.bg != cell.bg or l.clear != cell.clear) {
                    term.write("\x1b[");
                    sgrBg(cell);
                    term.write("m");
                }
            } else sgr(cell);
            last = cell;
            var buf: [4]u8 = undefined;
            const n = std.unicode.utf8Encode(cell.cp, &buf) catch 1;
            term.write(buf[0..n]);
            if (cell.img_row > 0) {
                // Every placeholder names its row and column, so a cell
                // redrawn alone by damage tracking still shows its part.
                const marks = [_]u21{ img_diacritics[@min(cell.img_row - 1, img_diacritics.len - 1)], img_diacritics[@min(cell.img_col, img_diacritics.len - 1)] };
                for (marks) |m| {
                    const k = std.unicode.utf8Encode(m, &buf) catch 0;
                    term.write(buf[0..k]);
                }
            }
            at = c + @as(u16, if (text.width(cell.cp) == 2) 2 else 1);
        }
        @memcpy(prev[r][0..cols], grid[r][0..cols]);
    }
    for ([_]u1{ 0, 1 }) |t| if (began_on[t]) {
        term.to(t);
        term.write("\x1b[0m");
    };
    prev_valid = true;
}

const piece = @import("../core/piece.zig");

/// The state at line l's start, lexed from the top, as reference.
fn lexFromTop(lang: ed_mod.Lang, b: *const Buffer, l: u64, line: *std.ArrayList(u8), cls: *std.ArrayList(lex.Class)) !lex.State {
    var st: lex.State = 0;
    var k: u64 = 0;
    while (k < l) : (k += 1) {
        const n = @min(text.lineLen(b, k), 4096);
        try line.resize(std.testing.allocator, n);
        const s = b.read(text.start(b, k), line.items[0..n]);
        try cls.resize(std.testing.allocator, s.len);
        st = lex.line(lang, s, st, cls.items);
    }
    return st;
}

test "property: through random edits and draws, the lexer cache gives each line the state a lex from the top gives" {
    const t = std.testing;
    const seed = test_seed.get(412);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    // Tokens that open and close multi-line states in all supported languages.
    const toks = [_][]const u8{
        "/*", "*/", "\"", "\\", "//", "\n", "x", " ", "'", "\\\\",
        "\"\"\"", "'''", "#", ";", "(", "\n\n", "r#\"", "\"#",
        "```", "~~~", "#+begin_src clojure", "#+end_src", "╭─ clojure", "╰─",
        "<!--", "-->", "`",
    };
    const langs = [_]ed_mod.Lang{ .c, .zig, .rust, .python, .clojure, .markdown, .org, .js, .sh, .html, .css };
    var line: std.ArrayList(u8) = .empty;
    defer line.deinit(t.allocator);
    var cls: std.ArrayList(lex.Class) = .empty;
    defer cls.deinit(t.allocator);
    const trials = test_seed.scale(300);
    for (0..trials) |_| {
        const lang = langs[r.uintLessThan(usize, langs.len)];
        var init: std.ArrayList(u8) = .empty;
        defer init.deinit(t.allocator);
        for (0..r.uintLessThan(usize, 300)) |_| try init.appendSlice(t.allocator, toks[r.uintLessThan(usize, toks.len)]);
        var pool = piece.Pool{};
        const b = try Buffer.initBytes(&pool, init.items, false);
        defer b.deinit();
        var slot: ed_mod.BufSlot = .{ .buf = b, .lang = lang };
        defer slot.lex.deinit(gpa);
        for (0..80) |_| {
            switch (r.uintLessThan(u8, 3)) {
                0 => try b.insert(r.uintAtMost(u64, b.len()), toks[r.uintLessThan(usize, toks.len)]),
                1 => if (b.len() > 0) {
                    const at = r.uintLessThan(u64, b.len());
                    try b.delete(at, @min(r.uintAtMost(u64, 6), b.len() - at));
                },
                else => {},
            }
            // A screen's worth of lines from a random top, drawn as prepLine does.
            const n = text.lines(b);
            const top = r.uintLessThan(u64, n);
            var l = top;
            while (l < @min(n, top + 12)) : (l += 1) {
                const want = try lexFromTop(lang, b, l, &line, &cls);
                const st = lexState(&slot, b, l);
                try t.expectEqual(want, st);
                const len = @min(text.lineLen(b, l), 4096);
                try line.resize(t.allocator, len);
                const s = b.read(text.start(b, l), line.items[0..len]);
                try cls.resize(t.allocator, s.len);
                noteLexed(&slot, l, lex.line(lang, s, st, cls.items));
            }
        }
    }
}

/// Test oracle: the visual rows from w's first row to its buffer's end, at
/// most limit, counted with a fresh wrap.Rows (no folds, no conceal) or by
/// lines, apart from the rows drawing shares.
fn oracleRows(ed: *Editor, w: *ed_mod.Window, text_w: u16, limit: u64) !u64 {
    const s = ed.slot(w.buf).?;
    const b = s.buf.?;
    if (!ed.wraps(s)) return @min(text.lastLine(b) - @min(w.top, text.lastLine(b)) + 1, limit);
    var r = wrap.Rows.init(std.testing.allocator, b, text_w, ed.opts.tabstop);
    defer r.deinit();
    try r.at(topPos(ed, w, b));
    var n: u64 = 1;
    while (n < limit and try r.next()) n += 1;
    return n;
}

/// Test oracle: whether w's cursor is on one of its rows.
fn oracleCursorShown(ed: *Editor, w: *ed_mod.Window, text_w: u16) !bool {
    return try oracleCursorRow(ed, w, text_w) != null;
}

/// Test oracle: the row of w's cursor, or null when it is not on one.
fn oracleCursorRow(ed: *Editor, w: *ed_mod.Window, text_w: u16) !?u64 {
    const s = ed.slot(w.buf).?;
    const b = s.buf.?;
    const h: u64 = ed.textRows(w);
    const cur = @min(w.cursor, b.len());
    if (!ed.wraps(s)) {
        const l = text.lineOf(b, cur);
        return if (l >= w.top and l < w.top + h) l - w.top else null;
    }
    var r = wrap.Rows.init(std.testing.allocator, b, text_w, ed.opts.tabstop);
    defer r.deinit();
    try r.at(topPos(ed, w, b));
    var n: u64 = 0;
    while (n < h) : (n += 1) {
        if (r.holds(cur)) return n;
        if (!try r.next()) return null;
    }
    return null;
}

/// Test oracle: where w's first row starts.
fn oracleStart(ed: *Editor, w: *ed_mod.Window, b: *const Buffer) u64 {
    return if (ed.wraps(ed.slot(w.buf).?)) topPos(ed, w, b) else text.start(b, @min(w.top, text.lastLine(b)));
}

fn layoutAll(ed: *Editor) void {
    ed.arrange();
    for (&ed.wins) |*w| if (w.used) {
        const s = ed.slot(w.buf) orelse continue;
        layout(ed, w, w.w -| ed.gutter(s), false);
    };
}

fn randomText(r: std.Random, out: *std.ArrayList(u8), lines: usize) !void {
    const words = [_][]const u8{ "a", "word", "wrapped", "words", "T442", "transcript", "\t", "é" };
    for (0..lines) |_| {
        // Mostly short lines, some long enough to wrap several times.
        const n = if (r.uintLessThan(u8, 4) == 0) r.uintLessThan(usize, 60) else r.uintLessThan(usize, 6);
        for (0..n) |k| {
            if (k > 0) try out.append(std.testing.allocator, ' ');
            try out.appendSlice(std.testing.allocator, words[r.uintLessThan(usize, words.len)]);
        }
        try out.append(std.testing.allocator, '\n');
    }
}

test "property: a bottom-anchored window keeps its end on its bottom row through resizes, splits opened and closed, buffers shown, new and shorter text (T442)" {
    const t = std.testing;
    const seed = test_seed.get(442);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const tabstops = [_]u8{ 2, 4, 8 };
    const trials = test_seed.scale(150);
    for (0..trials) |_| {
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        ed.opts.scrolloff = r.uintLessThan(u8, 9);
        ed.opts.tabstop = tabstops[r.uintLessThan(usize, tabstops.len)];
        var init: std.ArrayList(u8) = .empty;
        defer init.deinit(t.allocator);
        try randomText(r, &init, r.uintLessThan(usize, 80));
        const h = try ed.scratch("*view*", init.items);
        const other = try ed.scratch("*oilfm*", "a\nb\n");
        ed.cols = 6 + r.uintLessThan(u16, 155);
        ed.rows = 3 + r.uintLessThan(u16, 52);
        ed.arrange();
        ed.show(h);
        const s = ed.slot(h).?;
        s.wrap = r.boolean();
        const b = s.buf.?;
        const w = &ed.wins[ed.cur];
        const w0 = ed.cur;
        w.cursor = text.start(b, text.lastLine(b));
        layoutAll(ed);
        for (0..60) |_| {
            const tw0 = w.w -| ed.gutter(s);
            const rows0: u64 = ed.textRows(w);
            const n0 = try oracleRows(ed, w, tw0, rows0 + 1);
            // Shows its end with no blank row it could fill.
            const anchored = rows0 > 0 and n0 <= rows0 and (n0 == rows0 or oracleStart(ed, w, b) == 0);
            const top0 = .{ w.top, oracleStart(ed, w, b) };
            var on_purpose = false;
            var noop = false;
            var geometry = false;
            const act = r.uintLessThan(u8, 10);
            switch (act) {
                0 => {
                    ed.cols = 6 + r.uintLessThan(u16, 155);
                    ed.rows = 3 + r.uintLessThan(u16, 52);
                    geometry = true;
                },
                // A side or stacked split showing another buffer (oilfm), or
                // closing it.
                1 => {
                    if (ed.windowCount() == 1) {
                        try ed.split(if (r.boolean()) .cols else .rows);
                        ed.show(other);
                    } else {
                        _ = ed.closeWindow();
                    }
                    geometry = true;
                },
                // Text added at the end, as append! adds it.
                2 => {
                    const follow = text.lineOf(b, @min(w.cursor, b.len())) >= text.lastLine(b);
                    var more: std.ArrayList(u8) = .empty;
                    defer more.deinit(t.allocator);
                    try randomText(r, &more, 1 + r.uintLessThan(usize, 8));
                    try b.insert(b.len(), more.items);
                    if (follow) w.cursor = text.start(b, text.lastLine(b));
                },
                // Shorter text, as a view redrawn wider (varv's rewrap!).
                3 => if (b.len() > 0) {
                    const at = r.uintAtMost(u64, b.len());
                    try b.delete(at, b.len() - at);
                    // The cursor stays on a line, as the engine keeps it.
                    w.cursor = @min(w.cursor, text.nul(b, text.lastLine(b)));
                },
                4 => w.cursor = text.start(b, text.lastLine(b)),
                5 => w.cursor = text.start(b, r.uintAtMost(u64, text.lastLine(b))),
                6 => {
                    s.wrap = !(s.wrap orelse false);
                    geometry = true;
                },
                // zt: past the end on purpose.
                7 => {
                    w.top = text.lineOf(b, @min(w.cursor, b.len()));
                    w.top_skip = 0;
                    on_purpose = true;
                },
                // Another buffer in this window, then this one again.
                8 => if (ed.cur == w0) {
                    ed.show(other);
                    layoutAll(ed);
                    ed.cols = 20 + r.uintLessThan(u16, 140);
                    ed.arrange();
                    layoutAll(ed);
                    ed.show(h);
                    geometry = true;
                },
                else => noop = true,
            }
            layoutAll(ed);
            const tw = w.w -| ed.gutter(s);
            const nrows: u64 = ed.textRows(w);
            const crow = try oracleCursorRow(ed, w, tw);
            try t.expect(crow != null);
            const n = try oracleRows(ed, w, tw, nrows + 1);
            const at_start = oracleStart(ed, w, b) == 0;
            const anchored_after = nrows > 0 and n <= nrows and (n == nrows or at_start);
            try t.expectEqual(anchored_after, w.anchored);
            // No blank row under the end that lines above could fill: after
            // any change to the window, and in an anchored one after any
            // change but zt.
            if (geometry or (anchored and !on_purpose)) try t.expect(n >= nrows or at_start);
            // An anchored window keeps its end on its bottom row through a
            // change to the window, unless its cursor holds the view.
            const so = @min(ed.opts.scrolloff, (nrows -| 1) / 2);
            if (geometry and anchored) try t.expect(n == nrows or (n < nrows and at_start) or crow.? <= so);
            // Nothing changed: the view stays put, past the end or not.
            if (noop) try t.expect(top0[0] == w.top and top0[1] == oracleStart(ed, w, b));
        }
    }
}

test "a window scrolled past its end on purpose (zt) stays put through keys and new text, until its window changes" {
    const t = std.testing;
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.cols = 40;
    ed.rows = 12;
    var init: std.ArrayList(u8) = .empty;
    defer init.deinit(t.allocator);
    for (0..30) |i| try init.print(t.allocator, "line {d}\n", .{i});
    const h = try ed.scratch("*view*", init.items);
    ed.arrange();
    ed.show(h);
    const b = ed.buffer(h).?;
    const w = ed.win();
    w.cursor = text.start(b, text.lastLine(b));
    layoutAll(ed);
    try t.expect(w.anchored);
    // zt on the last line (scrolloff keeps a few lines above the cursor).
    w.top = text.lastLine(b);
    layoutAll(ed);
    const z = w.top;
    try t.expect(z + ed.textRows(w) > text.lines(b));
    layoutAll(ed);
    try t.expectEqual(z, w.top);
    try t.expect(!w.anchored);
    // Typing past it keeps it there, as in Vim.
    try b.insert(b.len(), "x");
    layoutAll(ed);
    try t.expectEqual(z, w.top);
    // A resize fills the blank rows: anchored again.
    ed.rows = 16;
    layoutAll(ed);
    try t.expect(w.anchored and w.top < z);
    try t.expectEqual(@as(u64, ed.textRows(w)), text.lastLine(b) - w.top + 1);
}

/// A pseudo-terminal of ROWS by COLS for the tests: the slave is the
/// terminal Tern writes to, the master (non-blocking) reads what it got.
fn testPty(rows_: u16, cols_: u16) !struct { master: std.posix.fd_t, slave: std.posix.fd_t } {
    const linux = std.os.linux;
    const m = try sys.openZ("/dev/ptmx", .{ .ACCMODE = .RDWR, .NOCTTY = true, .NONBLOCK = true }, 0);
    var unlock: c_int = 0;
    _ = linux.ioctl(m, linux.T.IOCSPTLCK, @intFromPtr(&unlock));
    var n: c_uint = 0;
    _ = linux.ioctl(m, linux.T.IOCGPTN, @intFromPtr(&n));
    var name: [32]u8 = undefined;
    const path = try std.fmt.bufPrintSentinel(&name, "/dev/pts/{d}", .{n}, 0);
    const s = try sys.openZ(path, .{ .ACCMODE = .RDWR, .NOCTTY = true }, 0);
    var ws = std.posix.winsize{ .row = rows_, .col = cols_, .xpixel = 0, .ypixel = 0 };
    _ = linux.ioctl(s, linux.T.IOCSWINSZ, @intFromPtr(&ws));
    return .{ .master = m, .slave = s };
}

/// What the terminal at master m got since last read.
fn drain(m: std.posix.fd_t, out: *std.ArrayList(u8)) !void {
    out.clearRetainingCapacity();
    var buf: [16 * 1024]u8 = undefined;
    while (true) {
        const n = std.posix.read(m, &buf) catch break;
        if (n == 0) break;
        try out.appendSlice(std.testing.allocator, buf[0..n]);
    }
}

fn countOf(hay: []const u8, needle: []const u8) usize {
    return std.mem.count(u8, hay, needle);
}

test "with TERN_CELL_CURSOR no frame shows the terminal's cursor; normal mode draws it as the cursor cell's underline (T579)" {
    // The Cmd+I popup's Ghostty starts with its cursor invisible, so it
    // has nothing to flash before Tern's first frame: Tern draws the cursor.
    const t = std.testing;
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const h = try ed.scratch("*input*", "one\ntwo\n");
    ed.show(h);
    var v = engine.Vim{ .ed = ed };
    const tty = try testPty(8, 40);
    defer for ([_]std.posix.fd_t{ tty.master, tty.slave }) |fd| sys.close(fd);
    const saved = term.fd_out;
    defer term.fd_out = saved;
    term.fd_out = .{ tty.slave, -1 };
    const saved_own = cell_cursor;
    defer cell_cursor = saved_own;
    defer invalidate();
    var got: std.ArrayList(u8) = .empty;
    defer got.deinit(t.allocator);
    const caret_sgr = "4:1;58:2::";
    for ([_]bool{ true, false }) |own| {
        cell_cursor = own;
        invalidate();
        // The popup's first frame is in insert mode; then normal on line 2,
        // the command line, insert again.
        const steps = [_]engine.Mode{ .insert, .normal, .cmdline, .insert };
        for (steps, 0..) |m, i| {
            v.mode = m;
            if (i == 1) ed.win().cursor = text.start(ed.curBuf(), 1) + 1;
            frame(ed, &v);
            try drain(tty.master, &got);
            var carets: usize = 0;
            for (grid[0..rows]) |row| for (row[0..cols]) |c| {
                if (c.caret) carets += 1;
            };
            if (own) {
                try t.expectEqual(@as(usize, 0), countOf(got.items, "\x1b[?25h"));
                try t.expectEqual(@as(usize, if (m == .insert) 0 else 1), carets);
                // A caret appears with its underline and goes when it moves off.
                if (m == .normal) try t.expect(countOf(got.items, caret_sgr) == 1);
                if (m == .normal) try t.expect(grid[1][1 + ed.gutter(ed.curSlot())].caret);
            } else {
                try t.expectEqual(@as(usize, 0), carets);
                try t.expectEqual(@as(usize, 0), countOf(got.items, caret_sgr));
                if (m == .normal) try t.expect(countOf(got.items, "\x1b[?25h") == 1);
            }
        }
    }
}

test "a pair's frame goes to each terminal as one write, whole inside synchronized output (T470)" {
    const t = std.testing;
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    var init: std.ArrayList(u8) = .empty;
    defer init.deinit(t.allocator);
    for (0..40) |i| try init.print(t.allocator, "line {d} of the buffer\n", .{i});
    const h = try ed.scratch("*view*", init.items);
    ed.show(h);
    var v = engine.Vim{ .ed = ed };
    const top = try testPty(8, 40);
    const bot = try testPty(6, 40);
    defer for ([_]std.posix.fd_t{ top.master, top.slave, bot.master, bot.slave }) |fd| sys.close(fd);
    const saved = term.fd_out;
    defer term.fd_out = saved;
    term.fd_out = .{ top.slave, bot.slave };
    defer invalidate();
    invalidate();
    var got: [2]std.ArrayList(u8) = .{ .empty, .empty };
    defer for (&got) |*g| g.deinit(t.allocator);
    // The first frame paints both; then a key that changes rows on both.
    for (0..3) |k| {
        if (k == 1) ed.win().cursor = text.start(ed.curBuf(), 9);
        if (k == 2) try ed.curBuf().insert(0, "changed ");
        const before = term.writes;
        frame(ed, &v);
        try drain(top.master, &got[0]);
        try drain(bot.master, &got[1]);
        for (0..2) |i| {
            const s = got[i].items;
            try t.expect(s.len > 0);
            try t.expectEqual(@as(u64, 1), term.writes[i] - before[i]);
            try t.expectEqual(@as(usize, 1), countOf(s, "\x1b[?2026h"));
            try t.expectEqual(@as(usize, 1), countOf(s, "\x1b[?2026l"));
            try t.expect(std.mem.startsWith(u8, s, "\x1b[?2026h"));
            try t.expect(std.mem.endsWith(u8, s, "\x1b[?2026l"));
        }
    }
    try t.expectEqual(@as(u1, 0), term.out_to);
    // A frame that changes nothing writes nothing.
    const idle = term.writes;
    frame(ed, &v);
    try t.expect(std.mem.eql(u64, &idle, &term.writes));
    // Without a pair, one write to Tern's own terminal.
    term.fd_out[1] = -1;
    invalidate();
    const alone = term.writes;
    frame(ed, &v);
    try drain(top.master, &got[0]);
    try t.expectEqual(@as(u64, 1), term.writes[0] - alone[0]);
    try t.expect(std.mem.startsWith(u8, got[0].items, "\x1b[?2026h") and std.mem.endsWith(u8, got[0].items, "\x1b[?2026l"));
}

test "a pair under a native surface gives the surface back and draws both panes as text (T582)" {
    // Under Kaj, Tern draws on an SGTG v2 surface; a pair's pane is a
    // terminal. Before: the frame went whole to the surface, the pair's
    // pane stayed blank. Now: detach_surface, then text to both terminals.
    const t = std.testing;
    const proto = @import("sgtg2");
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const h = try ed.scratch("*view*", "top line\nmiddle\nbottom line\n");
    ed.show(h);
    var v = engine.Vim{ .ed = ed };
    var sv: [2]i32 = undefined;
    try t.expectEqual(@as(usize, 0), std.os.linux.socketpair(std.os.linux.AF.UNIX, std.os.linux.SOCK.STREAM | std.os.linux.SOCK.CLOEXEC, 0, &sv));
    defer _ = std.os.linux.close(sv[1]);
    const saved_backend = sgtg2_backend.global;
    defer {
        sgtg2_backend.global.deinit();
        sgtg2_backend.global = saved_backend;
    }
    sgtg2_backend.global = .{ .probed = true };
    try t.expect(sgtg2_backend.global.attachSocket(sv[0], true));
    var buf: [256]u8 = undefined;
    var fds: [proto.MAX_CTRL_FDS]i32 = @splat(-1);
    const bind = try proto.recvMsgWithFds(sv[1], &buf, &fds);
    for (fds[0..bind.fd_count]) |fd| _ = std.os.linux.close(fd);
    try t.expectEqual(@intFromEnum(proto.KajOp.native_bind), bind.hdr.opcode);

    const top = try testPty(8, 40);
    const bot = try testPty(6, 40);
    defer for ([_]std.posix.fd_t{ top.master, top.slave, bot.master, bot.slave }) |fd| sys.close(fd);
    const saved = term.fd_out;
    defer term.fd_out = saved;
    term.fd_out = .{ top.slave, bot.slave };
    defer invalidate();
    invalidate();
    frame(ed, &v);

    try t.expect(!sgtg2_backend.global.active);
    const det = try proto.recvMsgWithFds(sv[1], &buf, &fds);
    try t.expectEqual(@intFromEnum(proto.KajOp.detach_surface), det.hdr.opcode);
    var got: [2]std.ArrayList(u8) = .{ .empty, .empty };
    defer for (&got) |*g| g.deinit(t.allocator);
    try drain(top.master, &got[0]);
    try drain(bot.master, &got[1]);
    try t.expect(std.mem.indexOf(u8, got[0].items, "top line") != null);
    // The pair's pane gets its rows: the bottom of the screen, the command line.
    try t.expect(got[1].items.len > 0);
    try t.expect(std.mem.startsWith(u8, got[1].items, "\x1b[?2026h"));
}

test "a pair with its own SGTG v2 surface keeps both panes native and splits rows across them" {
    const t = std.testing;
    const proto = @import("sgtg2");
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const h = try ed.scratch("*view*", "top line\nmiddle\nbottom line\n");
    ed.show(h);
    var v = engine.Vim{ .ed = ed };

    var sv0: [2]i32 = undefined;
    var sv1: [2]i32 = undefined;
    try t.expectEqual(@as(usize, 0), std.os.linux.socketpair(std.os.linux.AF.UNIX, std.os.linux.SOCK.STREAM | std.os.linux.SOCK.CLOEXEC, 0, &sv0));
    defer _ = std.os.linux.close(sv0[1]);
    try t.expectEqual(@as(usize, 0), std.os.linux.socketpair(std.os.linux.AF.UNIX, std.os.linux.SOCK.STREAM | std.os.linux.SOCK.CLOEXEC, 0, &sv1));
    defer _ = std.os.linux.close(sv1[1]);

    const saved0 = sgtg2_backend.global;
    const saved1 = sgtg2_backend.pair;
    defer {
        sgtg2_backend.pair.deinit();
        sgtg2_backend.global.deinit();
        sgtg2_backend.global = saved0;
        sgtg2_backend.pair = saved1;
    }
    sgtg2_backend.global = .{ .probed = true };
    sgtg2_backend.pair = .{ .probed = true, .sid_hi = 0x54455250_00000000 };
    try t.expect(sgtg2_backend.global.attachSocket(sv0[0], true));
    try t.expect(sgtg2_backend.pair.attachSocket(sv1[0], true));
    var buf: [256]u8 = undefined;
    var fds: [proto.MAX_CTRL_FDS]i32 = @splat(-1);
    for ([_]i32{ sv0[1], sv1[1] }) |peer| {
        const bind = try proto.recvMsgWithFds(peer, &buf, &fds);
        for (fds[0..bind.fd_count]) |fd| _ = std.os.linux.close(fd);
        try t.expectEqual(@intFromEnum(proto.KajOp.native_bind), bind.hdr.opcode);
    }

    const top = try testPty(8, 40);
    const bot = try testPty(6, 40);
    defer for ([_]std.posix.fd_t{ top.master, top.slave, bot.master, bot.slave }) |fd| sys.close(fd);
    const saved = term.fd_out;
    defer term.fd_out = saved;
    term.fd_out = .{ top.slave, bot.slave };
    defer invalidate();
    invalidate();
    frame(ed, &v);

    try t.expect(sgtg2_backend.global.active);
    try t.expect(sgtg2_backend.pair.active);
    const s0 = &sgtg2_backend.global.slab.?.slots[sgtg2_backend.global.slab.?.hdr.published_slot];
    const s1 = &sgtg2_backend.pair.slab.?.slots[sgtg2_backend.pair.slab.?.hdr.published_slot];
    try t.expectEqual(@as(u16, 8), s0.meta.rows);
    try t.expectEqual(@as(u16, 6), s1.meta.rows);
    try t.expectEqual(@as(u16, 40), s0.meta.cols);
    try t.expectEqual(@as(u16, 40), s1.meta.cols);
}

test "a pair attached shows no blank screen before its first frame, and its first frame is whole (T470)" {
    const t = std.testing;
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    var v = engine.Vim{ .ed = ed };
    const top = try testPty(8, 40);
    const bot = try testPty(6, 40);
    defer for ([_]std.posix.fd_t{ top.master, top.slave, bot.master }) |fd| sys.close(fd);
    const saved = term.fd_out;
    defer term.fd_out = saved;
    term.fd_out[0] = top.slave;
    defer invalidate();
    try term.attach(bot.slave, bot.slave);
    defer term.detach();
    var got: std.ArrayList(u8) = .empty;
    defer got.deinit(t.allocator);
    try drain(bot.master, &got);
    // Before the first frame: only keyboard/focus setup, no alternate screen or clear.
    try t.expect(countOf(got.items, "\x1b[>1u") == 1);
    try t.expect(countOf(got.items, "\x1b[?1004h") == 1);
    try t.expect(countOf(got.items, "\x1b[?1049h") == 0);
    try t.expect(countOf(got.items, "\x1b[2J") == 0);
    got.clearRetainingCapacity();
    invalidate();
    frame(ed, &v);
    try drain(bot.master, &got);
    const s = got.items;
    try t.expect(std.mem.startsWith(u8, s, "\x1b[?2026h"));
    try t.expect(std.mem.endsWith(u8, s, "\x1b[?2026l"));
    try t.expect(countOf(s, "\x1b[?1049h") == 1);
    try t.expect(countOf(s, "\x1b[2J") == 0);
}

test "property: a window with a doc publishes the doc's layout whatever gutter Tern draws, and an idle redraw publishes nothing (T623, T680)" {
    // Through the real frame: a buffer with a doc (set-doc!) in a window
    // whose sign column and line numbers vary. The Inbox once read its
    // cards back out of the cells, and a two-column gutter broke it.
    // Oracle (model): doc.layout of the doc for the window's text area
    // alone; the published spans in the window are exactly its texts, in
    // its columns, with no cell text left under them; and a second frame
    // of the same state publishes no frame.
    const t = std.testing;
    const proto = @import("sgtg2");
    const seed = test_seed.get(623);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const out = try gpa.create(doc.Out);
    defer gpa.destroy(out);
    const trials = test_seed.scale(40);
    var compared: usize = 0;
    var narrow: usize = 0;
    var at_cursor: usize = 0;
    var beside: usize = 0;
    for (0..trials) |trial| {
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        ed.opts.signcolumn = r.boolean();
        ed.opts.number = r.boolean();
        ed.opts.relativenumber = ed.opts.number and r.boolean();
        const rows_n = r.intRangeAtMost(u16, 8, 40);
        // A few too narrow for a layout: those keep their cells.
        const cols_n = if (r.uintLessThan(u8, 5) == 0) r.intRangeAtMost(u16, 16, 23) else r.intRangeAtMost(u16, 24, 240);
        var txt: std.ArrayList(u8) = .empty;
        defer txt.deinit(t.allocator);
        var d: doc.Doc = .{};
        const lines = try doc.genDoc(r, &d, gpa);
        for (0..lines) |i| try txt.print(t.allocator, "{s}line {d}", .{ if (i > 0) "\n" else "", i });
        const h = try ed.scratch("*varv threads*", txt.items);
        const s = ed.slot(h).?;
        d.edits = s.buf.?.edits;
        s.doc = d;
        defer s.doc.deinit(gpa);
        ed.show(h);
        const w = ed.win();
        w.cursor = text.start(s.buf.?, r.uintLessThan(u64, lines));
        var v = engine.Vim{ .ed = ed };
        var sv: [2]i32 = undefined;
        try t.expectEqual(@as(usize, 0), std.os.linux.socketpair(std.os.linux.AF.UNIX, std.os.linux.SOCK.STREAM | std.os.linux.SOCK.CLOEXEC, 0, &sv));
        defer _ = std.os.linux.close(sv[1]);
        const saved_backend = sgtg2_backend.global;
        defer {
            sgtg2_backend.global.deinit();
            sgtg2_backend.global = saved_backend;
        }
        sgtg2_backend.global = .{ .probed = true };
        try t.expect(sgtg2_backend.global.attachSocket(sv[0], true));
        var buf: [256]u8 = undefined;
        var fds: [proto.MAX_CTRL_FDS]i32 = @splat(-1);
        const bind = try proto.recvMsgWithFds(sv[1], &buf, &fds);
        for (fds[0..bind.fd_count]) |fd| _ = std.os.linux.close(fd);
        const pty = try testPty(rows_n, cols_n);
        defer for ([_]std.posix.fd_t{ pty.master, pty.slave }) |fd| sys.close(fd);
        const saved = term.fd_out;
        defer term.fd_out = saved;
        term.fd_out = .{ pty.slave, -1 };
        defer invalidate();
        invalidate();
        frame(ed, &v);
        try t.expect(sgtg2_backend.global.active);
        const slab = sgtg2_backend.global.slab.?;
        const gen = slab.hdr.pub_gen;
        const slot = &slab.slots[slab.hdr.published_slot];
        if (cols_n < 24) {
            var text_cells: usize = 0;
            for (slot.cells[0 .. @as(usize, slot.meta.cols) * ed.textRows(w)]) |cell| text_cells += @intFromBool(cell.cp != ' ' and cell.cp != 0);
            try t.expect(text_cells > 0);
            narrow += 1;
            continue;
        }
        // The frame scrolled the window to its cursor; the model lays out from there.
        const tr = ed.textRows(w);
        doc.layout(&s.doc, .{ .w = w.w, .h = tr, .top = w.top, .cursor = text.lineOf(s.buf.?, w.cursor), .select = ed.local(s, "cursorline"), .hidden = ed.hidden(h) }, out);
        const cw: f32 = @floatFromInt(sgtg2_backend.global.cell_w);
        const ch: f32 = @floatFromInt(sgtg2_backend.global.cell_h);
        const clip_x: i16 = @intFromFloat(@as(f32, @floatFromInt(w.x)) * cw);
        const clip_y: i16 = @intFromFloat(@as(f32, @floatFromInt(w.y)) * ch);
        errdefer test_seed.reportCase(seed, trial, "the published window is not the doc's layout");
        var k: usize = 0;
        for (slot.spans[0..slot.meta.span_count]) |*sp| {
            if (sp.clip_x != clip_x or sp.clip_y != clip_y) continue;
            if (k >= out.n_text) return error.TestUnexpectedResult;
            const want = out.texts[k];
            try t.expectEqualStrings(want.bytes, proto.spanText(slot, &slot.meta, sp) orelse "");
            try t.expectEqual((@as(f32, @floatFromInt(w.x)) + @as(f32, @floatFromInt(want.col))) * cw, sp.x_px);
            // Inside the window's text columns, whatever its gutter.
            try t.expect(want.col + want.cols <= w.w);
            k += 1;
        }
        // All of it, unless the slot ran out of room for spans.
        if (slot.meta.span_count < proto.MAX_SPANS) try t.expectEqual(out.n_text, k);
        compared += k;
        // No cell text left under the layout.
        const sc: usize = slot.meta.cols;
        for (w.y..@min(w.y + tr, slot.meta.rows)) |row| {
            for (w.x..@min(w.x + w.w, sc)) |col| try t.expect(slot.cells[row * sc + col].cp == ' ');
        }
        frame(ed, &v);
        try t.expectEqual(gen, slab.hdr.pub_gen);
        // A popup over the window (which-key, M-x, hover) shows whole, with
        // nothing of the layout over it; above it the layout stays.
        const p = &ed.popup;
        defer {
            for (p.lines.items) |l| gpa.free(l);
            p.lines.deinit(gpa);
            p.* = .{};
        }
        const picks = r.intRangeAtMost(u16, 1, 50);
        for (0..picks) |i| try p.lines.append(gpa, try std.fmt.allocPrint(gpa, "pick {d}", .{i}));
        p.visible = true;
        p.at_cursor = r.uintLessThan(u8, 3) == 0;
        frame(ed, &v);
        const over = &slab.slots[slab.hdr.published_slot];
        var first: ?usize = null;
        var shown: usize = 0;
        for (0..over.meta.rows) |row| {
            const cells = over.cells[row * sc ..][0..sc];
            for (0..sc - 4) |col| {
                if (cells[col].cp != 'p' or cells[col + 1].cp != 'i' or cells[col + 2].cp != 'c' or cells[col + 3].cp != 'k') continue;
                if (first == null) first = row;
                try t.expectEqual(first.? + shown, row);
                shown += 1;
                break;
            }
        }
        if (p.at_cursor) {
            // Whole, over the cells it was placed by, not over the layout.
            try t.expectEqual(@min(picks, p.room(rows_n)), shown);
            for (over.spans[0..over.meta.span_count]) |*sp| try t.expect(sp.clip_x != clip_x or sp.clip_y != clip_y);
            at_cursor += 1;
        } else {
            // Up from the status line, as many as fit under three rows.
            try t.expectEqual(@min(picks, rows_n - 4), shown);
            try t.expectEqual(rows_n - 2, first.? + shown);
            const edge = @as(f32, @floatFromInt(first.?)) * ch;
            var kept: usize = 0;
            for (over.spans[0..over.meta.span_count]) |*sp| {
                try t.expect(sp.y_px < edge);
                if (sp.clip_x == clip_x and sp.clip_y == clip_y) kept += 1;
            }
            for (over.rects[0..over.meta.rect_count]) |*rc| try t.expect(rc.y_px + rc.h_px <= edge);
            var above: usize = 0;
            for (out.texts[0..out.n_text]) |want| above += @intFromBool(want.row < first.?);
            if (over.meta.span_count < proto.MAX_SPANS) try t.expectEqual(above, kept);
            beside += @intFromBool(kept > 0);
        }
        // Closed, the whole layout is back.
        p.visible = false;
        frame(ed, &v);
        const back = &slab.slots[slab.hdr.published_slot];
        if (back.meta.span_count < proto.MAX_SPANS) try t.expect(back.meta.span_count >= out.n_text);
    }
    // Reach: the layouts compared held text; popups of both kinds were over
    // a layout, some with layout left above; some windows were too narrow.
    try t.expect(compared > trials);
    try t.expect(at_cursor > 0 and beside > 0 and narrow > 0);
}

test "property: the one frame is around the window the next key goes to, whichever way the focus moved (T762)" {
    // Two windows with docs, one over the other, on one terminal or on a
    // pair's two, through the real frame. Oracle (model): under a pair the
    // terminal that last reported focus gets the keys; before any report,
    // and on one terminal, the current window does. After every step the
    // published slots hold exactly one frame, on that window's edges, and
    // the selection is blue there only. A page alone has none.
    const t = std.testing;
    const proto = @import("sgtg2");
    const linux = std.os.linux;
    const seed = test_seed.get(762);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const frame_rgba = doc_sgtg2.frame_rgba;
    const blue_sel: u32 = 0x2efab489;
    var reach: struct { full: usize = 0, away: usize = 0, before: usize = 0, single: usize = 0, alone: usize = 0, blue: usize = 0 } = .{};
    const Op = enum { select, focus, stray, idle };
    for (0..test_seed.scale(40)) |trial| {
        errdefer test_seed.reportCase(seed, trial, "the frame is not around the window that gets the keys");
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        ed.opts.glass = r.boolean();
        const two = r.boolean();
        // Tall ones hold more boxes than a slot has room for.
        const top_n = if (r.uintLessThan(u8, 3) == 0) r.intRangeAtMost(u16, 140, 200) else r.intRangeAtMost(u16, 6, 40);
        const bot_n = r.intRangeAtMost(u16, 4, 20);
        const cols_n = r.intRangeAtMost(u16, 24, 200);
        var hs: [2]ed_mod.Handle = undefined;
        for (&hs, [_][]const u8{ "*varv thread*", "*varv threads*" }) |*h, name| {
            var d: doc.Doc = .{};
            const lines: u32 = if (r.boolean()) try doc.genDoc(r, &d, gpa) else blk: {
                const n = r.intRangeAtMost(u32, 1, 250);
                for (0..n) |i| try d.add(gpa, .{ .kind = .row, .tone = .on_you, .line = @intCast(i) }, &.{ "T762", "a thread", "1h", "varv" });
                d.finish();
                break :blk n;
            };
            var txt: std.ArrayList(u8) = .empty;
            defer txt.deinit(t.allocator);
            for (0..lines) |i| try txt.print(t.allocator, "{s}line {d}", .{ if (i > 0) "\n" else "", i });
            h.* = try ed.scratch(name, txt.items);
            const s = ed.slot(h.*).?;
            d.edits = s.buf.?.edits;
            s.doc = d;
        }
        defer for (hs) |h| ed.slot(h).?.doc.deinit(gpa);
        ed.show(hs[0]);
        const top_i: usize = ed.cur;

        const saved0 = sgtg2_backend.global;
        const saved1 = sgtg2_backend.pair;
        defer {
            sgtg2_backend.pair.deinit();
            sgtg2_backend.global.deinit();
            sgtg2_backend.global = saved0;
            sgtg2_backend.pair = saved1;
        }
        sgtg2_backend.global = .{ .probed = true };
        sgtg2_backend.pair = .{ .probed = true, .sid_hi = 0x54455250_00000000 };
        const backs = [_]*sgtg2_backend.Backend{ &sgtg2_backend.global, &sgtg2_backend.pair };
        const terms: usize = if (two) 2 else 1;
        var peers: [2]i32 = @splat(-1);
        defer for (peers) |fd| if (fd >= 0) sys.close(fd);
        for (0..terms) |i| {
            var sv: [2]i32 = undefined;
            try t.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, &sv));
            peers[i] = sv[1];
            try t.expect(backs[i].attachSocket(sv[0], true));
            var buf: [256]u8 = undefined;
            var fds: [proto.MAX_CTRL_FDS]i32 = @splat(-1);
            const bind = try proto.recvMsgWithFds(sv[1], &buf, &fds);
            for (fds[0..bind.fd_count]) |fd| _ = linux.close(fd);
        }
        const top = try testPty(if (two) top_n else top_n + bot_n, cols_n);
        const bot = try testPty(bot_n, cols_n);
        defer for ([_]std.posix.fd_t{ top.master, top.slave, bot.master }) |fd| sys.close(fd);
        var keys_in: [2][2]i32 = undefined;
        for (&keys_in) |*k| try t.expectEqual(@as(usize, 0), linux.socketpair(linux.AF.UNIX, linux.SOCK.STREAM | linux.SOCK.CLOEXEC, 0, k));
        defer for ([_]i32{ keys_in[0][0], keys_in[0][1], keys_in[1][1] }) |fd| sys.close(fd);
        const saved_out = term.fd_out;
        const saved_in = term.fd_in;
        defer {
            term.fd_out = saved_out;
            term.fd_in = saved_in;
        }
        term.fd_in = .{ keys_in[0][0], keys_in[1][0] };
        term.fd_out = .{ top.slave, if (two) bot.slave else -1 };
        // detach closes the pair's two descriptors, and forgets its focus.
        defer if (two) term.detach() else {
            sys.close(bot.slave);
            sys.close(keys_in[1][0]);
            term.focus = null;
            _ = term.takeFocus();
        };
        defer invalidate();
        invalidate();
        var v = engine.Vim{ .ed = ed };

        if (!two) {
            frame(ed, &v);
            const slab = backs[0].slab.?;
            const slot = &slab.slots[slab.hdr.published_slot];
            for (slot.rects[0..slot.meta.rect_count]) |*rc| try t.expect(rc.border_rgba != frame_rgba);
            reach.alone += 1;
        }
        try ed.splitBelow(bot_n);
        ed.show(hs[1]);
        const wins = [_]usize{ top_i, ed.cur };
        var want: usize = 1;
        var had_focus = false;
        // Swarm: some cases never switch windows, others never report focus.
        var active: [@typeInfo(Op).@"enum".field_names.len]bool = undefined;
        for (&active) |*a| a.* = r.boolean();
        for (0..r.intRangeAtMost(usize, 1, 25)) |_| {
            const op = r.enumValue(Op);
            const before = want;
            if (active[@backingInt(op)]) switch (op) {
                .select => {
                    want = r.uintLessThan(usize, 2);
                    ed.cur = @intCast(wins[want]);
                },
                // Focus moves to F: F says it has it and the other that it
                // lost it, in either order.
                .focus => {
                    const f = r.uintLessThan(usize, terms);
                    const order: [2]usize = if (r.boolean()) .{ f, 1 - f } else .{ 1 - f, f };
                    for (order) |i| if (i < terms) {
                        const say: []const u8 = if (i == f) "\x1b[I" else "\x1b[O";
                        try t.expectEqual(say.len, linux.write(keys_in[i][1], say.ptr, say.len));
                        try t.expect(term.fillFrom(@intCast(i)));
                        if (r.boolean()) while (term.pending()) {
                            _ = term.next();
                        };
                    };
                    while (term.pending()) _ = term.next();
                    if (two) {
                        want = f;
                        had_focus = true;
                        reach.away += @intFromBool(f != before);
                    }
                },
                // Both lose it: another app has the focus, and coming back
                // goes to where it was.
                .stray => for (0..terms) |i| {
                    const say = "\x1b[O";
                    try t.expectEqual(say.len, linux.write(keys_in[i][1], say, say.len));
                    try t.expect(term.fillFrom(@intCast(i)));
                    while (term.pending()) _ = term.next();
                },
                .idle => {},
            };
            frame(ed, &v);
            try t.expectEqual(wins[want], ed.cur);
            if (two and !had_focus) reach.before += 1;
            reach.single += @intFromBool(!two);
            var frames: usize = 0;
            for (backs[0..terms], 0..) |b, ti| {
                const slab = b.slab.?;
                const slot = &slab.slots[slab.hdr.published_slot];
                const row0: u16 = if (ti == 1) top_n else 0;
                if (slot.meta.rect_count == proto.MAX_RECTS) reach.full += 1;
                const w = &ed.wins[wins[want]];
                const cw: f32 = @floatFromInt(b.cell_w);
                const ch: f32 = @floatFromInt(b.cell_h);
                const y0 = @as(f32, @floatFromInt(w.y -| row0)) * ch;
                const y1 = y0 + @as(f32, @floatFromInt(ed.textRows(w))) * ch;
                for (slot.rects[0..slot.meta.rect_count]) |*rc| {
                    if (rc.border_rgba == frame_rgba) {
                        frames += 1;
                        // The window's own box, all of it on the pane. A slot holds
                        // MAX_CELLS: a very tall one is narrower than its window.
                        try t.expectEqual(@as(f32, 0), rc.x_px);
                        try t.expectEqual(@as(f32, @floatFromInt(@min(w.w, slot.meta.cols))) * cw, rc.w_px);
                        try t.expectEqual(y0, rc.y_px);
                        try t.expectEqual(y1, rc.y_px + rc.h_px);
                        if (two) try t.expectEqual(want, ti);
                    }
                    if (rc.fill_rgba == blue_sel) {
                        try t.expect(rc.y_px >= y0 and rc.y_px + rc.h_px <= y1);
                        if (two) try t.expectEqual(want, ti);
                        reach.blue += 1;
                    }
                }
            }
            try t.expectEqual(@as(usize, 1), frames);
        }
    }
    // Reach: slots with no room left, focus away from the current window,
    // pairs before any report, one terminal, a page alone, a selection.
    try t.expect(reach.full > 0 and reach.away > 0 and reach.before > 0 and reach.single > 0 and reach.alone > 0 and reach.blue > 0);
}
