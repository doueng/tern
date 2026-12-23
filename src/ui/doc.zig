//! Structured documents: a view Tern's Clojure builds as blocks (varv's and
//! utkik's Inbox lists, a thread's detail) and hands over with
//! (tern.core/set-doc! handle blocks), laid out here into the rows and
//! columns of a window of any width.
//!
//! The SGTG v2 Inbox used to read its cards back out of the cell grid Tern
//! had drawn the Org text into, and every gutter, sign column or wrap
//! setting that moved a cell broke a heuristic. A block says what
//! it is, so the layout below never looks at drawn cells: it wraps text
//! itself, hangs a wrapped row under its column, and keeps every glyph
//! inside the width it is given (property-tested over 40..240 columns).
//!
//! The buffer's Org text stays what keys act on (j, k, folds, y, visual
//! mode); each block names the buffer lines it stands for, so the cursor
//! line selects a block and the window's top line scrolls the layout.
//! No allocation on the frame path: layout writes into a caller's Out.
const std = @import("std");
const text = @import("../core/text.zig");
const fold = @import("../core/fold.zig");
const test_seed = @import("../core/test_seed.zig");

pub const Rgb = u24;

// Catppuccin Mocha (~/.config/design/tokens.edn), the varv web Inbox's palette.
pub const col_title: Rgb = 0xeef1fc;
pub const col_text: Rgb = 0xcdd6f4;
pub const col_dim: Rgb = 0xa6adc8;
pub const col_faint: Rgb = 0x6c7086;
pub const col_accent: Rgb = 0xcba6f7;
pub const col_current: Rgb = 0x89b4fa;
pub const col_ok: Rgb = 0xa6e3a1;
pub const col_warn: Rgb = 0xf9e2af;
pub const col_danger: Rgb = 0xf38ba8;
pub const col_raised: Rgb = 0x313244;
pub const col_deep: Rgb = 0x11111b;
pub const col_teal: Rgb = 0x94e2d5;
pub const col_peach: Rgb = 0xfab387;
pub const col_sky: Rgb = 0x89dceb;

pub const Kind = enum(u8) { blank, heading, section, card, option, kv, progress, prose, code, row, legend };

/// What colours a block: a thread's status (its glyph and pill) or a
/// decision card's kind (its accent stripe).
pub const Tone = enum(u8) { none, on_you, working, stuck, done, archived, quiet, snoozed, approval, choice, triage, draft, review, question, followup };

/// TONE named as Clojure names it (:on-you, "follow-up"), else .none.
pub fn toneOf(name: []const u8) Tone {
    var buf: [16]u8 = undefined;
    if (name.len > buf.len) return .none;
    for (name, 0..) |c, i| buf[i] = if (c == '-') '_' else c;
    const n = buf[0..name.len];
    if (std.mem.eql(u8, n, "follow_up")) return .followup;
    if (std.mem.eql(u8, n, "you") or std.mem.eql(u8, n, "stopped") or std.mem.eql(u8, n, "waiting") or std.mem.eql(u8, n, "needs_decision")) return .on_you;
    if (std.mem.eql(u8, n, "action")) return .approval;
    return std.meta.stringToEnum(Tone, n) orelse .none;
}

pub fn statusColor(t: Tone) Rgb {
    return switch (t) {
        .on_you => col_warn,
        .working => col_current,
        .stuck => col_danger,
        .done => col_ok,
        .snoozed => col_dim,
        else => col_faint,
    };
}

pub fn statusGlyph(t: Tone) []const u8 {
    return switch (t) {
        .on_you => "●",
        .working => "◐",
        .stuck => "✖",
        .done => "✓",
        .archived => "▪",
        .snoozed => "◷",
        else => "·",
    };
}

/// A decision card's accent: approval yellow, choice mauve, triage blue,
/// draft green, a follow-up peach, a review teal.
pub fn cardAccent(t: Tone) Rgb {
    return switch (t) {
        .approval => col_warn,
        .triage => col_current,
        .draft => col_ok,
        .followup => col_peach,
        .review => col_teal,
        else => col_accent,
    };
}

fn cardLabel(t: Tone) []const u8 {
    return switch (t) {
        .approval => "● APPROVAL",
        .triage => "● TRIAGE",
        .draft => "● DRAFT",
        .followup => "● FOLLOW-UP",
        .review => "● REVIEW",
        .question => "● ASK",
        else => "● CHOICE",
    };
}

/// A thread source's badge colour: varv mauve, agy teal, local peach, any other sky.
pub fn sourceColor(src: []const u8) Rgb {
    if (std.mem.eql(u8, src, "varv")) return col_accent;
    if (std.mem.eql(u8, src, "agy")) return col_teal;
    if (std.mem.eql(u8, src, "local")) return col_peach;
    return col_sky;
}

pub const Str = struct { off: u32 = 0, len: u32 = 0 };

/// Block.flags: a list row not yet seen; an option recommended or picked;
/// a heading, section or card whose subtree is folded away.
pub const flag_unseen: u8 = 1;
pub const flag_recommended: u8 = 1;
pub const flag_picked: u8 = 2;
pub const flag_folded: u8 = 4;

/// One block, its strings by kind:
///   heading   title, status pill, source badge
///   section   title, note (indent: 0 a section of the page, else a heading inside one)
///   card      id, text (tone: its kind)
///   option    number label, text (flags: recommended, picked)
///   kv        label, value
///   progress  time, kind, text
///   prose     text, bullet (indent: columns before the bullet)
///   legend    text
/// A card, option, kv, progress, prose or legend's inline style runs are
/// parsed once in Doc.add into Doc.runs[runs_off..][0..runs_len].
///   code      language, body (lines joined by \n; line + 1 + j is body line j)
///   row       id, title, right column (asks, age), source (tone: status)
pub const Block = struct {
    kind: Kind = .blank,
    tone: Tone = .none,
    flags: u8 = 0,
    /// The cards around it; a card's own level, 1 for a card at the top.
    depth: u8 = 0,
    indent: u8 = 0,
    /// The buffer lines it stands for: [line, line + lines).
    line: u32 = 0,
    lines: u32 = 1,
    /// Columns its run of like blocks share (Doc.finish): the label,
    /// time or id column (wa) and a progress row's kind column (wb).
    wa: u16 = 0,
    wb: u16 = 0,
    /// Pre-parsed style runs in Doc.runs (parsed once during setDoc / Doc.add).
    runs_off: u32 = 0,
    runs_len: u32 = 0,
    s: [4]Str = @splat(.{}),
};

/// One inline style run over a block body's UTF-8 bytes [a, z).
pub const Run = struct { a: u32, z: u32, style: u8 };

fn bodyIndex(k: Kind) ?usize {
    return switch (k) {
        .progress => 2,
        .prose, .legend => 0,
        .kv, .option, .card => 1,
        else => null,
    };
}

/// Parser for "offset length style" triples over a body's UTF-8 bytes in
/// order, as tern.doc writes them. Used once in Doc.add (setDoc); one that is
/// malformed, out of range or inside a character is passed over.
pub const Runs = struct {
    it: std.mem.TokenIterator(u8, .scalar),
    body: []const u8,
    at: usize = 0,

    pub fn init(runs: []const u8, body: []const u8) Runs {
        return .{ .it = std.mem.tokenizeScalar(u8, runs, ' '), .body = body };
    }

    fn boundary(r: *const Runs, i: usize) bool {
        return i == r.body.len or r.body[i] & 0xC0 != 0x80;
    }

    pub fn next(r: *Runs) ?Run {
        while (true) {
            const a = std.fmt.parseInt(u32, r.it.next() orelse return null, 10) catch return null;
            const n = std.fmt.parseInt(u32, r.it.next() orelse return null, 10) catch return null;
            const style = r.it.next() orelse return null;
            const z = @as(usize, a) + n;
            if (a < r.at or n == 0 or z > r.body.len or !r.boundary(a) or !r.boundary(z)) continue;
            r.at = z;
            return .{ .a = a, .z = @intCast(z), .style = style[0] };
        }
    }
};

pub const max_blocks = 200_000;
const max_str = 64 * 1024;

pub const Doc = struct {
    blocks: std.ArrayList(Block) = .empty,
    bytes: std.ArrayList(u8) = .empty,
    runs: std.ArrayList(Run) = .empty,
    /// Of blocks, strings and runs: a frame of an unchanged doc is not published again.
    hash: u64 = 0,
    /// The buffer's edit count when the doc was set: once the text changes
    /// without a new doc, the doc no longer says what the lines are and is
    /// not drawn.
    edits: u64 = std.math.maxInt(u64),
    /// Lines ascending and every block one line or more: Doc.finish checks.
    ok: bool = false,

    pub fn str(d: *const Doc, s: Str) []const u8 {
        return d.bytes.items[s.off..][0..s.len];
    }

    pub fn runsOf(d: *const Doc, b: Block) []const Run {
        return d.runs.items[b.runs_off..][0..b.runs_len];
    }

    pub fn clear(d: *Doc) void {
        d.blocks.clearRetainingCapacity();
        d.bytes.clearRetainingCapacity();
        d.runs.clearRetainingCapacity();
        d.hash = 0;
        d.ok = false;
        d.edits = std.math.maxInt(u64);
    }

    pub fn deinit(d: *Doc, a: std.mem.Allocator) void {
        d.blocks.deinit(a);
        d.bytes.deinit(a);
        d.runs.deinit(a);
        d.* = .{};
    }

    /// Block B with STRS (at most 4) copied in. Control characters become
    /// spaces (a code body keeps its newlines) and bytes that are not UTF-8
    /// become '?', so the layout's widths are the glyphs drawn. For kinds
    /// carrying inline style runs, strs[3] is parsed once into d.runs.
    pub fn add(d: *Doc, a: std.mem.Allocator, b: Block, strs: []const []const u8) !void {
        if (d.blocks.items.len >= max_blocks) return;
        var blk = b;
        blk.lines = @max(blk.lines, 1);
        blk.depth = @min(blk.depth, 6);
        blk.runs_off = 0;
        blk.runs_len = 0;
        const body_idx = bodyIndex(blk.kind);
        const copy_n = @min(strs.len, if (body_idx != null) @as(usize, 3) else @as(usize, 4));
        for (strs[0..copy_n], 0..) |s0, i| {
            const s = s0[0..@min(s0.len, max_str)];
            const off: u32 = @intCast(d.bytes.items.len);
            try d.bytes.ensureUnusedCapacity(a, s.len);
            const valid = std.unicode.utf8ValidateSlice(s);
            for (s) |c| {
                const keep_nl = c == '\n' and blk.kind == .code and i == 1;
                const out: u8 = if (c < 0x20 and !keep_nl) ' ' else if (c == 0x7f) ' ' else if (!valid and c >= 0x80) '?' else c;
                d.bytes.appendAssumeCapacity(out);
            }
            blk.s[i] = .{ .off = off, .len = @intCast(s.len) };
        }
        if (body_idx) |bi| {
            if (strs.len > 3 and strs[3].len > 0) {
                const body = d.str(blk.s[bi]);
                const off: u32 = @intCast(d.runs.items.len);
                var it = Runs.init(strs[3], body);
                while (it.next()) |run| try d.runs.append(a, run);
                blk.runs_off = off;
                blk.runs_len = @intCast(d.runs.items.len - off);
            }
        }
        try d.blocks.append(a, blk);
    }

    /// The run columns, the hash and the order check, once every block is in.
    pub fn finish(d: *Doc) void {
        const bs = d.blocks.items;
        var i: usize = 0;
        while (i < bs.len) {
            var j = i + 1;
            const runs = switch (bs[i].kind) {
                .option, .kv, .progress, .row => true,
                else => false,
            };
            if (runs) {
                while (j < bs.len and bs[j].kind == bs[i].kind and bs[j].depth == bs[i].depth) j += 1;
            }
            const cap_a: u16 = switch (bs[i].kind) {
                .option => 6,
                .kv => 18,
                .progress => 12,
                .row => 10,
                else => 0,
            };
            var wa: u16 = 0;
            var wb: u16 = 0;
            for (bs[i..j]) |b| {
                wa = @max(wa, @min(cols(d.str(b.s[0])), cap_a));
                if (b.kind == .progress) wb = @max(wb, @min(cols(d.str(b.s[1])), 12));
            }
            for (bs[i..j]) |*b| {
                b.wa = wa;
                b.wb = wb;
            }
            i = j;
        }
        d.ok = true;
        var end: u64 = 0;
        for (bs) |b| {
            if (b.line < end) d.ok = false;
            end = @as(u64, b.line) + b.lines;
        }
        var h = std.hash.Wyhash.init(0x7e9d);
        for (bs) |b| std.hash.autoHash(&h, b);
        h.update(d.bytes.items);
        for (d.runs.items) |run| std.hash.autoHash(&h, run);
        d.hash = h.final();
    }
};

// Text measure.

pub fn decode(s: []const u8, i: usize) struct { cp: u21, n: usize } {
    const n = std.unicode.utf8ByteSequenceLength(s[i]) catch return .{ .cp = '?', .n = 1 };
    if (i + n > s.len) return .{ .cp = '?', .n = 1 };
    const cp = std.unicode.utf8Decode(s[i .. i + n]) catch return .{ .cp = '?', .n = 1 };
    return .{ .cp = cp, .n = n };
}

/// Columns a code point takes: text.width, as Tern's own grid draws it.
pub fn cpCols(cp: u21) u16 {
    if (cp == '\n') return 0;
    return text.width(cp);
}

/// Columns S takes on one row.
pub fn cols(s: []const u8) u16 {
    var i: usize = 0;
    var n: u32 = 0;
    while (i < s.len) {
        const c = decode(s, i);
        n += cpCols(c.cp);
        i += c.n;
    }
    return @intCast(@min(n, std.math.maxInt(u16)));
}

const Fit = struct { end: usize, cols: u16 };

/// The longest part of S from FROM that fits AVAIL columns on one row,
/// stopping at a newline.
fn fit(s: []const u8, from: usize, avail: u16) Fit {
    var i = from;
    var n: u16 = 0;
    while (i < s.len and s[i] != '\n') {
        const c = decode(s, i);
        const w = cpCols(c.cp);
        if (n + w > avail) break;
        n += w;
        i += c.n;
    }
    return .{ .end = i, .cols = n };
}

const Row = struct { end: usize, next: usize, cols: u16 };

/// Word wrap: the row of S from FROM within AVAIL columns, broken after
/// the last space that fits, else inside the word (a URL or path wider
/// than the row), else at a newline. NEXT is where the following row
/// starts, past the spaces the break ate.
fn wrapRow(s: []const u8, from: usize, avail: u16) Row {
    const f = fit(s, from, avail);
    if (f.end >= s.len) return .{ .end = f.end, .next = f.end, .cols = f.cols };
    if (s[f.end] == '\n') return .{ .end = f.end, .next = f.end + 1, .cols = f.cols };
    if (s[f.end] == ' ') {
        var nx = f.end;
        while (nx < s.len and s[nx] == ' ') nx += 1;
        return .{ .end = f.end, .next = nx, .cols = f.cols };
    }
    // Back to the last space inside the row, else to a joint of the path or
    // URL that fills it, so no name in it is cut in two.
    var k = f.end;
    while (k > from and s[k - 1] != ' ') k -= 1;
    if (k > from) {
        var e = k;
        while (e > from and s[e - 1] == ' ') e -= 1;
        return .{ .end = e, .next = k, .cols = cols(s[from..e]) };
    }
    if (f.end == from) {
        // Not one character fits: skip it rather than draw past the edge.
        const c = decode(s, from);
        return .{ .end = from, .next = from + c.n, .cols = 0 };
    }
    for ([_][]const u8{ "/", "-_.?&=#:," }) |joints| {
        const j = std.mem.lastIndexOfAny(u8, s[from..f.end], joints) orelse continue;
        // A joint near the row's start would leave most of the row empty.
        if (j + 1 < (f.end - from) / 3) continue;
        const e = from + j + 1;
        return .{ .end = e, .next = e, .cols = cols(s[from..e]) };
    }
    return .{ .end = f.end, .next = f.end, .cols = f.cols };
}

// Layout.

pub const Face = enum(u8) { regular, bold, italic };

/// Which part of its block a text is: the body (a wrapped value, title or
/// prose, whose rows hang under one column) or a label, mark or meta.
/// A run is the rest of a body's row after a change of style.
pub const Part = enum(u8) { body, run, label, meta };

pub const Text = struct {
    row: u16,
    col: u16,
    cols: u16,
    bytes: []const u8,
    face: Face = .regular,
    rgb: Rgb = col_text,
    /// The block's index in the doc, and which part of it this is.
    block: u32 = 0,
    part: Part = .body,
};

pub const BoxKind = enum(u8) { card, stripe, code, select, pill, rule };

pub const Box = struct { kind: BoxKind, row: u16, rows: u16, col: u16, cols: u16, rgb: Rgb };

pub const max_texts = 3072;
pub const max_boxes = 192;
pub const max_rows = 512;

/// What a layout draws, in the window's rows and columns.
pub const Out = struct {
    texts: [max_texts]Text = undefined,
    n_text: usize = 0,
    boxes: [max_boxes]Box = undefined,
    n_box: usize = 0,
    /// Per row: the innermost card it is inside (block index + 1, 0 none) and that card's level.
    card: [max_rows]u32 = undefined,
    level: [max_rows]u8 = undefined,
    /// Per row: the block drawn on it (index + 1, 0 none).
    block: [max_rows]u32 = undefined,
    rows: u16 = 0,
    cols: u16 = 0,
    /// Texts or boxes past the arrays' room, not drawn.
    dropped: usize = 0,

    pub fn textsSlice(o: *const Out) []const Text {
        return o.texts[0..o.n_text];
    }
    pub fn boxesSlice(o: *const Out) []const Box {
        return o.boxes[0..o.n_box];
    }
};

/// A window onto a doc: its size, the buffer line at its top and the
/// cursor's line, the lines Tern's own folds hide, and whether the
/// cursor line shows (the cursorline option).
pub const View = struct {
    w: u16,
    h: u16,
    top: u64 = 0,
    cursor: u64 = 0,
    select: bool = true,
    hidden: []const fold.Range = &.{},
};

/// The widest a card or a paragraph grows: past it, lines are too long to read.
pub const measure_max: u16 = 100;

const Card = struct { bi: u32, level: u8, tone: Tone };

const Lay = struct {
    d: *const Doc,
    out: ?*Out,
    w: u16,
    h: u16,
    r: u16,
    sel: ?u32,
    cursor: u64,
    stack: [8]Card = undefined,
    sn: u8 = 0,

    fn enter(l: *Lay, bi: u32) void {
        const b = l.d.blocks.items[bi];
        if (b.kind == .card) {
            const lv: u8 = @max(b.depth, 1);
            while (l.sn > 0 and l.stack[l.sn - 1].level >= lv) l.sn -= 1;
            if (l.sn < l.stack.len) {
                l.stack[l.sn] = .{ .bi = bi, .level = lv, .tone = b.tone };
                l.sn += 1;
            }
        } else {
            while (l.sn > 0 and l.stack[l.sn - 1].level > b.depth) l.sn -= 1;
        }
    }

    fn level(l: *const Lay) u8 {
        return if (l.sn == 0) 0 else l.stack[l.sn - 1].level;
    }

    /// A card of level LV's left column: two columns in per level, while a
    /// card keeps 16 columns inside it.
    fn cardX(l: *const Lay, lv: u8) u16 {
        if (lv == 0) return 0;
        return @min(@as(u16, lv - 1) * 2, l.r -| 18);
    }

    fn left(l: *const Lay) u16 {
        const lv = l.level();
        return if (lv == 0) 1 else l.cardX(lv) + 2;
    }

    fn right(l: *const Lay) u16 {
        return l.r -| 1;
    }

    /// Records row Y (viewport-relative, may be off it) as block BI's,
    /// inside the innermost card.
    fn mark(l: *Lay, y: i32, bi: u32, in_card: bool) void {
        const o = l.out orelse return;
        if (y < 0 or y >= l.h) return;
        const u: usize = @intCast(y);
        o.block[u] = bi + 1;
        if (in_card and l.sn > 0) {
            o.card[u] = l.stack[l.sn - 1].bi + 1;
            o.level[u] = l.stack[l.sn - 1].level;
        } else {
            o.card[u] = 0;
            o.level[u] = 0;
        }
    }

    fn put(l: *Lay, y: i32, col: u16, bytes: []const u8, face: Face, rgb: Rgb, bi: u32, part: Part) void {
        const o = l.out orelse return;
        if (y < 0 or y >= l.h or bytes.len == 0) return;
        if (o.n_text >= max_texts) {
            o.dropped += 1;
            return;
        }
        o.texts[o.n_text] = .{ .row = @intCast(y), .col = col, .cols = cols(bytes), .bytes = bytes, .face = face, .rgb = rgb, .block = bi, .part = part };
        o.n_text += 1;
    }

    fn box(l: *Lay, kind: BoxKind, y: i32, rows_n: u32, col: u16, ncols: u16, rgb: Rgb) void {
        const o = l.out orelse return;
        const top: i32 = @max(y, 0);
        const bot: i32 = @min(y + @as(i32, @intCast(rows_n)), @as(i32, l.h));
        if (bot <= top or ncols == 0) return;
        if (o.n_box >= max_boxes) {
            o.dropped += 1;
            return;
        }
        o.boxes[o.n_box] = .{ .kind = kind, .row = @intCast(top), .rows = @intCast(bot - top), .col = col, .cols = ncols, .rgb = rgb };
        o.n_box += 1;
    }

    /// S on one row at COL within AVAIL columns, cut with … when it does not fit.
    fn clip(l: *Lay, y: i32, col: u16, s: []const u8, avail: u16, face: Face, rgb: Rgb, bi: u32, part: Part) u16 {
        if (avail == 0) return 0;
        const whole = fit(s, 0, avail);
        if (whole.end >= s.len) {
            l.put(y, col, s, face, rgb, bi, part);
            return whole.cols;
        }
        const f = fit(s, 0, avail - 1);
        l.put(y, col, s[0..f.end], face, rgb, bi, part);
        l.put(y, col + f.cols, "…", face, rgb, bi, part);
        return f.cols + 1;
    }

    /// S[AT..END], one row of block BI's body, each pre-parsed run in its own look.
    fn styledRow(l: *Lay, y: i32, x: u16, s: []const u8, at: usize, end: usize, face: Face, rgb: Rgb, bi: u32) void {
        const b = l.d.blocks.items[bi];
        const runs = l.d.runsOf(b);
        var i = at;
        var cx = x;
        var part: Part = .body;
        var lo: usize = 0;
        var hi: usize = runs.len;
        while (lo < hi) {
            const mid = lo + (hi - lo) / 2;
            if (runs[mid].z <= at) lo = mid + 1 else hi = mid;
        }
        for (runs[lo..]) |run| {
            if (run.a >= end) break;
            const a = @max(@as(usize, run.a), i);
            const z = @min(@as(usize, run.z), end);
            if (z <= a) continue;
            if (a > i) {
                l.put(y, cx, s[i..a], face, rgb, bi, part);
                cx += cols(s[i..a]);
                part = .run;
            }
            const look = runLook(run.style, face, rgb);
            l.put(y, cx, s[a..z], look.face, look.rgb, bi, part);
            cx += cols(s[a..z]);
            part = .run;
            i = z;
        }
        l.put(y, cx, s[i..end], face, rgb, bi, part);
    }

    const Para = struct { rows: u32, end_col: u16 };

    /// S word-wrapped: the first row from column XF to X1F, the rest
    /// hanging at XH up to X1. At least one row, even for nothing.
    fn para(l: *Lay, y: i32, s: []const u8, xf: u16, x1f: u16, xh: u16, xe: u16, face: Face, rgb: Rgb, bi: u32) Para {
        var at: usize = 0;
        var r: u32 = 0;
        var end_col: u16 = xf;
        while (true) {
            const x: u16 = if (r == 0) xf else xh;
            const lim: u16 = if (r == 0) x1f else xe;
            if (lim <= x) {
                // No room on the first row (a wide pill): the text starts on the next.
                if (r == 0) {
                    r = 1;
                    continue;
                }
                break;
            }
            const row = wrapRow(s, at, lim - x);
            l.styledRow(y + @as(i32, @intCast(r)), x, s, at, row.end, face, rgb, bi);
            if (row.end > at or r == 0) end_col = x + row.cols;
            r += 1;
            at = row.next;
            if (at >= s.len) break;
            if (r > 4096) break;
        }
        return .{ .rows = r, .end_col = end_col };
    }

    /// Lays block BI out from row Y (or only counts its rows when out is
    /// null): its row count. A heading that ends a card keeps a row from it.
    fn block(l: *Lay, bi: u32, y: i32) u32 {
        const bs = l.d.blocks.items;
        const b = bs[bi];
        const after_card = (b.kind == .heading or b.kind == .section) and bi > 0 and bs[bi - 1].depth > b.depth;
        if (!after_card) return l.content(bi, y);
        l.mark(y, bi, true);
        return 1 + l.content(bi, y + 1);
    }

    fn content(l: *Lay, bi: u32, y: i32) u32 {
        const d = l.d;
        const b = d.blocks.items[bi];
        const s0 = d.str(b.s[0]);
        const s1 = d.str(b.s[1]);
        const s2 = d.str(b.s[2]);
        const s3 = d.str(b.s[3]);
        const x0 = l.left();
        const x1 = l.right();
        const folded = b.flags & flag_folded != 0;
        var rows_n: u32 = 1;
        switch (b.kind) {
            .blank => l.mark(y, bi, true),
            .heading => {
                var tx = x0;
                if (s2.len > 0) {
                    const bw = @min(cols(s2), 12) + 2;
                    l.box(.pill, y, 1, x0, bw, sourceColor(s2));
                    _ = l.clip(y, x0 + 1, s2, bw - 2, .bold, sourceColor(s2), bi, .meta);
                    tx = x0 + bw + 1;
                }
                var pw: u16 = 0;
                if (s1.len > 0) {
                    const glyph = statusGlyph(b.tone);
                    pw = @min(cols(s1) +| 2, (x1 -| tx) / 3) + 2;
                    const pc = statusColor(b.tone);
                    l.box(.pill, y, 1, x1 - pw, pw, pc);
                    l.put(y, x1 - pw + 1, glyph, .bold, pc, bi, .meta);
                    _ = l.clip(y, x1 - pw + 3, s1, pw -| 4, .bold, pc, bi, .meta);
                }
                if (folded) {
                    l.put(y, tx, "▸", .bold, col_accent, bi, .meta);
                    tx += 2;
                }
                const p = l.para(y, s0, tx, x1 -| (pw + @intFromBool(pw > 0)), tx, x1, .bold, col_title, bi);
                rows_n = p.rows;
                for (0..rows_n) |k| l.mark(y + @as(i32, @intCast(k)), bi, false);
            },
            .legend => {
                const p = l.para(y, s0, x0, x1, x0, x1, .regular, col_faint, bi);
                rows_n = p.rows;
                for (0..rows_n) |k| l.mark(y + @as(i32, @intCast(k)), bi, true);
            },
            .section => {
                var tx = x0;
                if (folded) {
                    l.put(y, tx, "▸", .bold, col_accent, bi, .meta);
                    tx += 2;
                }
                const page = b.indent == 0;
                const p = l.para(y, s0, tx, x1, tx, x1, .bold, if (page) col_accent else col_title, bi);
                var ex = p.end_col + 2;
                if (p.rows == 1 and s1.len > 0 and ex < x1) ex += l.clip(y, ex, s1, x1 - ex, .regular, col_faint, bi, .meta) + 2;
                // A section of the page runs a hairline to the edge, so each starts in plain sight.
                if (page and p.rows == 1 and l.level() == 0 and ex < x1) l.box(.rule, y, 1, ex, x1 - ex, col_faint);
                rows_n = p.rows;
                for (0..rows_n) |k| l.mark(y + @as(i32, @intCast(k)), bi, true);
            },
            .card => {
                // A row apart from what is above, inside the card around it if any.
                const save = l.sn;
                l.sn -= 1;
                l.mark(y, bi, true);
                l.sn = save;
                const hy = y + 1;
                const acc = cardAccent(b.tone);
                var tx = x0;
                if (folded) {
                    l.put(hy, tx, "▸", .bold, acc, bi, .meta);
                    tx += 2;
                }
                tx += l.clip(hy, tx, cardLabel(b.tone), x1 -| tx, .bold, acc, bi, .label) + 1;
                if (s0.len > 0 and tx < x1) tx += l.clip(hy, tx, s0, @min(x1 -| tx, 24), .regular, col_dim, bi, .label) + 1;
                var p: Para = undefined;
                if (tx + 12 > x1 or tx > x0 + (x1 - x0) / 2) {
                    p = l.para(hy + 1, s1, x0, x1, x0, x1, .bold, col_title, bi);
                    p.rows += 1;
                } else {
                    p = l.para(hy, s1, tx, x1, tx, x1, .bold, col_title, bi);
                }
                rows_n = 1 + p.rows;
                for (1..rows_n) |k| l.mark(y + @as(i32, @intCast(k)), bi, true);
            },
            .option, .kv, .progress => {
                // A label column (and a progress row's kind column) the
                // run shares; the body hangs under its own column, or under
                // the label, two in, when the row is too narrow for both.
                const lab_w: u16 = if (b.kind == .progress) b.wa + 2 + b.wb + 1 else b.wa + (if (b.kind == .kv) @as(u16, 2) else 1);
                const stacked = x0 + lab_w + 16 > x1;
                const bx: u16 = if (stacked) x0 + 2 else x0 + lab_w;
                const lab_rgb: Rgb = if (b.kind == .option) col_accent else col_dim;
                switch (b.kind) {
                    .option => {
                        const lw = cols(s0);
                        _ = l.clip(y, x0 + (b.wa -| lw), s0, b.wa, .bold, lab_rgb, bi, .label);
                    },
                    .kv => _ = l.clip(y, x0, s0, @min(b.wa, x1 -| x0), .bold, lab_rgb, bi, .label),
                    else => {
                        _ = l.clip(y, x0, s0, @min(b.wa, x1 -| x0), .regular, col_faint, bi, .label);
                        const kx = x0 + b.wa + 2;
                        if (kx < x1) _ = l.clip(y, kx, s1, @min(b.wb, x1 - kx), .regular, kindColor(s1), bi, .label);
                    },
                }
                const body = if (b.kind == .progress) s2 else s1;
                const picked = b.kind == .option and b.flags & flag_picked != 0;
                const by: i32 = if (stacked) y + 1 else y;
                const rgb: Rgb = if (picked) col_ok else if (b.kind == .kv and b.tone == .on_you) col_warn else if (b.kind == .kv and b.tone == .quiet) col_dim else col_text;
                const p = l.para(by, body, bx, x1, bx, x1, if (picked or (b.kind == .kv and b.tone == .on_you)) .bold else .regular, rgb, bi);
                rows_n = p.rows + @intFromBool(stacked);
                if (b.kind == .option) {
                    const marks = [_]struct { f: u8, s: []const u8, rgb: Rgb }{
                        .{ .f = flag_recommended, .s = "★ rec", .rgb = col_warn },
                        .{ .f = flag_picked, .s = "✓ picked", .rgb = col_ok },
                    };
                    var mx = p.end_col + 1;
                    for (marks) |m| {
                        if (b.flags & m.f == 0) continue;
                        const mw = cols(m.s);
                        if (mx + mw > x1) {
                            rows_n += 1;
                            mx = bx;
                        }
                        l.put(by + @as(i32, @intCast(rows_n - 1 - @intFromBool(stacked))), mx, m.s, .bold, m.rgb, bi, .meta);
                        mx += mw + 1;
                    }
                }
                for (0..rows_n) |k| l.mark(y + @as(i32, @intCast(k)), bi, true);
            },
            .prose => {
                const ind = @min(@as(u16, b.indent), (x1 -| x0) / 2);
                const bx = x0 + ind;
                const bw = @min(cols(s1), 6);
                if (bw > 0) _ = l.clip(y, bx, s1, bw, .regular, col_accent, bi, .label);
                const p = l.para(y, s0, bx + bw, x1, bx + bw, x1, .regular, col_text, bi);
                rows_n = p.rows;
                for (0..rows_n) |k| l.mark(y + @as(i32, @intCast(k)), bi, true);
            },
            .code => {
                // The language on the frame's first row, then each body
                // line cut into rows at the edge, spaces kept.
                _ = l.clip(y, x0 + 1, if (s0.len > 0) s0 else "code", x1 -| (x0 + 1), .italic, col_faint, bi, .label);
                l.mark(y, bi, true);
                var r: u32 = 1;
                var at: usize = 0;
                var j: u32 = 0;
                const cx = x0 + 1;
                const cw = (x1 -| 1) -| cx;
                while (true) : (j += 1) {
                    var e = at;
                    while (e < s1.len and s1[e] != '\n') e += 1;
                    const first = r;
                    var k = at;
                    while (true) {
                        const f = fit(s1[0..e], k, cw);
                        l.put(y + @as(i32, @intCast(r)), cx, s1[k..f.end], .regular, col_text, bi, .body);
                        l.mark(y + @as(i32, @intCast(r)), bi, true);
                        r += 1;
                        if (f.end >= e or f.end == k) break;
                        k = f.end;
                    }
                    if (l.sel == bi and l.cursor == @as(u64, b.line) + 1 + j)
                        l.box(.select, y + @as(i32, @intCast(first)), r - first, x0, x1 - x0, col_current);
                    if (e >= s1.len) break;
                    at = e + 1;
                }
                l.box(.code, y, r, x0, x1 - x0, col_deep);
                rows_n = r;
            },
            .row => {
                // One row, the whole width: unseen dot, status glyph, id,
                // source badge, title cut to fit, the right column.
                const w = l.w;
                l.mark(y, bi, false);
                if (b.flags & flag_unseen != 0) l.put(y, 0, "•", .bold, col_accent, bi, .meta);
                l.put(y, 1, statusGlyph(b.tone), .regular, statusColor(b.tone), bi, .meta);
                _ = l.clip(y, 3, s0, b.wa, .bold, col_current, bi, .label);
                var x: u16 = 3 + b.wa + 1;
                var rw = cols(s2);
                var bw: u16 = if (s3.len > 0) @min(cols(s3), 8) + 2 else 0;
                if (@as(u32, x) + bw + 1 + 6 + rw + 2 > w) rw = 0;
                if (x + bw + 1 + 6 > w) bw = 0;
                if (bw > 0) {
                    l.box(.pill, y, 1, x, bw, sourceColor(s3));
                    _ = l.clip(y, x + 1, s3, bw - 2, .bold, sourceColor(s3), bi, .meta);
                    x += bw + 1;
                }
                const right_x: u16 = if (rw > 0) w - 1 - rw else w -| 1;
                const tw = (if (rw > 0) right_x -| 1 else right_x) -| x;
                _ = l.clip(y, x, s1, tw, .regular, col_text, bi, .body);
                if (rw > 0) l.put(y, right_x, s2, .regular, col_dim, bi, .meta);
            },
        }
        if (l.sel == bi and b.kind != .code) {
            const first: i32 = if (b.kind == .card) y + 1 else y;
            const n: u32 = if (b.kind == .card) rows_n - 1 else rows_n;
            if (b.kind == .row or l.level() == 0)
                l.box(.select, first, n, 0, l.w, col_current)
            else
                l.box(.select, first, n, x0 - 1, x1 + 1 - (x0 - 1), col_current);
        }
        return rows_n;
    }
};

/// How a run of STYLE looks in a body of FACE and RGB: b bold, c code, l a
/// link or path, k a key to press, f faint.
fn runLook(style: u8, face: Face, rgb: Rgb) struct { face: Face, rgb: Rgb } {
    return switch (style) {
        'b' => .{ .face = .bold, .rgb = col_title },
        'c' => .{ .face = face, .rgb = col_teal },
        'l' => .{ .face = face, .rgb = col_current },
        'k' => .{ .face = .bold, .rgb = col_dim },
        'f' => .{ .face = face, .rgb = col_faint },
        else => .{ .face = face, .rgb = rgb },
    };
}

fn kindColor(k: []const u8) Rgb {
    if (std.mem.indexOf(u8, k, "error") != null or std.mem.indexOf(u8, k, "fail") != null or std.mem.indexOf(u8, k, "stuck") != null) return col_danger;
    if (std.mem.indexOf(u8, k, "ask") != null) return col_warn;
    if (std.mem.indexOf(u8, k, "done") != null or std.mem.indexOf(u8, k, "milestone") != null or std.mem.indexOf(u8, k, "pass") != null) return col_ok;
    return col_accent;
}

fn visible(b: Block, hidden: []const fold.Range) bool {
    if (hidden.len == 0) return true;
    return fold.count(hidden, b.line, @as(u64, b.line) + b.lines) > 0;
}

/// The narrowest window a layout fits.
pub const min_cols = 24;

/// Doc D laid out in view V: the block at V's top line starts the window
/// (partway down it when the top line is inside it), moved down so the
/// cursor's block shows; each card's rows become one card box per run of
/// rows it holds, so a card around another is drawn as boxes above and
/// below it, never under it.
pub fn layout(d: *const Doc, v: View, out: *Out) void {
    out.n_text = 0;
    out.n_box = 0;
    out.dropped = 0;
    const h: u16 = @min(v.h, max_rows);
    out.rows = h;
    out.cols = v.w;
    @memset(out.card[0..h], 0);
    @memset(out.level[0..h], 0);
    @memset(out.block[0..h], 0);
    const bs = d.blocks.items;
    if (!d.ok or bs.len == 0 or v.w < min_cols or h == 0) return;
    const base = Lay{ .d = d, .out = null, .w = v.w, .h = h, .r = @min(v.w, measure_max), .sel = null, .cursor = v.cursor };
    const n: u32 = @intCast(bs.len);
    // The block at the top line and the one the cursor is on.
    var tb: ?u32 = null;
    var cb: ?u32 = null;
    var i: u32 = 0;
    while (i < n) : (i += 1) {
        const b = bs[i];
        if (!visible(b, v.hidden)) continue;
        if (tb == null and @as(u64, b.line) + b.lines > v.top) tb = i;
        if (b.line <= v.cursor) cb = i;
    }
    var start: u32 = tb orelse (cb orelse return);
    if (cb) |c| if (c < start) {
        start = c;
    };
    // The card stack at START comes from the blocks before it.
    var first = base;
    i = 0;
    while (i <= start) : (i += 1) first.enter(i);
    const rows0 = first.block(start, 0);
    var off: u32 = 0;
    const sb = bs[start];
    if (start == tb and v.top > sb.line) off = @intCast(@min((v.top - sb.line) * rows0 / sb.lines, rows0 -| 1));
    // Down until the cursor's block shows whole, or its top when it is
    // taller than the window; from the cursor's block when it is far below.
    if (cb) |c| if (c > start) {
        var st = first;
        var y: i64 = @as(i64, rows0) - off;
        var rows_c: u32 = 0;
        var k = start + 1;
        while (k <= c and y < 4 * @as(i64, h)) : (k += 1) {
            st.enter(k);
            if (!visible(bs[k], v.hidden)) continue;
            const rk = st.block(k, 0);
            if (k == c) rows_c = rk else y += rk;
        }
        if (k <= c) {
            start = c;
            off = 0;
            first = base;
            i = 0;
            while (i <= c) : (i += 1) first.enter(i);
        } else if (y + @min(rows_c, h) > h) {
            var excess: u64 = @intCast(y + @min(rows_c, h) - h + off);
            var rk: u32 = rows0;
            while (excess >= rk and start < c) {
                excess -= rk;
                start += 1;
                first.enter(start);
                rk = if (visible(bs[start], v.hidden)) first.block(start, 0) else 0;
            }
            off = @intCast(@min(excess, rk -| 1));
        }
    };
    first.out = out;
    if (v.select) first.sel = cb;
    var y: i32 = -@as(i32, @intCast(off));
    var k = start;
    while (k < n and y < h) : (k += 1) {
        if (k != start) first.enter(k);
        if (!visible(bs[k], v.hidden)) continue;
        y += @intCast(first.block(k, y));
    }
    // A box for each run of rows one card holds, its stripe at its left edge.
    var r: u16 = 0;
    while (r < h) {
        const c = out.card[r];
        if (c == 0) {
            r += 1;
            continue;
        }
        var e = r + 1;
        while (e < h and out.card[e] == c) e += 1;
        const cx = first.cardX(out.level[r]);
        first.box(.card, r, e - r, cx, first.r - cx, col_raised);
        first.box(.stripe, r, e - r, cx, 1, cardAccent(bs[c - 1].tone));
        r = e;
    }
}

// Tests.

const words = [_][]const u8{
    "the",                                                                                    "Inbox",       "wraps",   "a",     "thread",   "card",       "T712", "W953",
    "https://github.com/engstrand-config/tern/blob/main/src/ui/doc.zig#L120-L180?plain=1&x=yy", "漢字かなカナ",  "한국어",    "🎉🚀",    "emoji🎉",    "/home/engstrand/projects/tern/src/ui/doc_sgtg2.zig",
    "e\u{301}tude",                                                                             "naïve",       "—",       "…",     "x",         "verylongidentifierwithoutanybreakopportunityatallthatgoeson",
    "OK",                                                                                     "[agy]",       "● dot",   "①",     "｜全角｜",
};

fn genText(r: std.Random, buf: []u8, max_words: usize) []const u8 {
    var n: usize = 0;
    const k = r.uintAtMost(usize, max_words);
    for (0..k) |i| {
        const w = words[r.uintLessThan(usize, words.len)];
        if (n + w.len + 2 > buf.len) break;
        if (i > 0) {
            buf[n] = ' ';
            n += 1;
            if (r.uintLessThan(u8, 12) == 0) {
                buf[n] = ' ';
                n += 1;
            }
        }
        @memcpy(buf[n .. n + w.len], w);
        n += w.len;
    }
    return buf[0..n];
}

const tones = [_]Tone{ .on_you, .working, .stuck, .done, .archived, .quiet, .snoozed };
const card_tones = [_]Tone{ .approval, .choice, .triage, .draft, .review, .question, .followup };
const sources = [_][]const u8{ "", "varv", "agy", "local", "github", "averyveryverylongsource" };

/// Runs over BODY as tern.doc writes them, some of them bad (past its end,
/// not a number), each over whole words.
fn genRuns(r: std.Random, buf: []u8, body: []const u8) []const u8 {
    var w: std.Io.Writer = .fixed(buf);
    var i: usize = 0;
    while (i < body.len and w.end + 40 < buf.len) {
        const z = std.mem.indexOfScalarPos(u8, body, i, ' ') orelse body.len;
        if (z > i and r.uintLessThan(u8, 3) == 0) w.print("{d} {d} {c} ", .{ i, z - i, "bclkf"[r.uintLessThan(usize, 5)] }) catch break;
        if (r.uintLessThan(u8, 40) == 0) w.print("{d} 7 c ", .{body.len + 1}) catch break;
        i = z + 1;
    }
    if (r.uintLessThan(u8, 20) == 0) w.writeAll("x 1 b") catch {};
    return buf[0..w.end];
}

/// The bytes of BODY that parsed RUNS give STYLE, spaces dropped.
fn parsedRunBytes(runs: []const Run, body: []const u8, style: u8, buf: []u8) []const u8 {
    var n: usize = 0;
    for (runs) |run| {
        if (run.style != style) continue;
        n += noSpaces(body[run.a..run.z], buf[n..]).len;
    }
    return buf[0..n];
}

/// The bytes of BODY that RUNS string gives STYLE, spaces dropped.
fn runBytes(runs: []const u8, body: []const u8, style: u8, buf: []u8) []const u8 {
    var it = std.mem.tokenizeScalar(u8, runs, ' ');
    var n: usize = 0;
    while (it.next()) |a_s| {
        const a = std.fmt.parseInt(usize, a_s, 10) catch break;
        const len = std.fmt.parseInt(usize, it.next().?, 10) catch break;
        if (it.next().?[0] != style or a + len > body.len) continue;
        n += noSpaces(body[a .. a + len], buf[n..]).len;
    }
    return buf[0..n];
}

/// A random doc as the Inbox views build them: thread headings, nested
/// decision cards holding options, key/value and progress rows, prose and
/// code, list rows; its blocks on consecutive lines.
pub fn genDoc(r: std.Random, d: *Doc, a: std.mem.Allocator) !u32 {
    d.clear();
    var line: u32 = 0;
    var depth: u8 = 0;
    const nblocks = r.intRangeAtMost(usize, 1, 60);
    var b0: [600]u8 = undefined;
    var b1: [600]u8 = undefined;
    var b2: [600]u8 = undefined;
    var b3: [600]u8 = undefined;
    for (0..nblocks) |_| {
        const kind: Kind = @fromBackingInt(r.uintLessThan(u8, 11));
        var blk = Block{ .kind = kind, .line = line, .lines = r.intRangeAtMost(u32, 1, 3), .flags = r.int(u8) & 7 };
        var strs: [4][]const u8 = .{ "", "", "", "" };
        switch (kind) {
            .heading => {
                depth = 0;
                blk.tone = tones[r.uintLessThan(usize, tones.len)];
                strs = .{ genText(r, &b0, 12), genText(r, &b1, 3), sources[r.uintLessThan(usize, sources.len)], "" };
            },
            .card => {
                // Nested: a card one level inside the last, or a sibling at its level, or a new top one.
                const lv: u8 = switch (r.uintLessThan(u8, 3)) {
                    0 => @min(depth + 1, 5),
                    1 => @max(depth, 1),
                    else => 1,
                };
                depth = lv;
                blk.depth = lv;
                blk.tone = card_tones[r.uintLessThan(usize, card_tones.len)];
                strs = .{ genText(r, &b0, 1), genText(r, &b1, 14), "", "" };
            },
            .row => {
                depth = 0;
                blk.lines = 1;
                blk.tone = tones[r.uintLessThan(usize, tones.len)];
                strs = .{ genText(r, &b0, 1), genText(r, &b1, 10), genText(r, &b2, 2), sources[r.uintLessThan(usize, sources.len)] };
            },
            .code => {
                blk.depth = depth;
                var n: usize = 0;
                const nl = r.intRangeAtMost(usize, 0, 4);
                for (0..nl) |j| {
                    const t = genText(r, b2[n..], 6);
                    n += t.len;
                    if (j + 1 < nl and n < b2.len) {
                        b2[n] = '\n';
                        n += 1;
                    }
                }
                blk.lines = @intCast(nl + 2);
                strs = .{ genText(r, &b0, 1), b2[0..n], "", "" };
            },
            .progress => {
                blk.depth = depth;
                strs = .{ if (r.boolean()) "12-21 13:04" else "13:04", genText(r, &b1, 1), genText(r, &b2, 30), "" };
            },
            .prose => {
                blk.depth = depth;
                blk.indent = r.uintAtMost(u8, 8);
                strs = .{ genText(r, &b0, 40), if (r.boolean()) "- " else "", "", "" };
            },
            else => {
                blk.depth = depth;
                strs = .{ genText(r, &b0, 3), genText(r, &b1, 25), "", "" };
            },
        }
        switch (kind) {
            .progress => strs[3] = genRuns(r, &b3, strs[2]),
            .prose, .legend => strs[3] = genRuns(r, &b3, strs[0]),
            .kv, .option, .card => strs[3] = genRuns(r, &b3, strs[1]),
            else => {},
        }
        try d.add(a, blk, &strs);
        line += blk.lines;
    }
    d.finish();
    return line;
}

fn noSpaces(s: []const u8, buf: []u8) []const u8 {
    var n: usize = 0;
    for (s) |c| if (c != ' ' and c != '\n' and n < buf.len) {
        buf[n] = c;
        n += 1;
    };
    return buf[0..n];
}

test "property: a path wider than its row breaks after a slash, not inside a name" {
    const t = std.testing;
    const seed = test_seed.get(741);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var cuts: usize = 0;
    for (0..test_seed.scale(2000)) |trial| {
        errdefer test_seed.reportCase(seed, trial, "a path broke inside a name");
        var buf: [400]u8 = undefined;
        var n: usize = 0;
        for (0..r.intRangeAtMost(usize, 2, 12)) |_| {
            buf[n] = '/';
            n += 1;
            for (0..r.intRangeAtMost(usize, 1, 30)) |_| {
                buf[n] = "abcxyz019-_."[r.uintLessThan(usize, 12)];
                n += 1;
            }
        }
        const s = buf[0..n];
        const avail = r.intRangeAtMost(u16, 8, 100);
        var at: usize = 0;
        while (at < n) {
            const row = wrapRow(s, at, avail);
            try t.expect(row.next == row.end and row.end > at and row.cols <= avail);
            if (row.end < n) if (std.mem.lastIndexOfScalar(u8, s[at..@min(n, at + avail)], '/')) |slash| {
                if (slash >= avail / 3) {
                    try t.expectEqual(at + slash + 1, row.end);
                    cuts += 1;
                }
            };
            at = row.next;
        }
    }
    try t.expect(cuts > 500);
}

test "property: doc layout keeps every glyph inside the window, cards apart, wrapped rows hanging and the cursor's block in view" {
    const t = std.testing;
    const seed = test_seed.get(712);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var d: Doc = .{};
    defer d.deinit(t.allocator);
    const out = try t.allocator.create(Out);
    defer t.allocator.destroy(out);
    var reach = struct { wrapped_progress: usize = 0, wrapped_card: usize = 0, nested: usize = 0, scrolled: usize = 0, cut_words: usize = 0, code_runs: usize = 0, phone: usize = 0, wide: usize = 0 }{};
    const trials = test_seed.scale(1500);
    for (0..trials) |trial| {
        errdefer test_seed.reportCase(seed, trial, "a layout broke its promise");
        const total = try genDoc(r, &d, t.allocator);
        // Phone (40..60 columns) as often as desktop (up to 240).
        const w: u16 = if (r.boolean()) r.intRangeAtMost(u16, 40, 60) else r.intRangeAtMost(u16, 61, 240);
        const h: u16 = r.intRangeAtMost(u16, 4, 70);
        var hidden_buf: [2]fold.Range = undefined;
        var hidden: []const fold.Range = &.{};
        if (r.uintLessThan(u8, 4) == 0 and total > 4) {
            const a0 = r.uintLessThan(u64, total - 2);
            hidden_buf[0] = .{ .a = a0, .z = a0 + r.uintAtMost(u64, 3) };
            hidden = hidden_buf[0..1];
        }
        const v = View{ .w = w, .h = h, .top = r.uintAtMost(u64, total), .cursor = r.uintLessThan(u64, total), .select = r.boolean(), .hidden = hidden };
        layout(&d, v, out);
        if (w <= 60) reach.phone += 1;
        if (v.top > 0) reach.scrolled += 1;
        // No glyph past the window's right edge or bottom, no two texts on one cell.
        for (out.textsSlice(), 0..) |x, xi| {
            try t.expect(@as(u32, x.col) + x.cols <= w);
            try t.expect(x.row < h);
            try t.expectEqual(cols(x.bytes), x.cols);
            if (x.cols != x.bytes.len) reach.wide += 1;
            for (out.textsSlice()[xi + 1 ..]) |o| {
                if (o.row != x.row) continue;
                try t.expect(o.col >= x.col + x.cols or x.col >= o.col + o.cols);
            }
        }
        // A heading or section never touches a card it is not in.
        for (out.textsSlice()) |x| {
            const k = d.blocks.items[x.block].kind;
            if ((k != .heading and k != .section) or x.row == 0) continue;
            if (hidden.len == 0) try t.expect(out.level[x.row - 1] <= out.level[x.row]);
        }
        // Cards never overlap: a card around another is boxes above and below it.
        var cards: usize = 0;
        for (out.boxesSlice(), 0..) |bx, bi| {
            try t.expect(@as(u32, bx.col) + bx.cols <= w and @as(u32, bx.row) + bx.rows <= h);
            if (bx.kind != .card) continue;
            cards += 1;
            if (out.level[bx.row] > 1) reach.nested += 1;
            for (out.boxesSlice()[bi + 1 ..]) |o| {
                if (o.kind != .card) continue;
                const apart = o.row >= bx.row + bx.rows or bx.row >= o.row + o.rows or o.col >= bx.col + bx.cols or bx.col >= o.col + o.cols;
                try t.expect(apart);
            }
        }
        // A wrapped title, question, value, progress text, option or paragraph hangs every row under one column.
        for (d.blocks.items, 0..) |b, bi| {
            switch (b.kind) {
                .heading, .section, .legend, .card, .progress, .kv, .option, .prose => {},
                else => continue,
            }
            var col: ?u16 = null;
            var rows_seen: usize = 0;
            for (out.textsSlice()) |x| {
                if (x.block != bi or x.part != .body) continue;
                rows_seen += 1;
                if (col) |c| try t.expectEqual(c, x.col) else col = x.col;
            }
            if (b.kind == .progress and rows_seen > 1) reach.wrapped_progress += 1;
            if (b.kind == .card and rows_seen > 1) reach.wrapped_card += 1;
        }
        // The cursor's block is drawn.
        var cb: ?usize = null;
        for (d.blocks.items, 0..) |b, bi| {
            if (visible(b, hidden) and b.line <= v.cursor) cb = bi;
        }
        if (cb) |c| {
            var shown = false;
            for (out.block[0..h]) |bk| shown = shown or bk == c + 1;
            try t.expect(shown);
        }
        try t.expect(cards <= out.n_box);
        // No word lost: from the top in a tall window, every body drawn whole keeps all its characters.
        if (hidden.len == 0) {
            layout(&d, .{ .w = w, .h = max_rows, .top = 0, .cursor = 0 }, out);
            for (d.blocks.items, 0..) |b, bi| {
                switch (b.kind) {
                    .progress, .kv, .option, .prose => {},
                    else => continue,
                }
                var got: [4096]u8 = undefined;
                var gn: usize = 0;
                var code: [4096]u8 = undefined;
                var cn: usize = 0;
                var drawn = false;
                var bottom = false;
                for (out.block[0..max_rows], 0..) |bk, row| if (bk == bi + 1) {
                    drawn = true;
                    bottom = bottom or row + 1 >= max_rows;
                };
                if (!drawn or out.dropped > 0) continue;
                for (out.textsSlice()) |x| {
                    if (x.block != bi or (x.part != .body and x.part != .run)) continue;
                    gn += noSpaces(x.bytes, got[gn..]).len;
                    if (std.meta.eql(x.rgb, col_teal)) cn += noSpaces(x.bytes, code[cn..]).len;
                }
                if (bottom) continue;
                var want_buf: [4096]u8 = undefined;
                const body = d.str(if (b.kind == .progress) b.s[2] else b.s[if (b.kind == .prose) 0 else 1]);
                const want = noSpaces(body, &want_buf);
                try t.expectEqualStrings(want, got[0..gn]);
                // Code runs, and only they, are in the code colour.
                const want_code = parsedRunBytes(d.runsOf(b), body, 'c', &want_buf);
                try t.expectEqualStrings(want_code, code[0..cn]);
                if (cn > 0) reach.code_runs += 1;
                if (std.mem.indexOf(u8, body, "verylongidentifier") != null or std.mem.indexOf(u8, body, "https://") != null) reach.cut_words += 1;
            }
        }
    }
    // Reach: what the promise is about happened, often.
    try t.expect(reach.wrapped_progress > 50 and reach.wrapped_card > 50);
    try t.expect(reach.nested > 50);
    try t.expect(reach.scrolled > 100);
    try t.expect(reach.cut_words > 100);
    try t.expect(reach.code_runs > 100);
    try t.expect(reach.phone > 100);
    try t.expect(reach.wide > 100);
}

test "property: Doc.add parses inline style runs once, dropping malformed and mid-UTF8 entries" {
    const t = std.testing;
    const seed = test_seed.get(742);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var d: Doc = .{};
    defer d.deinit(t.allocator);
    var body_buf: [600]u8 = undefined;
    var runs_buf: [600]u8 = undefined;
    var want_buf: [600]u8 = undefined;
    var got_buf: [600]u8 = undefined;
    var total_runs: usize = 0;
    for (0..test_seed.scale(500)) |_| {
        d.clear();
        const body = genText(r, &body_buf, 16);
        const runs_str = genRuns(r, &runs_buf, body);
        try d.add(t.allocator, .{ .kind = .prose, .line = 0, .lines = 1 }, &.{ body, "", "", runs_str });
        d.finish();
        const b = d.blocks.items[0];
        // Raw runs string is not kept in d.bytes for run-bearing blocks.
        try t.expectEqual(@as(u32, 0), b.s[3].len);
        const parsed = d.runsOf(b);
        total_runs += parsed.len;
        // Every parsed run is strictly ascending, non-empty, in bounds, on UTF-8 boundaries.
        var prev_z: u32 = 0;
        for (parsed) |run| {
            try t.expect(run.a >= prev_z and run.z > run.a and run.z <= body.len);
            try t.expect(body[run.a] & 0xC0 != 0x80);
            try t.expect(run.z == body.len or body[run.z] & 0xC0 != 0x80);
            prev_z = run.z;
        }
        for ("bclkf") |st| {
            try t.expectEqualStrings(runBytes(runs_str, body, st, &want_buf), parsedRunBytes(parsed, body, st, &got_buf));
        }
    }
    try t.expect(total_runs > 200);
    // Mid-UTF-8 byte offset inside 'é' (2 bytes) is rejected cleanly.
    d.clear();
    try d.add(t.allocator, .{ .kind = .prose, .line = 0, .lines = 1 }, &.{ "é ok", "", "", "1 2 b 3 2 c" });
    d.finish();
    const got = d.runsOf(d.blocks.items[0]);
    try t.expectEqual(@as(usize, 1), got.len);
    try t.expectEqual(Run{ .a = 3, .z = 5, .style = 'c' }, got[0]);
}
