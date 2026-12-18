//! 4C Hybrid Reader + Mono Terminal renderer for varv's Inbox on SGTG v2.
//!
//! Translates Tern's packed Cell grid for Inbox panes (`*varv thread*`,
//! `*varv threads*`, `*varv inbox*`) into a mixed SGTG v2 FrameSlot:
//!   - Thread titles: mono blue `T###` + larger proportional bold headline + right-aligned status pill
//!   - Open asks & follow-ups: translucent Mocha glass LayerRect card with 3px left accent bar,
//!     proportional bold question, crisp mono options with `★ rec` / `✓ picked` & rounded selection pill
//!   - Worker prose: proportional TextSpans with Org emphasis delimiters stripped and `- *Label:*`
//!     bullets aligned in a clean mono label column
//!   - Code frames (`╭─ lang` … `╰─`): sunken dark LayerRect card with syntax-coloured mono inside
//!   - Thread list (`*varv threads*`): crisp JetBrains Mono with semantic Catppuccin Mocha column
//!     colours, rounded glass selection pill, and hairline group separators
//!
//! Zero heap allocations on the frame path.
const std = @import("std");
const proto = @import("sgtg2");
const draw = @import("draw.zig");
const sgtg2_backend = @import("sgtg2.zig");

// Catppuccin Mocha palette (matches ~/.config/design/tokens.edn)
const col_title: draw.Rgb = 0xeef1fc;
const col_text: draw.Rgb = 0xcdd6f4;
const col_dim: draw.Rgb = 0xa6adc8;
const col_faint: draw.Rgb = 0x6c7086;
const col_accent: draw.Rgb = 0xcba6f7;
const col_current: draw.Rgb = 0x89b4fa;
const col_ok: draw.Rgb = 0xa6e3a1;
const col_warn: draw.Rgb = 0xf9e2af;
const col_danger: draw.Rgb = 0xf38ba8;
const col_raised: draw.Rgb = 0x313244;
const col_deep: draw.Rgb = 0x11111b;
const col_outline: draw.Rgb = 0x45475a;

const RowKind = enum(u8) {
    blank,
    thread_title,
    ask_head,
    followup_head,
    sub_section,
    disclosure,
    ask_option,
    ask_meta,
    code_open,
    code_body,
    code_close,
    table,
    progress_row,
    list_row,
    list_legend,
    image_row,
    prose,
};

const RowInfo = struct {
    kind: RowKind = .blank,
    heading_level: u8 = 0,
    content_start: u16 = 0,
    end_col: u16 = 0,
    selected: bool = false,
    in_card: bool = false,
    accent: draw.Rgb = col_accent,
};

const Arena = struct {
    slot: *proto.FrameSlot,
    span_n: u32 = 0,
    utf8_n: u32 = 0,
    rect_n: u32 = 0,
    img_n: u32 = 0,

    fn addRect(self: *Arena, rc: proto.LayerRect) void {
        if (self.rect_n >= proto.MAX_RECTS) return;
        self.slot.rects[self.rect_n] = rc;
        self.rect_n += 1;
    }

    fn addSpan(
        self: *Arena,
        x_px: f32,
        y_px: f32,
        text: []const u8,
        font_px: u16,
        face_id: proto.FontFaceId,
        fg: draw.Rgb,
        alpha: u8,
        clip_x: i16,
        clip_y: i16,
        clip_w: u16,
        clip_h: u16,
    ) void {
        if (text.len == 0 or self.span_n >= proto.MAX_SPANS) return;
        const avail = proto.MAX_UTF8_BYTES -| self.utf8_n;
        if (avail == 0) return;
        const n: usize = @min(text.len, @min(avail, std.math.maxInt(u16)));
        // Don't split a UTF-8 sequence at the boundary.
        var len = n;
        while (len > 0 and (text[len - 1] & 0xc0) == 0x80 and len < text.len) len -= 1;
        if (len > 0 and len < text.len and (text[len - 1] & 0x80) != 0) len -= 1;
        if (len == 0) return;
        const off = self.utf8_n;
        @memcpy(self.slot.utf8_arena[off .. off + len], text[0..len]);
        self.utf8_n += @intCast(len);
        self.slot.spans[self.span_n] = .{
            .x_px = x_px,
            .y_px = y_px,
            .clip_x = clip_x,
            .clip_y = clip_y,
            .clip_w = clip_w,
            .clip_h = clip_h,
            .utf8_off = off,
            .utf8_len = @intCast(len),
            .font_px = @max(font_px, 8),
            .face_id = @intFromEnum(face_id),
            .flags = proto.SPAN_APPLY_SCROLL,
            .fg_rgba = sgtg2_backend.rgbToRgba(fg, alpha),
        };
        self.span_n += 1;
    }
};

fn rowToUtf8(row: []const draw.Cell, col0: usize, col1: usize, out: []u8) []const u8 {
    var len: usize = 0;
    const end = @min(col1, row.len);
    var c = @min(col0, end);
    while (c < end) : (c += 1) {
        if (row[c].cont) continue;
        const cp = row[c].cp;
        if (cp == 0 or cp == draw.img_placeholder) continue;
        var ub: [4]u8 = undefined;
        const n = std.unicode.utf8Encode(cp, &ub) catch continue;
        if (len + n > out.len) break;
        @memcpy(out[len .. len + n], ub[0..n]);
        len += n;
    }
    return out[0..len];
}

fn trimEndCol(row: []const draw.Cell) u16 {
    var e: usize = row.len;
    while (e > 0 and (row[e - 1].cp == ' ' or row[e - 1].cp == 0)) e -= 1;
    return @intCast(e);
}

fn hasImage(row: []const draw.Cell) bool {
    for (row) |cell| {
        if (cell.img_row > 0 and cell.cp == draw.img_placeholder) return true;
    }
    return false;
}

/// Detects an Org heading in a rendered cell row, whether leading stars are
/// literal (`** foo`) or hidden as spaces by clearBg (` * foo` with bold `*`).
fn detectHeading(row: []const draw.Cell, end_col: usize) struct { level: u8, start: u16 } {
    var k: usize = 0;
    while (k < end_col and k < 6 and row[k].cp == ' ') k += 1;
    var stars: usize = 0;
    while (k + stars < end_col and stars < 6 and row[k + stars].cp == '*') stars += 1;
    if (stars == 0 or k + stars >= end_col or row[k + stars].cp != ' ') return .{ .level = 0, .start = 0 };
    if (k == 0) {
        return .{ .level = @intCast(stars), .start = @intCast(stars + 1) };
    }
    // Hidden leading stars: clearBg turns the first (level - 1) stars into spaces,
    // leaving one bold `*` at column (level - 1).
    if (stars == 1 and row[k].bold) {
        return .{ .level = @intCast(k + 1), .start = @intCast(k + 2) };
    }
    return .{ .level = 0, .start = 0 };
}

fn isStatusGlyph(cp: u21) bool {
    return cp == 0x25CF or cp == 0x25D0 or cp == 0x2716 or cp == 0x2713 or cp == 0x25AA or cp == 0x00B7;
}

fn statusGlyphColor(cp: u21) draw.Rgb {
    return switch (cp) {
        0x25CF => col_warn, // ● needs you
        0x25D0 => col_current, // ◐ working
        0x2716 => col_danger, // ✖ stuck
        0x2713 => col_ok, // ✓ done
        else => col_faint, // ▪ archived, · quiet
    };
}

fn isDigit(c: u8) bool {
    return c >= '0' and c <= '9';
}

fn startsWithId(s: []const u8, prefix: u8) usize {
    if (s.len < 2 or s[0] != prefix or !isDigit(s[1])) return 0;
    var i: usize = 2;
    while (i < s.len and isDigit(s[i])) i += 1;
    if (i == s.len or s[i] == ' ') return i;
    return 0;
}

fn isOptionText(trimmed: []const u8) bool {
    var i: usize = 0;
    while (i < trimmed.len and i < 3 and isDigit(trimmed[i])) i += 1;
    return i > 0 and i + 1 < trimmed.len and trimmed[i] == '.' and trimmed[i + 1] == ' ';
}

fn isProgressText(trimmed: []const u8) bool {
    // "MM-dd HH:mm  ..."
    return trimmed.len >= 12 and isDigit(trimmed[0]) and isDigit(trimmed[1]) and trimmed[2] == '-' and
        isDigit(trimmed[3]) and isDigit(trimmed[4]) and trimmed[5] == ' ' and
        isDigit(trimmed[6]) and isDigit(trimmed[7]) and trimmed[8] == ':' and
        isDigit(trimmed[9]) and isDigit(trimmed[10]);
}

/// Strip Org inline emphasis markers (*bold*, ~code~, =verbatim=, /italic/)
/// cleanly so proportional TextSpans read like prose, not raw markup.
fn stripOrgInline(src: []const u8, out: []u8) []const u8 {
    var o: usize = 0;
    var i: usize = 0;
    while (i < src.len and o < out.len) {
        const c = src[i];
        const is_delim = (c == '*' or c == '~' or c == '=');
        const word_start = (i == 0 or src[i - 1] == ' ' or src[i - 1] == '(' or src[i - 1] == '[' or src[i - 1] == '"');
        if (is_delim and word_start and i + 2 < src.len and src[i + 1] != ' ' and src[i + 1] != c) {
            if (std.mem.indexOfScalarPos(u8, src, i + 2, c)) |close| {
                const after_ok = (close + 1 == src.len or
                    std.mem.indexOfScalar(u8, " \t.,;:!?)\"]'", src[close + 1]) != null);
                if (after_ok and src[close - 1] != ' ') {
                    const inner = src[i + 1 .. close];
                    const take = @min(inner.len, out.len - o);
                    @memcpy(out[o .. o + take], inner[0..take]);
                    o += take;
                    i = close + 1;
                    continue;
                }
            }
        }
        out[o] = c;
        o += 1;
        i += 1;
    }
    return out[0..o];
}

/// Parse a bullet like `- *Fix:* rest` into { label = "Fix", rest = "rest" }.
fn parseLabeledBullet(trimmed: []const u8) ?struct { label: []const u8, rest: []const u8 } {
    if (!std.mem.startsWith(u8, trimmed, "- ")) return null;
    const body = std.mem.trimStart(u8, trimmed[2..], " ");
    if (body.len < 4 or body[0] != '*') return null;
    const close = std.mem.indexOfScalarPos(u8, body, 2, '*') orelse return null;
    var label = body[1..close];
    var after = body[close + 1 ..];
    if (std.mem.endsWith(u8, label, ":")) {
        label = label[0 .. label.len - 1];
    } else if (std.mem.startsWith(u8, after, ":")) {
        after = after[1..];
    } else {
        return null;
    }
    if (label.len == 0 or label.len > 14) return null;
    return .{ .label = label, .rest = std.mem.trimStart(u8, after, " ") };
}

fn isSectionWord(w: []const u8) bool {
    if (w.len == 0 or w.len > 12) return false;
    for (w) |c| {
        if (!((c >= 'A' and c <= 'Z') or c == '-')) return false;
    }
    return true;
}

const ParsedTitle = struct {
    id: []const u8,
    title: []const u8,
    tail: []const u8,
    archived: bool,
    folded: bool,
};

/// Parse `* NEW T581 segel: ...  done · 57m` (after stripping `* `).
fn parseThreadTitle(s: []const u8) ParsedTitle {
    var rest = std.mem.trim(u8, s, " ");
    var folded = false;
    if (std.mem.endsWith(u8, rest, " …")) {
        folded = true;
        rest = std.mem.trimEnd(u8, rest[0 .. rest.len - " …".len], " ");
    }
    var archived = false;
    if (std.mem.indexOfScalar(u8, rest, ' ')) |sp| {
        const w = rest[0..sp];
        if (isSectionWord(w)) {
            archived = std.mem.eql(u8, w, "ARCHIVED");
            rest = std.mem.trimStart(u8, rest[sp + 1 ..], " ");
        }
    }
    var id: []const u8 = "";
    const id_len = startsWithId(rest, 'T');
    if (id_len > 0) {
        id = rest[0..id_len];
        rest = std.mem.trimStart(u8, rest[id_len..], " ");
    }
    var title = rest;
    var tail: []const u8 = "";
    if (std.mem.lastIndexOf(u8, rest, "  ")) |sep| {
        const cand = std.mem.trim(u8, rest[sep + 2 ..], " ");
        if (cand.len > 0 and cand.len <= 28) {
            title = std.mem.trimEnd(u8, rest[0..sep], " ");
            tail = cand;
        }
    }
    return .{ .id = id, .title = title, .tail = tail, .archived = archived, .folded = folded };
}

fn pillStyleForTail(tail: []const u8) struct { fg: draw.Rgb, fill: draw.Rgb, icon: []const u8 } {
    if (std.mem.startsWith(u8, tail, "done")) return .{ .fg = col_ok, .fill = col_ok, .icon = "✓ " };
    if (std.mem.startsWith(u8, tail, "working")) return .{ .fg = col_current, .fill = col_current, .icon = "◐ " };
    if (std.mem.startsWith(u8, tail, "stuck")) return .{ .fg = col_danger, .fill = col_danger, .icon = "✖ " };
    if (std.mem.startsWith(u8, tail, "waiting") or std.mem.startsWith(u8, tail, "stopped")) return .{ .fg = col_warn, .fill = col_warn, .icon = "● " };
    return .{ .fg = col_dim, .fill = col_raised, .icon = "" };
}

/// Apply semantic Catppuccin Mocha colours to a thread-list row in-place on `slot.cells`.
fn colorListRow(cells: []proto.TermCell, row: []const draw.Cell, end_col: usize, selected: bool) void {
    var line_buf: [512]u8 = undefined;
    const txt = rowToUtf8(row, 0, end_col, &line_buf);
    if (std.mem.startsWith(u8, std.mem.trimStart(u8, txt, " "), "▸ ") or
        std.mem.startsWith(u8, std.mem.trimStart(u8, txt, " "), "▾ "))
    {
        for (0..end_col) |c| cells[c].fg_rgba = sgtg2_backend.rgbToRgba(col_faint, 255);
        return;
    }

    const unseen = end_col > 0 and row[0].cp == 0x2022; // •
    const status_cp: u21 = if (end_col > 1 and isStatusGlyph(row[1].cp)) row[1].cp else if (end_col > 0 and isStatusGlyph(row[0].cp)) row[0].cp else 0;
    const status_col_idx: usize = if (end_col > 1 and isStatusGlyph(row[1].cp)) 1 else 0;
    const quiet = (status_cp == 0x00B7 or status_cp == 0x25AA); // · or ▪

    // Locate id column (`T\d+`) and trailing metadata (`1?`, `1f`, `57m`).
    var id_start: usize = status_col_idx + 1;
    while (id_start < end_col and row[id_start].cp == ' ') id_start += 1;
    var id_end = id_start;
    if (id_start < end_col and row[id_start].cp == 'T') {
        id_end += 1;
        while (id_end < end_col and row[id_end].cp >= '0' and row[id_end].cp <= '9') id_end += 1;
    }
    var title_start = id_end;
    while (title_start < end_col and row[title_start].cp == ' ') title_start += 1;

    // Right-hand metadata starts after a run of >=2 spaces near the end, or last token.
    var meta_start: usize = end_col;
    var k: usize = end_col;
    while (k > title_start) {
        k -= 1;
        if (row[k].cp == ' ' and k > title_start and row[k - 1].cp == ' ') {
            meta_start = k + 1;
            break;
        }
    }
    if (meta_start == end_col) {
        // Fallback: last whitespace-delimited token (age)
        var t = end_col;
        while (t > title_start and row[t - 1].cp != ' ') t -= 1;
        if (t > title_start) meta_start = t;
    }

    const title_fg: draw.Rgb = if (selected or unseen) col_text else if (quiet) col_faint else col_dim;
    const id_fg: draw.Rgb = if (selected) col_current else col_faint;

    for (0..end_col) |c| {
        if (c == 0 and unseen) {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(col_accent, 255);
            cells[c].attrs |= proto.ATTR_BOLD;
        } else if (c == status_col_idx and status_cp != 0) {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(statusGlyphColor(status_cp), 255);
        } else if (c >= id_start and c < id_end) {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(id_fg, 255);
            if (selected) cells[c].attrs |= proto.ATTR_BOLD;
        } else if (c >= title_start and c < meta_start) {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(title_fg, 255);
            if (unseen) cells[c].attrs |= proto.ATTR_BOLD;
        } else if (c >= meta_start) {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(col_faint, 255);
        }
    }

    // Highlight `N?` (asks) in warn and `Nf` (follow-ups) in danger inside the right column.
    var m = meta_start;
    while (m < end_col) : (m += 1) {
        const cp = row[m].cp;
        if (cp == '?' or cp == 'f') {
            if (m > meta_start and row[m - 1].cp >= '0' and row[m - 1].cp <= '9') {
                var a = m - 1;
                while (a > meta_start and row[a - 1].cp >= '0' and row[a - 1].cp <= '9') a -= 1;
                const badge_fg: draw.Rgb = if (cp == '?') col_warn else col_danger;
                for (a .. m + 1) |bi| {
                    cells[bi].fg_rgba = sgtg2_backend.rgbToRgba(badge_fg, 255);
                    cells[bi].attrs |= proto.ATTR_BOLD;
                }
            }
        }
    }
}

fn colorLegendRow(cells: []proto.TermCell, row: []const draw.Cell, end_col: usize) void {
    for (0..end_col) |c| {
        const cp = row[c].cp;
        if (isStatusGlyph(cp)) {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(statusGlyphColor(cp), 255);
        } else if (cp == 0x2022) {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(col_accent, 255);
        } else {
            cells[c].fg_rgba = sgtg2_backend.rgbToRgba(col_faint, 255);
        }
    }
}

fn blankRowCells(cells: []proto.TermCell) void {
    for (cells) |*cell| {
        cell.* = .{ .cp = ' ', .fg_rgba = sgtg2_backend.rgbToRgba(col_text, 255), .bg_rgba = 0, .attrs = 0 };
    }
}

/// Main entry point: render rows `[row_offset .. row_offset + max_r)` of `grid`
/// in 4C Hybrid Reader + Mono Terminal style directly into `slot`.
pub fn translateInboxSlice(
    slot: *proto.FrameSlot,
    grid: *const [draw.rows_max][draw.cols_max]draw.Cell,
    prev: *[draw.rows_max][draw.cols_max]draw.Cell,
    prev_valid: *bool,
    row_offset: u16,
    rows_in: u16,
    cols_in: u16,
    cy: u16,
    cx: u16,
    cursor_style: u8,
    cursor_vis: bool,
    cell_w: u16,
    cell_h: u16,
    base_font_px: u16,
    asc: u16,
    scroll_y_px: f32,
    glass: bool,
) void {
    const cw_f: f32 = @floatFromInt(@max(cell_w, 1));
    const ch_f: f32 = @floatFromInt(@max(cell_h, 1));
    const asc_f: f32 = @floatFromInt(@min(@max(asc, 8), @max(cell_h, 9) - 1));
    const pad_x_u: u16 = 14;
    const pad_y_u: u16 = 8;
    const pad_x_f: f32 = @floatFromInt(pad_x_u);
    const pad_y_f: f32 = @floatFromInt(pad_y_u);

    const avail_r: u16 = if (row_offset >= draw.rows_max) 0 else draw.rows_max - row_offset;
    const max_r: u16 = @min(rows_in, @min(@as(u16, @intCast(proto.MAX_ROWS)), avail_r));
    const max_c: u16 = if (max_r == 0) 0 else @min(cols_in, @min(@as(u16, @intCast(proto.MAX_CELLS / max_r)), @as(u16, draw.cols_max)));
    const total_cells: u32 = @as(u32, max_r) * @as(u32, max_c);

    slot.meta.flags = proto.FLAG_READY | proto.FLAG_FOCUSED | (if (glass) 0 else proto.FLAG_OPAQUE) |
        (if (cursor_vis) proto.FLAG_CURSOR_VIS else 0) |
        (if (!prev_valid.*) proto.FLAG_FULL_DAMAGE else 0);
    slot.meta.cols = max_c;
    slot.meta.rows = max_r;
    slot.meta.pad_x = pad_x_u;
    slot.meta.pad_y = pad_y_u;
    slot.meta.cell_count = total_cells;
    slot.meta.cursor_x_px = pad_x_f + @as(f32, @floatFromInt(cx)) * cw_f;
    slot.meta.cursor_y_px = pad_y_f + @as(f32, @floatFromInt(cy)) * ch_f;
    slot.meta.cursor_w_px = cw_f;
    slot.meta.cursor_h_px = ch_f;
    slot.meta.cursor_style = cursor_style;
    slot.meta.scroll_y_px = scroll_y_px;
    slot.meta.bg_rgba = if (glass) sgtg2_backend.glass_bg_rgba else sgtg2_backend.rgbToRgba(0x1e1e2e, 255);
    slot.meta.fg_rgba = sgtg2_backend.rgbToRgba(col_text, 255);
    slot.meta.cursor_rgba = sgtg2_backend.rgbToRgba(col_current, 255);
    slot.meta.cursor_text_rgba = sgtg2_backend.rgbToRgba(0x1e1e2e, 255);

    const pane_w_f: f32 = @as(f32, @floatFromInt(max_c)) * cw_f;
    const card_w_f: f32 = @min(pane_w_f, 88.0 * cw_f);
    const curline_bg = draw.face(.cursorline);

    var info: [proto.MAX_ROWS]RowInfo = undefined;
    var arena = Arena{ .slot = slot };
    var in_code = false;
    var in_card = false;
    var card_accent: draw.Rgb = col_accent;
    var line_buf: [1024]u8 = undefined;

    // Pass 1: Classify every visible row.
    for (0..max_r) |r| {
        const gr = @as(usize, row_offset) + r;
        const row = grid[gr][0..max_c];
        const end_col = trimEndCol(row);
        var ri = RowInfo{ .end_col = end_col };
        // Cursorline detection: Tern fills the cursor row with face(.cursorline) and clear=false.
        if (max_c > 0 and !row[0].clear and row[0].bg == curline_bg) ri.selected = true;

        if (end_col == 0) {
            ri.kind = .blank;
            ri.in_card = in_card;
            ri.accent = card_accent;
            info[r] = ri;
            continue;
        }
        // Keep active cmdline (`:…`) or image rows on the cell grid.
        if ((cursor_vis and cursor_style == proto.CURSOR_BAR and r == cy) or hasImage(row)) {
            ri.kind = .image_row;
            ri.in_card = in_card;
            ri.accent = card_accent;
            info[r] = ri;
            continue;
        }

        const raw_txt = rowToUtf8(row, 0, end_col, &line_buf);
        const trimmed = std.mem.trim(u8, raw_txt, " ");

        // Code frames (`╭─ lang` … `╰─`)
        if (std.mem.startsWith(u8, trimmed, "╭─")) {
            in_code = true;
            ri.kind = .code_open;
            ri.in_card = in_card;
            ri.accent = card_accent;
            info[r] = ri;
            continue;
        }
        if (in_code) {
            if (std.mem.startsWith(u8, trimmed, "╰─")) {
                in_code = false;
                ri.kind = .code_close;
            } else {
                ri.kind = .code_body;
            }
            ri.in_card = in_card;
            ri.accent = card_accent;
            info[r] = ri;
            continue;
        }

        // Thread list legend or rows (`*varv threads*`)
        if (std.mem.startsWith(u8, trimmed, "● you") and std.mem.indexOf(u8, trimmed, "working") != null) {
            in_card = false;
            ri.kind = .list_legend;
            info[r] = ri;
            continue;
        }
        const looks_list = blk: {
            if (end_col >= 2 and (row[0].cp == 0x2022 or row[0].cp == ' ') and isStatusGlyph(row[1].cp)) break :blk true;
            if (end_col >= 1 and isStatusGlyph(row[0].cp) and end_col >= 3 and row[1].cp == ' ') break :blk true;
            if (std.mem.startsWith(u8, trimmed, "▸ ") and std.mem.indexOf(u8, trimmed, "archived") != null) break :blk true;
            if (std.mem.startsWith(u8, trimmed, "▾ ") and std.mem.indexOf(u8, trimmed, "archived") != null) break :blk true;
            break :blk false;
        };
        if (looks_list) {
            in_card = false;
            ri.kind = .list_row;
            info[r] = ri;
            continue;
        }

        // Org headings
        const hd = detectHeading(row, end_col);
        if (hd.level > 0) {
            ri.heading_level = hd.level;
            ri.content_start = hd.start;
            const htxt = rowToUtf8(row, hd.start, end_col, &line_buf);
            if (hd.level == 1) {
                in_card = false;
                ri.kind = .thread_title;
            } else if (hd.level == 2) {
                if (startsWithId(htxt, 'a') > 0) {
                    in_card = true;
                    card_accent = if (std.mem.indexOf(u8, htxt, "[review]") != null) col_warn else col_accent;
                    ri.kind = .ask_head;
                    ri.in_card = true;
                    ri.accent = card_accent;
                } else if (startsWithId(htxt, 'f') > 0) {
                    in_card = true;
                    card_accent = col_danger;
                    ri.kind = .followup_head;
                    ri.in_card = true;
                    ri.accent = card_accent;
                } else {
                    in_card = false;
                    ri.kind = .sub_section;
                }
            } else if (hd.level == 3 and (std.mem.startsWith(u8, htxt, "Details") or std.mem.startsWith(u8, htxt, "Answer"))) {
                ri.kind = .disclosure;
                ri.in_card = in_card;
                ri.accent = card_accent;
            } else {
                ri.kind = .sub_section;
                ri.in_card = in_card;
                ri.accent = card_accent;
            }
            info[r] = ri;
            continue;
        }

        // Non-heading rows
        if (std.mem.startsWith(u8, trimmed, "|")) {
            ri.kind = .table;
        } else if (isProgressText(trimmed)) {
            ri.kind = .progress_row;
        } else if (in_card and isOptionText(trimmed)) {
            ri.kind = .ask_option;
        } else if (in_card and (std.mem.startsWith(u8, trimmed, "revision ") or std.mem.startsWith(u8, trimmed, "Why: "))) {
            ri.kind = .ask_meta;
        } else {
            ri.kind = .prose;
        }
        ri.in_card = in_card;
        ri.accent = card_accent;
        info[r] = ri;
    }

    // Pass 2: Emit Layer-0 SDF LayerRects (cards, accent stripes, code frames, selection pills, dividers).
    {
        var r: usize = 0;
        while (r < max_r) {
            if (info[r].kind == .ask_head or info[r].kind == .followup_head) {
                const start_r = r;
                const accent = info[r].accent;
                var end_r = r;
                r += 1;
                while (r < max_r and info[r].in_card and info[r].kind != .ask_head and info[r].kind != .followup_head) : (r += 1) {
                    if (info[r].kind != .blank) end_r = r;
                }
                const cy0 = pad_y_f + @as(f32, @floatFromInt(start_r)) * ch_f - 4.0;
                const ch_card = @as(f32, @floatFromInt(end_r - start_r + 1)) * ch_f + 8.0;
                const cx0 = @max(pad_x_f - 8.0, 2.0);
                // Card body
                arena.addRect(.{
                    .x_px = cx0,
                    .y_px = cy0,
                    .w_px = card_w_f + 12.0,
                    .h_px = ch_card,
                    .radius_px = 8.0,
                    .border_w_px = 1.0,
                    .fill_rgba = sgtg2_backend.rgbToRgba(col_raised, 148),
                    .border_rgba = sgtg2_backend.rgbToRgba(accent, 96),
                    .layer = 0,
                    .flags = proto.RECT_APPLY_SCROLL,
                });
                // 3px left accent stripe
                arena.addRect(.{
                    .x_px = cx0,
                    .y_px = cy0 + 2.0,
                    .w_px = 3.5,
                    .h_px = @max(ch_card - 4.0, 2.0),
                    .radius_px = 2.0,
                    .border_w_px = 0.0,
                    .fill_rgba = sgtg2_backend.rgbToRgba(accent, 235),
                    .border_rgba = 0,
                    .layer = 0,
                    .flags = proto.RECT_APPLY_SCROLL,
                });
                continue;
            }
            if (info[r].kind == .code_open) {
                const start_r = r;
                var end_r = r;
                r += 1;
                while (r < max_r) : (r += 1) {
                    end_r = r;
                    if (info[r].kind == .code_close) {
                        r += 1;
                        break;
                    }
                    if (info[r].kind != .code_body) break;
                }
                const cy0 = pad_y_f + @as(f32, @floatFromInt(start_r)) * ch_f + 2.0;
                const ch_code = @max(@as(f32, @floatFromInt(end_r - start_r + 1)) * ch_f - 4.0, ch_f);
                arena.addRect(.{
                    .x_px = @max(pad_x_f - 4.0, 2.0),
                    .y_px = cy0,
                    .w_px = card_w_f + 6.0,
                    .h_px = ch_code,
                    .radius_px = 7.0,
                    .border_w_px = 1.0,
                    .fill_rgba = sgtg2_backend.rgbToRgba(col_deep, 138),
                    .border_rgba = sgtg2_backend.rgbToRgba(col_outline, 115),
                    .layer = 0,
                    .flags = proto.RECT_APPLY_SCROLL,
                });
                continue;
            }
            r += 1;
        }
    }

    // Per-row selection pills & quiet dividers
    for (0..max_r) |r| {
        const gr = @as(usize, row_offset) + r;
        const row = grid[gr][0..max_c];
        const ri = info[r];
        const ry = pad_y_f + @as(f32, @floatFromInt(r)) * ch_f;

        if (ri.kind == .thread_title) {
            arena.addRect(.{
                .x_px = pad_x_f,
                .y_px = ry + ch_f - 1.0,
                .w_px = card_w_f,
                .h_px = 1.0,
                .radius_px = 0.0,
                .border_w_px = 0.0,
                .fill_rgba = sgtg2_backend.rgbToRgba(col_outline, 110),
                .border_rgba = 0,
                .layer = 0,
                .flags = proto.RECT_APPLY_SCROLL,
            });
        } else if (ri.kind == .sub_section and ri.heading_level == 2 and r > 0) {
            arena.addRect(.{
                .x_px = pad_x_f,
                .y_px = ry + 1.0,
                .w_px = card_w_f,
                .h_px = 1.0,
                .radius_px = 0.0,
                .border_w_px = 0.0,
                .fill_rgba = sgtg2_backend.rgbToRgba(col_outline, 80),
                .border_rgba = 0,
                .layer = 0,
                .flags = proto.RECT_APPLY_SCROLL,
            });
        } else if (ri.kind == .blank and r > 0 and r + 1 < max_r and info[r - 1].kind == .list_row and info[r + 1].kind == .list_row) {
            arena.addRect(.{
                .x_px = pad_x_f,
                .y_px = ry + ch_f * 0.5,
                .w_px = pane_w_f - 8.0,
                .h_px = 1.0,
                .radius_px = 0.0,
                .border_w_px = 0.0,
                .fill_rgba = sgtg2_backend.rgbToRgba(col_outline, 85),
                .border_rgba = 0,
                .layer = 0,
                .flags = proto.RECT_APPLY_SCROLL,
            });
        }

        if (ri.kind == .list_row and ri.selected) {
            arena.addRect(.{
                .x_px = @max(pad_x_f - 6.0, 2.0),
                .y_px = ry + 1.0,
                .w_px = pane_w_f + 8.0,
                .h_px = @max(ch_f - 2.0, 4.0),
                .radius_px = 6.0,
                .border_w_px = 1.0,
                .fill_rgba = sgtg2_backend.rgbToRgba(col_raised, 205),
                .border_rgba = sgtg2_backend.rgbToRgba(col_current, 82),
                .layer = 0,
                .flags = proto.RECT_APPLY_SCROLL,
            });
        } else if (ri.kind == .ask_option) {
            const txt = rowToUtf8(row, 0, ri.end_col, &line_buf);
            const picked = std.mem.indexOf(u8, txt, "<- picked") != null;
            if (picked or ri.selected) {
                arena.addRect(.{
                    .x_px = pad_x_f + 2.0,
                    .y_px = ry + 1.0,
                    .w_px = @max(card_w_f - 4.0, cw_f),
                    .h_px = @max(ch_f - 2.0, 4.0),
                    .radius_px = 5.0,
                    .border_w_px = if (picked) 1.0 else 0.0,
                    .fill_rgba = sgtg2_backend.rgbToRgba(ri.accent, if (picked) 42 else 28),
                    .border_rgba = if (picked) sgtg2_backend.rgbToRgba(ri.accent, 90) else 0,
                    .layer = 0,
                    .flags = proto.RECT_APPLY_SCROLL,
                });
            }
        } else if (ri.selected and !ri.in_card and ri.kind != .blank) {
            arena.addRect(.{
                .x_px = @max(pad_x_f - 6.0, 2.0),
                .y_px = ry + 1.0,
                .w_px = card_w_f + 8.0,
                .h_px = @max(ch_f - 2.0, 4.0),
                .radius_px = 5.0,
                .border_w_px = 0.0,
                .fill_rgba = sgtg2_backend.rgbToRgba(col_raised, 130),
                .border_rgba = 0,
                .layer = 0,
                .flags = proto.RECT_APPLY_SCROLL,
            });
        }
    }

    // Pass 3: Populate cells, GPU images, and styled/proportional TextSpans.
    var clean_buf: [1024]u8 = undefined;
    var fmt_buf: [1024]u8 = undefined;
    const title_px: u16 = @min(@max(cell_h -| 1, base_font_px), base_font_px + 3);
    const ask_px: u16 = @min(@max(cell_h -| 1, base_font_px), base_font_px + 1);
    const meta_px: u16 = @max(base_font_px -| 3, 10);
    const badge_px: u16 = @max(base_font_px -| 2, 10);

    for (0..max_r) |r| {
        const gr = @as(usize, row_offset) + r;
        const row = grid[gr][0..max_c];
        const ri = info[r];
        const changed = !prev_valid.* or !std.mem.eql(u8, std.mem.sliceAsBytes(row), std.mem.sliceAsBytes(prev[gr][0..max_c]));
        if (changed) slot.meta.markRowDirty(r);

        const base = r * max_c;
        const row_cells = slot.cells[base .. base + max_c];
        const ry = pad_y_f + @as(f32, @floatFromInt(r)) * ch_f;
        const baseline_y = ry + asc_f;
        const clip_y_i: i16 = @intFromFloat(@max(ry - 4.0, 0.0));
        const clip_h_u: u16 = @intFromFloat(ch_f + 8.0);

        var handled_by_spans = false;

        switch (ri.kind) {
            .thread_title => {
                const raw = rowToUtf8(row, ri.content_start, ri.end_col, &line_buf);
                const pt = parseThreadTitle(raw);
                var x = pad_x_f;
                if (pt.id.len > 0) {
                    arena.addSpan(x, baseline_y, pt.id, badge_px, .mono_bold, if (pt.archived) col_faint else col_current, 255, 0, 0, 0, 0);
                    x += @as(f32, @floatFromInt(pt.id.len + 2)) * cw_f;
                }
                var pill_w: f32 = 0.0;
                if (pt.tail.len > 0) {
                    const ps = pillStyleForTail(pt.tail);
                    const pill_txt = std.fmt.bufPrint(&fmt_buf, "{s}{s}", .{ ps.icon, pt.tail }) catch pt.tail;
                    const pill_chars: f32 = @floatFromInt(pill_txt.len);
                    pill_w = pill_chars * cw_f * 0.86 + 14.0;
                    const pill_x = pad_x_f + @max(card_w_f - pill_w, x - pad_x_f + 20.0);
                    if (pill_x + pill_w <= pad_x_f + pane_w_f + 8.0) {
                        arena.addRect(.{
                            .x_px = pill_x,
                            .y_px = ry + 3.0,
                            .w_px = pill_w,
                            .h_px = @max(ch_f - 6.0, 12.0),
                            .radius_px = 5.0,
                            .border_w_px = 1.0,
                            .fill_rgba = sgtg2_backend.rgbToRgba(ps.fill, 34),
                            .border_rgba = sgtg2_backend.rgbToRgba(ps.fill, 72),
                            .layer = 0,
                            .flags = proto.RECT_APPLY_SCROLL,
                        });
                        arena.addSpan(pill_x + 7.0, baseline_y - 1.0, pill_txt, meta_px, .mono_bold, ps.fg, 255, 0, 0, 0, 0);
                    }
                }
                const title_max_w = @max(card_w_f - (x - pad_x_f) - pill_w - 12.0, cw_f * 8.0);
                const title_txt = if (pt.folded)
                    (std.fmt.bufPrint(&clean_buf, "{s} …", .{pt.title}) catch pt.title)
                else
                    pt.title;
                arena.addSpan(
                    x,
                    baseline_y,
                    title_txt,
                    title_px,
                    .prose_bold,
                    if (pt.archived) col_faint else col_title,
                    255,
                    @intFromFloat(x),
                    clip_y_i,
                    @intFromFloat(title_max_w),
                    clip_h_u,
                );
                handled_by_spans = true;
            },

            .ask_head, .followup_head => {
                const raw = rowToUtf8(row, ri.content_start, ri.end_col, &line_buf);
                const id_len = if (ri.kind == .ask_head) startsWithId(raw, 'a') else startsWithId(raw, 'f');
                const id_s = raw[0..id_len];
                var q_s = std.mem.trimStart(u8, raw[id_len..], " ");
                const is_review = std.mem.indexOf(u8, q_s, "[review]") != null;
                if (std.mem.indexOf(u8, q_s, "  [")) |tag_i| {
                    q_s = std.mem.trimEnd(u8, q_s[0..tag_i], " ");
                }
                const kind_lbl: []const u8 = if (ri.kind == .followup_head)
                    "● FOLLOW-UP "
                else if (is_review)
                    "● REVIEW "
                else
                    "● ASK ";
                const badge = std.fmt.bufPrint(&fmt_buf, "{s}{s}", .{ kind_lbl, id_s }) catch id_s;
                const bx = pad_x_f + 4.0;
                arena.addSpan(bx, baseline_y, badge, meta_px, .mono_bold, ri.accent, 255, 0, 0, 0, 0);
                // Display column count of badge (`●` is 3 UTF-8 bytes, 1 display cell).
                const badge_cells: usize = (badge.len - 2) + 2;
                const qx = bx + @as(f32, @floatFromInt(badge_cells)) * cw_f * 0.88;
                const q_max_w = @max(card_w_f - (qx - pad_x_f), cw_f * 10.0);
                arena.addSpan(
                    qx,
                    baseline_y,
                    q_s,
                    ask_px,
                    .prose_bold,
                    col_title,
                    255,
                    @intFromFloat(qx),
                    clip_y_i,
                    @intFromFloat(q_max_w),
                    clip_h_u,
                );
                handled_by_spans = true;
            },

            .ask_option => {
                const raw = std.mem.trim(u8, rowToUtf8(row, 0, ri.end_col, &line_buf), " ");
                const picked = std.mem.indexOf(u8, raw, "<- picked") != null;
                const rec = std.mem.indexOf(u8, raw, "(recommended)") != null;
                var label = raw;
                if (std.mem.indexOf(u8, label, "  <- picked")) |p| label = label[0..p];
                if (std.mem.indexOf(u8, label, "  (recommended)")) |p| label = label[0..p];
                const prefix: []const u8 = if (picked or ri.selected) "▸ " else "  ";
                const opt_txt = std.fmt.bufPrint(&fmt_buf, "{s}{s}", .{ prefix, label }) catch label;
                const ox = pad_x_f + 6.0;
                const fg: draw.Rgb = if (picked or ri.selected) col_text else col_dim;
                arena.addSpan(ox, baseline_y, opt_txt, base_font_px -| 1, if (picked) .mono_bold else .mono_regular, fg, 255, @intFromFloat(ox), clip_y_i, @intFromFloat(@max(card_w_f - 14.0 * cw_f, cw_f * 8.0)), clip_h_u);
                if (picked or rec) {
                    const tag_s: []const u8 = if (picked and rec) "★ rec  ✓ picked" else if (picked) "✓ picked" else "★ rec";
                    const tag_fg: draw.Rgb = if (picked and !rec) col_ok else col_accent;
                    const tag_w: f32 = @as(f32, @floatFromInt(tag_s.len)) * cw_f * 0.86;
                    const tx = pad_x_f + @max(card_w_f - tag_w - 4.0, ox - pad_x_f + 8.0 * cw_f);
                    arena.addSpan(tx, baseline_y, tag_s, meta_px, .mono_bold, tag_fg, 255, 0, 0, 0, 0);
                }
                handled_by_spans = true;
            },

            .ask_meta => {
                const raw = std.mem.trim(u8, rowToUtf8(row, 0, ri.end_col, &line_buf), " ");
                arena.addSpan(pad_x_f + 8.0, baseline_y, raw, meta_px, .mono_regular, col_dim, 255, @intFromFloat(pad_x_f), clip_y_i, @intFromFloat(card_w_f), clip_h_u);
                handled_by_spans = true;
            },

            .disclosure => {
                const raw = std.mem.trim(u8, rowToUtf8(row, ri.content_start, ri.end_col, &line_buf), " ");
                const folded = std.mem.endsWith(u8, raw, "…");
                const is_details = std.mem.startsWith(u8, raw, "Details");
                const is_answer = std.mem.startsWith(u8, raw, "Answer");
                const label: []const u8 = if (is_details)
                    (if (folded) "▸ Details   (TAB)" else "▾ Details")
                else if (is_answer)
                    (if (folded) "▸ Answer    (i)" else "▾ Answer   (i to edit)")
                else
                    raw;
                arena.addSpan(pad_x_f + 6.0, baseline_y, label, meta_px, .mono_bold, col_dim, 255, 0, 0, 0, 0);
                handled_by_spans = true;
            },

            .sub_section => {
                const raw = std.mem.trim(u8, rowToUtf8(row, ri.content_start, ri.end_col, &line_buf), " ");
                const folded = std.mem.endsWith(u8, raw, "…");
                if (ri.heading_level == 2 and std.mem.startsWith(u8, raw, "Last message from ")) {
                    var who = raw["Last message from ".len..];
                    if (folded) who = std.mem.trimEnd(u8, who[0 .. who.len - "…".len], " ");
                    const lbl = std.fmt.bufPrint(&fmt_buf, "{s}LAST MESSAGE · {s}", .{ if (folded) "▸ " else "", who }) catch raw;
                    arena.addSpan(pad_x_f, baseline_y, lbl, meta_px, .mono_bold, col_dim, 255, 0, 0, 0, 0);
                } else if (ri.heading_level == 2 and (std.mem.startsWith(u8, raw, "Progress") or std.mem.startsWith(u8, raw, "Worker"))) {
                    const base_name: []const u8 = if (std.mem.startsWith(u8, raw, "Progress")) "PROGRESS" else "WORKER";
                    const lbl = std.fmt.bufPrint(&fmt_buf, "{s}{s}", .{ if (folded) "▸ " else "▾ ", base_name }) catch base_name;
                    arena.addSpan(pad_x_f, baseline_y, lbl, meta_px, .mono_bold, col_faint, 255, 0, 0, 0, 0);
                } else {
                    const clean = stripOrgInline(raw, &clean_buf);
                    arena.addSpan(pad_x_f + 4.0, baseline_y, clean, base_font_px, .prose_bold, col_accent, 255, @intFromFloat(pad_x_f), clip_y_i, @intFromFloat(card_w_f), clip_h_u);
                }
                handled_by_spans = true;
            },

            .code_open => {
                const raw = std.mem.trim(u8, rowToUtf8(row, 0, ri.end_col, &line_buf), " ");
                const lang = if (std.mem.startsWith(u8, raw, "╭─")) std.mem.trim(u8, raw["╭─".len..], " ") else raw;
                const lbl = if (lang.len > 0) lang else "code";
                arena.addSpan(pad_x_f + 6.0, baseline_y, lbl, meta_px, .mono_bold, col_faint, 255, 0, 0, 0, 0);
                handled_by_spans = true;
            },

            .code_close => {
                handled_by_spans = true;
            },

            .prose => {
                const raw = rowToUtf8(row, 0, ri.end_col, &line_buf);
                const lead_sp = raw.len - std.mem.trimStart(u8, raw, " ").len;
                const trimmed = raw[lead_sp..];
                const extra_indent: f32 = if (lead_sp > 4) @as(f32, @floatFromInt(@min(lead_sp - 4, 8))) * cw_f * 0.6 else 0.0;
                const x0 = pad_x_f + (if (ri.in_card) @as(f32, 8.0) else @as(f32, 0.0)) + extra_indent;
                const max_w = @max(card_w_f - (x0 - pad_x_f), cw_f * 10.0);

                if (parseLabeledBullet(trimmed)) |lb| {
                    // Crisp 4C tabular key/value bullet: `• Fix    proportional text`
                    const key_txt = std.fmt.bufPrint(&fmt_buf, "• {s}", .{lb.label}) catch lb.label;
                    arena.addSpan(x0, baseline_y, key_txt, meta_px, .mono_bold, col_accent, 255, 0, 0, 0, 0);
                    const col_w: f32 = @max(@as(f32, @floatFromInt(lb.label.len + 3)) * cw_f, 12.0 * cw_f);
                    const rx = x0 + col_w;
                    const clean = stripOrgInline(lb.rest, &clean_buf);
                    arena.addSpan(rx, baseline_y, clean, base_font_px, .prose_regular, col_text, 255, @intFromFloat(rx), clip_y_i, @intFromFloat(@max(card_w_f - (rx - pad_x_f), cw_f * 8.0)), clip_h_u);
                } else if (std.mem.startsWith(u8, trimmed, "- ")) {
                    arena.addSpan(x0, baseline_y, "•", base_font_px, .mono_bold, col_accent, 255, 0, 0, 0, 0);
                    const clean = stripOrgInline(std.mem.trimStart(u8, trimmed[2..], " "), &clean_buf);
                    const rx = x0 + 2.0 * cw_f;
                    arena.addSpan(rx, baseline_y, clean, base_font_px, .prose_regular, col_text, 255, @intFromFloat(rx), clip_y_i, @intFromFloat(@max(max_w - 2.0 * cw_f, cw_f * 8.0)), clip_h_u);
                } else {
                    const is_link = std.mem.startsWith(u8, trimmed, "/") or std.mem.startsWith(u8, trimmed, "~/") or std.mem.startsWith(u8, trimmed, "http://") or std.mem.startsWith(u8, trimmed, "https://");
                    const is_summary = (r > 0 and info[r - 1].kind == .thread_title);
                    const clean = stripOrgInline(trimmed, &clean_buf);
                    const fg: draw.Rgb = if (is_link) col_current else if (is_summary) col_dim else col_text;
                    const face: proto.FontFaceId = if (is_link) .mono_regular else .prose_regular;
                    const fpx: u16 = if (is_link) meta_px else if (is_summary) base_font_px -| 1 else base_font_px;
                    arena.addSpan(x0, baseline_y, clean, fpx, face, fg, 255, @intFromFloat(x0), clip_y_i, @intFromFloat(max_w), clip_h_u);
                }
                handled_by_spans = true;
            },

            else => {},
        }

        if (handled_by_spans) {
            blankRowCells(row_cells);
        } else {
            // Monospace cells path: list rows, code bodies, tables, progress, images.
            var c: usize = 0;
            while (c < max_c) : (c += 1) {
                const cell = row[c];
                if (cell.img_row == 1 and cell.img_col == 0 and cell.cp == draw.img_placeholder and arena.img_n < proto.MAX_IMAGES) {
                    var run_cols: usize = 1;
                    while (c + run_cols < max_c and row[c + run_cols].cp == draw.img_placeholder and row[c + run_cols].img_row == 1) : (run_cols += 1) {}
                    var run_rows: usize = 1;
                    while (r + run_rows < max_r and grid[gr + run_rows][c].cp == draw.img_placeholder and grid[gr + run_rows][c].img_row == run_rows + 1) : (run_rows += 1) {}
                    slot.images[arena.img_n] = .{
                        .image_id = cell.fg,
                        .layer = 1,
                        .flags = proto.IMG_APPLY_SCROLL | proto.IMG_ROUNDED_CLIP,
                        .dst_x = pad_x_f + @as(f32, @floatFromInt(c)) * cw_f,
                        .dst_y = ry,
                        .dst_w = @as(f32, @floatFromInt(run_cols)) * cw_f,
                        .dst_h = @as(f32, @floatFromInt(run_rows)) * ch_f,
                        .radius_px = 8.0,
                    };
                    arena.img_n += 1;
                }
                var attrs: u32 = 0;
                if (cell.bold) attrs |= proto.ATTR_BOLD;
                if (cell.italic) attrs |= proto.ATTR_ITALIC;
                if (cell.strike) attrs |= proto.ATTR_STRIKETHROUGH;
                if (cell.under) attrs |= (@as(u32, 3) << proto.ATTR_UNDERLINE_SHIFT);
                if (cell.cont) attrs |= proto.ATTR_SPACER;
                // Selection pills already drew a rounded LayerRect for the cursorline row,
                // so clear the flat rectangular cursorline cell background.
                const suppress_bg = cell.clear or (ri.selected and cell.bg == curline_bg);
                if (!suppress_bg) attrs |= proto.ATTR_BG_CUSTOM;
                row_cells[c] = .{
                    .cp = if (cell.cp == draw.img_placeholder) ' ' else cell.cp,
                    .fg_rgba = sgtg2_backend.rgbToRgba(cell.fg, 255),
                    .bg_rgba = if (suppress_bg) 0 else sgtg2_backend.rgbToRgba(cell.bg, 255),
                    .attrs = attrs,
                };
            }
            if (ri.kind == .list_row) {
                colorListRow(row_cells, row, ri.end_col, ri.selected);
            } else if (ri.kind == .list_legend) {
                colorLegendRow(row_cells, row, ri.end_col);
            } else if (ri.kind == .progress_row) {
                // Dim the timestamp prefix (`   MM-dd HH:mm`) while keeping event text bright.
                var ts_end: usize = 0;
                while (ts_end < ri.end_col and row[ts_end].cp == ' ') ts_end += 1;
                const d_end = @min(ts_end + 11, ri.end_col);
                for (ts_end..d_end) |ci| row_cells[ci].fg_rgba = sgtg2_backend.rgbToRgba(col_faint, 255);
            }
        }

        if (changed) @memcpy(prev[gr][0..max_c], row);
    }

    slot.meta.span_count = arena.span_n;
    slot.meta.utf8_len = arena.utf8_n;
    slot.meta.image_count = arena.img_n;
    slot.meta.rect_count = arena.rect_n;
    prev_valid.* = true;
}

fn fillRow(grid: *[draw.rows_max][draw.cols_max]draw.Cell, r: usize, text: []const u8, fg: draw.Rgb, bold: bool, bg: ?draw.Rgb) void {
    var col: usize = 0;
    var it = std.unicode.Utf8View.initUnchecked(text).iterator();
    while (it.nextCodepoint()) |cp| {
        if (col >= draw.cols_max) break;
        grid[r][col] = .{
            .cp = cp,
            .fg = fg,
            .bg = bg orelse draw.face(.bg),
            .bold = bold,
            .clear = bg == null,
        };
        col += 1;
    }
    if (bg) |b| {
        while (col < 80) : (col += 1) grid[r][col] = .{ .cp = ' ', .bg = b, .clear = false };
    }
}

test "4C inbox renderer emits title spans, ask glass card with accent stripe, prose bullets, code frame, and semantic list colours" {
    const t = std.testing;
    const grid = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(grid);
    const prev = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(prev);
    const slot = try std.heap.page_allocator.create(proto.FrameSlot);
    defer std.heap.page_allocator.destroy(slot);
    for (0..16) |r| {
        @memset(grid[r][0..90], .{ .clear = true });
        @memset(prev[r][0..90], .{ .clear = true });
    }
    slot.meta = .{};

    // Thread view rows
    fillRow(grid, 0, "* NEW T581 segel: GPU-missing banner  done · 57m", col_current, true, null);
    fillRow(grid, 1, " * a56 Keep the red banner?", col_accent, true, null);
    fillRow(grid, 2, "   1. Wire CPU blitting", col_text, false, null);
    fillRow(grid, 3, "   2. Keep red banner  (recommended)  <- picked", col_text, false, null);
    fillRow(grid, 4, "  * Details …", col_dim, true, null);
    fillRow(grid, 5, " * Last message from W809", col_accent, true, null);
    fillRow(grid, 6, "   When segel can't get a GPU, it shows a *red* banner.", col_text, false, null);
    fillRow(grid, 7, "   - *Fix:* Banner sits at bottom (~gpu.zig~)", col_text, false, null);
    fillRow(grid, 8, "╭─ zig", col_faint, false, null);
    fillRow(grid, 9, "   const banner = true;", col_ok, false, null);
    fillRow(grid, 10, "╰─", col_faint, false, null);
    // List view rows (could be in pair pane or same pane)
    fillRow(grid, 11, "•● T581 segel: GPU-missing banner         1? 57m", col_text, false, draw.face(.cursorline));
    fillRow(grid, 12, "", col_text, false, null);
    fillRow(grid, 13, " ✓ T577 factd disabled after crashing         1h", col_text, false, null);

    var pv = false;
    translateInboxSlice(slot, grid, prev, &pv, 0, 14, 90, 11, 0, proto.CURSOR_UNDERLINE, false, 15, 34, 25, 27, 0.0, true);

    try t.expect(pv);
    // Rects: ask card + left accent stripe + picked option pill + code frame + title divider + Last message divider + list group divider + list selection pill + title status pill
    try t.expect(slot.meta.rect_count >= 7);
    // Spans: id + title + status pill + ask badge + question + 2 options + rec/picked tag + details + section + prose + labeled bullet (2 spans) + code lang
    try t.expect(slot.meta.span_count >= 12);
    // Title row emits T581 mono_bold and headline prose_bold
    try t.expectEqualStrings("T581", proto.spanText(slot, &slot.meta, &slot.spans[0]).?);
    try t.expectEqual(@as(u8, @intFromEnum(proto.FontFaceId.mono_bold)), slot.spans[0].face_id);
    // List row 11 keeps mono cells with semantic colours: • = accent, ● = warn, cursorline cell bg cleared (rounded LayerRect took over)
    const r11 = 11 * 90;
    try t.expectEqual(sgtg2_backend.rgbToRgba(col_accent, 255), slot.cells[r11 + 0].fg_rgba);
    try t.expectEqual(sgtg2_backend.rgbToRgba(col_warn, 255), slot.cells[r11 + 1].fg_rgba);
    try t.expectEqual(@as(u32, 0), slot.cells[r11 + 0].attrs & proto.ATTR_BG_CUSTOM);
    // Code body row 9 stays monospace cells inside the sunken code card
    try t.expectEqual(@as(u32, 'c'), slot.cells[9 * 90 + 3].cp);
    // Prose row 6 stripped `*red*` -> `red`
    var found_clean_prose = false;
    for (slot.spans[0..slot.meta.span_count]) |*sp| {
        const s = proto.spanText(slot, &slot.meta, sp) orelse continue;
        if (std.mem.indexOf(u8, s, "shows a red banner.") != null) found_clean_prose = true;
    }
    try t.expect(found_clean_prose);
}

test "property: translateInboxSlice respects proto FrameSlot bounds across sizes and mixed rows" {
    const t = std.testing;
    const test_seed = @import("../core/test_seed.zig");
    const seed = test_seed.get(740);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();

    const grid = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(grid);
    const prev = try std.heap.page_allocator.create([draw.rows_max][draw.cols_max]draw.Cell);
    defer std.heap.page_allocator.destroy(prev);
    const slot = try std.heap.page_allocator.create(proto.FrameSlot);
    defer std.heap.page_allocator.destroy(slot);

    const sample_rows = [_][]const u8{
        "* NEW T581 segel: draw terminal text on Pixman fallback  done · 57m",
        "  W809 done, landed 5d9e4943",
        " * a56 Keep the red banner or wire CPU blitting?  [review]",
        "   revision 5d9e4943  evidence 12345678  A approve",
        "   1. Option A  (recommended)  <- picked",
        "   2. Option B",
        "  * Details …",
        " * f12 Check why Mesa fell back  [follow-up · medium]",
        "   Why: Mesa fell back to software  (from W809)  a accept  d defer  x dismiss",
        " * Last message from W809",
        "   - *Fix:* Banner sits at bottom (~src/render/gpu.zig~)",
        "   - Plain bullet item with *bold* and ~code~",
        "╭─ clojure",
        "   (+ 1 2)",
        "╰─",
        " * Progress",
        "   12-18 16:30  finished  W809 done",
        "•● T581 segel: Pixman fallback            1? 1f 57m",
        " ◐ T585 Cmd+O YouTube workspace                 1m",
        " ✓ T577 factd disabled after crashing           1h",
        "  ▸ 67 archived",
        "● you  ◐ working  ✖ stuck  ✓ done  · quiet  • new",
        "",
    };

    const row_cases = [_]u16{ 0, 1, 5, 24, 60 };
    const col_cases = [_]u16{ 0, 1, 10, 40, 120 };
    for (row_cases) |ri| {
        for (col_cases) |ci| {
            @memset(std.mem.sliceAsBytes(grid), 0);
            @memset(std.mem.sliceAsBytes(prev), 0);
            for (0..ri) |row_i| {
                const txt = sample_rows[r.uintLessThan(usize, sample_rows.len)];
                const bg: ?draw.Rgb = if (r.uintLessThan(u8, 6) == 0) draw.face(.cursorline) else null;
                fillRow(grid, row_i, txt, col_text, r.boolean(), bg);
            }
            var pv = r.boolean();
            slot.meta = .{};
            translateInboxSlice(slot, grid, prev, &pv, 0, ri, ci, if (ri > 0) r.uintLessThan(u16, ri) else 0, 0, proto.CURSOR_UNDERLINE, r.boolean(), 15, 34, 25, 27, 0.0, r.boolean());
            try t.expect(pv);
            try t.expect(slot.meta.rows <= proto.MAX_ROWS);
            try t.expect(slot.meta.cols <= draw.cols_max);
            try t.expect(slot.meta.cell_count <= proto.MAX_CELLS);
            try t.expectEqual(@as(u32, slot.meta.rows) * @as(u32, slot.meta.cols), slot.meta.cell_count);
            try t.expect(slot.meta.span_count <= proto.MAX_SPANS);
            try t.expect(slot.meta.utf8_len <= proto.MAX_UTF8_BYTES);
            try t.expect(slot.meta.rect_count <= proto.MAX_RECTS);
            try t.expect(slot.meta.image_count <= proto.MAX_IMAGES);
            for (slot.spans[0..slot.meta.span_count]) |*sp| {
                try t.expect(proto.spanText(slot, &slot.meta, sp) != null);
            }
        }
    }
}
