//! Org: one line parsed into its parts with no copy (every part is a
//! slice of the line, or of a constant after an edit), printed back from
//! them, and the edits Tern makes (level, TODO keyword, checkbox, tags,
//! indent, table alignment) as changes to one part. print(parse(s)) is s
//! byte for byte, so an edit keeps every byte it does not mean to change;
//! the property tests below check it on random lines and on your
//! own files (TERN_ORG_FILES). Also the colours (lex.zig calls colour)
//! and the line ranges a fold hides.
const std = @import("std");
const test_seed = @import("../core/test_seed.zig");
const sys = @import("sys");
const lex = @import("lex.zig");
const ed_mod = @import("../editor.zig");
const Lang = ed_mod.Lang;
const Buffer = @import("../core/buffer.zig").Buffer;
const text = @import("../core/text.zig");

pub const Kind = enum { blank, heading, item, table, rule, keyword, block_begin, block_end, drawer_begin, drawer_end, property, planning, comment, fixed, hrule, paragraph };

/// A line's parts, in print order: the stars (a heading's level) or the
/// leading whitespace, then mark .. trail. Which parts a kind uses:
///   heading  level sep1 todo sep2 prio sep3 body gap tags trail
///   item     lead mark(bullet) sep1 todo(checkbox) sep2 body
///   others   lead body
pub const Line = struct {
    kind: Kind = .paragraph,
    level: u32 = 0,
    lead: []const u8 = "",
    mark: []const u8 = "",
    sep1: []const u8 = "",
    todo: []const u8 = "",
    sep2: []const u8 = "",
    prio: []const u8 = "",
    sep3: []const u8 = "",
    body: []const u8 = "",
    gap: []const u8 = "",
    tags: []const u8 = "",
    trail: []const u8 = "",
};

/// Doom's org-todo-keywords: three sequences, open before done.
pub const sequences = [_][]const []const u8{
    &.{ "TODO", "PROJ", "LOOP", "STRT", "WAIT", "HOLD", "IDEA", "DONE", "KILL" },
    &.{ "[ ]", "[-]", "[?]", "[X]" },
    &.{ "OKAY", "YES", "NO" },
};
const done_words = [_][]const u8{ "DONE", "KILL", "[X]", "OKAY", "YES", "NO" };

pub fn isDone(kw: []const u8) bool {
    for (done_words) |d| if (std.mem.eql(u8, d, kw)) return true;
    return false;
}

fn keywordAt(s: []const u8) ?[]const u8 {
    for (sequences) |seq| for (seq) |k| {
        if (std.mem.startsWith(u8, s, k) and (s.len == k.len or isWs(s[k.len]))) return s[0..k.len];
    };
    return null;
}

fn isWs(c: u8) bool {
    return c == ' ' or c == '\t';
}

fn wsRun(s: []const u8, i: usize) usize {
    var j = i;
    while (j < s.len and isWs(s[j])) j += 1;
    return j;
}

fn isTagChar(c: u8) bool {
    return std.ascii.isAlphanumeric(c) or c == '_' or c == '@' or c == '#' or c == '%' or c == ':' or c >= 0x80;
}

/// The heading's level, or 0: stars at column 0 then a space. Org reads
/// these as headings anywhere, even inside a block, so the outline needs
/// no state.
pub fn headingLevel(s: []const u8) u32 {
    var n: usize = 0;
    while (n < s.len and s[n] == '*') n += 1;
    if (n > 0 and n < s.len and s[n] == ' ') return @intCast(n);
    return 0;
}

pub fn parse(s: []const u8) Line {
    const lv = headingLevel(s);
    if (lv > 0) return parseHeading(s, lv);
    const li = wsRun(s, 0);
    const lead = s[0..li];
    const r = s[li..];
    if (r.len == 0) return .{ .kind = .blank, .lead = lead };
    var l: Line = .{ .lead = lead, .body = r };
    if (r[0] == '|') {
        l.kind = if (r.len > 1 and r[1] == '-') .rule else .table;
        return l;
    }
    if (std.mem.startsWith(u8, r, "#+")) {
        l.kind = if (std.ascii.startsWithIgnoreCase(r, "#+begin_")) .block_begin else if (std.ascii.startsWithIgnoreCase(r, "#+end_")) .block_end else .keyword;
        return l;
    }
    if (r[0] == '#' and (r.len == 1 or isWs(r[1]))) {
        l.kind = .comment;
        return l;
    }
    if (r[0] == ':' and (r.len == 1 or isWs(r[1]))) {
        l.kind = .fixed;
        return l;
    }
    if (r[0] == ':') if (drawerKind(r)) |k| {
        l.kind = k;
        return l;
    };
    if (std.mem.startsWith(u8, r, "SCHEDULED:") or std.mem.startsWith(u8, r, "DEADLINE:") or std.mem.startsWith(u8, r, "CLOSED:")) {
        l.kind = .planning;
        return l;
    }
    if (isHrule(r)) {
        l.kind = .hrule;
        return l;
    }
    if (bulletLen(r, li > 0)) |n| return parseItem(s, li, n);
    return l;
}

fn isHrule(r: []const u8) bool {
    var n: usize = 0;
    while (n < r.len and r[n] == '-') n += 1;
    return n >= 5 and wsRun(r, n) == r.len;
}

/// :NAME: alone opens a drawer (:END: closes one); :NAME: value is a property.
fn drawerKind(r: []const u8) ?Kind {
    var i: usize = 1;
    while (i < r.len and (std.ascii.isAlphanumeric(r[i]) or r[i] == '_' or r[i] == '-' or r[i] == '+')) i += 1;
    if (i == 1 or i >= r.len or r[i] != ':') return null;
    const name = r[1..i];
    i += 1;
    if (wsRun(r, i) == r.len) return if (std.ascii.eqlIgnoreCase(name, "END")) .drawer_end else .drawer_begin;
    if (isWs(r[i])) return .property;
    return null;
}

fn bulletLen(r: []const u8, indented: bool) ?usize {
    const c = r[0];
    var n: usize = 0;
    if (c == '-' or c == '+' or (c == '*' and indented)) {
        n = 1;
    } else if (std.ascii.isDigit(c)) {
        while (n < r.len and n < 10 and std.ascii.isDigit(r[n])) n += 1;
        if (n >= r.len or (r[n] != '.' and r[n] != ')')) return null;
        n += 1;
    } else return null;
    if (n == r.len or isWs(r[n])) return n;
    return null;
}

fn parseItem(s: []const u8, li: usize, n: usize) Line {
    var l: Line = .{ .kind = .item, .lead = s[0..li], .mark = s[li .. li + n] };
    var i = li + n;
    const a = wsRun(s, i);
    l.sep1 = s[i..a];
    i = a;
    if (a > li + n) for ([_][]const u8{ "[ ]", "[X]", "[x]", "[-]" }) |cb| {
        if (std.mem.startsWith(u8, s[i..], cb) and (i + 3 == s.len or isWs(s[i + 3]))) {
            l.todo = s[i .. i + 3];
            i += 3;
            const b = wsRun(s, i);
            l.sep2 = s[i..b];
            i = b;
            break;
        }
    };
    l.body = s[i..];
    return l;
}

fn parseHeading(s: []const u8, lv: u32) Line {
    var l: Line = .{ .kind = .heading, .level = lv };
    const r = s[lv..];
    // Trailing whitespace, then tags at the end after whitespace.
    var e = r.len;
    while (e > 0 and isWs(r[e - 1])) e -= 1;
    l.trail = r[e..];
    var core = r[0..e];
    if (core.len >= 3 and core[core.len - 1] == ':') {
        var k = core.len;
        while (k > 0 and isTagChar(core[k - 1])) k -= 1;
        // The tags start at a colon, after whitespace, with no empty tag.
        while (k < core.len and core[k] != ':') k += 1;
        const tg = core[k..];
        if (k > 0 and isWs(core[k - 1]) and tg.len >= 3 and std.mem.indexOf(u8, tg, "::") == null) {
            var g = k;
            while (g > 0 and isWs(core[g - 1])) g -= 1;
            l.tags = tg;
            l.gap = core[g..k];
            core = core[0..g];
        }
    }
    var i = wsRun(core, 0);
    l.sep1 = core[0..i];
    if (keywordAt(core[i..])) |kw| {
        l.todo = kw;
        i += kw.len;
        const a = wsRun(core, i);
        l.sep2 = core[i..a];
        i = a;
    }
    if (core.len >= i + 4 and core[i] == '[' and core[i + 1] == '#' and core[i + 3] == ']' and (core.len == i + 4 or isWs(core[i + 4]))) {
        l.prio = core[i .. i + 4];
        i += 4;
        const a = wsRun(core, i);
        l.sep3 = core[i..a];
        i = a;
    }
    l.body = core[i..];
    return l;
}

const stars: [256]u8 = @splat('*');

pub fn print(l: Line, w: anytype) !void {
    if (l.kind == .heading) {
        var n: usize = l.level;
        while (n > 0) {
            const k = @min(n, stars.len);
            try w.writeAll(stars[0..k]);
            n -= k;
        }
    } else try w.writeAll(l.lead);
    for ([_][]const u8{ l.mark, l.sep1, l.todo, l.sep2, l.prio, l.sep3, l.body, l.gap, l.tags, l.trail }) |p| try w.writeAll(p);
}

pub fn printAlloc(a: std.mem.Allocator, l: Line) ![]u8 {
    var out: std.Io.Writer.Allocating = .init(a);
    try print(l, &out.writer);
    return out.toOwnedSlice();
}

/// Two parses mean the same line: every part equal, byte for byte.
pub fn eql(a: Line, b: Line) bool {
    if (a.kind != b.kind or a.level != b.level) return false;
    inline for (.{ "lead", "mark", "sep1", "todo", "sep2", "prio", "sep3", "body", "gap", "tags", "trail" }) |f| {
        if (!std.mem.eql(u8, @field(a, f), @field(b, f))) return false;
    }
    return true;
}

// Edits: each changes one part and keeps the rest.

pub fn setLevel(l: Line, n: u32) Line {
    var r = l;
    if (l.kind == .heading) r.level = @max(n, 1);
    return r;
}

/// A heading's TODO keyword, or an item's checkbox; "" removes it.
pub fn setTodo(l: Line, kw: []const u8) Line {
    var r = l;
    if (l.kind != .heading and l.kind != .item) return r;
    if (kw.len == 0) {
        r.todo = "";
        if (l.todo.len > 0) r.sep2 = "";
        return r;
    }
    if (l.kind == .heading and l.sep1.len == 0) r.sep1 = " ";
    if (l.kind == .item and l.sep1.len == 0) r.sep1 = " ";
    r.todo = kw;
    const after = l.prio.len > 0 or l.body.len > 0 or (l.kind == .heading and l.tags.len > 0 and l.gap.len == 0);
    if (r.sep2.len == 0 and after) r.sep2 = " ";
    return r;
}

/// The keyword after (or before) kw in its sequence; none after the
/// last, and the first of Doom's sequence after none, as org-shiftright.
pub fn nextTodo(kw: []const u8, back: bool) []const u8 {
    for (sequences) |seq| for (seq, 0..) |k, i| {
        if (!std.mem.eql(u8, k, kw)) continue;
        if (back) return if (i == 0) "" else seq[i - 1];
        return if (i + 1 == seq.len) "" else seq[i + 1];
    };
    return if (back) sequences[0][sequences[0].len - 1] else sequences[0][0];
}

pub fn setTags(l: Line, tags: []const u8) Line {
    var r = l;
    if (l.kind != .heading) return r;
    r.tags = tags;
    if (tags.len == 0) {
        r.gap = "";
    } else if (l.gap.len == 0) r.gap = " ";
    return r;
}

/// The line with its leading whitespace replaced (an item's indent).
pub fn setLead(l: Line, lead: []const u8) Line {
    var r = l;
    if (l.kind != .heading) r.lead = lead;
    return r;
}

// Tables.

/// A cell's width as org-table-align counts it: a link shows only its
/// description (or its target), org-link-descriptive's view.
pub fn cellWidth(s: []const u8) usize {
    var w: usize = 0;
    var i: usize = 0;
    while (i < s.len) {
        if (std.mem.startsWith(u8, s[i..], "[[")) if (std.mem.indexOfPos(u8, s, i + 2, "]]")) |e| {
            const inner = s[i + 2 .. e];
            const shown = if (std.mem.indexOf(u8, inner, "][")) |m| inner[m + 2 ..] else inner;
            w += textWidth(shown);
            i = e + 2;
            continue;
        };
        const d = text.decodeAt(s, i);
        w += text.width(d.cp);
        i += d.len;
    }
    return w;
}

fn textWidth(s: []const u8) usize {
    var w: usize = 0;
    var i: usize = 0;
    while (i < s.len) {
        const d = text.decodeAt(s, i);
        w += text.width(d.cp);
        i += d.len;
    }
    return w;
}

/// org-table-number-regexp, roughly: a number, a date or a percentage.
fn isNumber(s: []const u8) bool {
    if (s.len == 0) return false;
    var i: usize = 0;
    if (s[0] == '<' or s[0] == '>') i = 1;
    var digit = false;
    while (i < s.len and std.mem.indexOfScalar(u8, "-+^.0123456789", s[i]) != null) : (i += 1) {
        if (std.ascii.isDigit(s[i])) digit = true;
    }
    if (!digit) return false;
    while (i < s.len and std.mem.indexOfScalar(u8, "-+^.0123456789eEdDx()%:", s[i]) != null) i += 1;
    return i == s.len;
}

/// The cells of a table row ("| a | b |"), trimmed; "" for a rule.
pub fn cells(row: []const u8, out: *std.ArrayList([]const u8), a: std.mem.Allocator) !void {
    out.clearRetainingCapacity();
    const t = std.mem.trim(u8, row, " \t");
    if (t.len == 0 or t[0] != '|') return;
    var rest = t[1..];
    while (rest.len > 0) {
        const e = std.mem.indexOfScalar(u8, rest, '|') orelse {
            const c = std.mem.trim(u8, rest, " \t");
            if (c.len > 0) try out.append(a, c);
            break;
        };
        try out.append(a, std.mem.trim(u8, rest[0..e], " \t"));
        rest = rest[e + 1 ..];
    }
}

/// org-table-align over a table's rows: every column as wide as its
/// widest cell, numbers on the right when most of a column is numbers,
/// rules redrawn to fit. Each row keeps the first row's indent. Rows that
/// are already aligned come back unchanged.
pub fn alignTable(a: std.mem.Allocator, rows: []const []const u8) ![][]u8 {
    var widths: std.ArrayList(usize) = .empty;
    defer widths.deinit(a);
    var nums: std.ArrayList(usize) = .empty;
    defer nums.deinit(a);
    var filled: std.ArrayList(usize) = .empty;
    defer filled.deinit(a);
    var cs: std.ArrayList([]const u8) = .empty;
    defer cs.deinit(a);
    const lead = if (rows.len > 0) rows[0][0..wsRun(rows[0], 0)] else "";
    for (rows) |r| {
        if (isRule(r)) continue;
        try cells(r, &cs, a);
        for (cs.items, 0..) |c, i| {
            if (i >= widths.items.len) {
                try widths.append(a, 0);
                try nums.append(a, 0);
                try filled.append(a, 0);
            }
            widths.items[i] = @max(widths.items[i], cellWidth(c));
            if (c.len > 0) {
                filled.items[i] += 1;
                if (isNumber(c)) nums.items[i] += 1;
            }
        }
    }
    // A table with no cells at all is one empty column.
    if (widths.items.len == 0) {
        try widths.append(a, 0);
        try nums.append(a, 0);
        try filled.append(a, 0);
    }
    const out = try a.alloc([]u8, rows.len);
    for (rows, 0..) |r, ri| {
        var o: std.ArrayList(u8) = .empty;
        try o.appendSlice(a, lead);
        if (isRule(r)) {
            try o.append(a, '|');
            for (widths.items, 0..) |w, i| {
                if (i > 0) try o.append(a, '+');
                try o.appendNTimes(a, '-', w + 2);
            }
            try o.append(a, '|');
        } else {
            try cells(r, &cs, a);
            try o.append(a, '|');
            for (widths.items, 0..) |w, i| {
                const c = if (i < cs.items.len) cs.items[i] else "";
                const pad = w - cellWidth(c);
                const right = nums.items[i] * 2 > filled.items[i] and isNumber(c);
                try o.append(a, ' ');
                if (right) try o.appendNTimes(a, ' ', pad);
                try o.appendSlice(a, c);
                if (!right) try o.appendNTimes(a, ' ', pad);
                try o.appendSlice(a, " |");
            }
        }
        out[ri] = try o.toOwnedSlice(a);
    }
    return out;
}

fn isRule(r: []const u8) bool {
    const t = std.mem.trimStart(u8, r, " \t");
    return t.len > 1 and t[0] == '|' and t[1] == '-';
}

// Colours (lex.zig's org). The state is 0 outside a block, else
// block_base + 8 * the block's language + that language's own lexer state.

pub const block_base: lex.State = 8;
const lang_count = @typeInfo(Lang).@"enum".field_names.len;
/// A comment block: shown as a comment, not lexed.
const comment_slot = lang_count;

fn blockState(slot: usize, inner: lex.State) lex.State {
    return @intCast(block_base + slot * 8 + @min(inner, 7));
}

pub fn srcLang(name: []const u8) Lang {
    const map = .{
        .{ "clojure", Lang.clojure }, .{ "clj", Lang.clojure },      .{ "clojurescript", Lang.clojure }, .{ "cljs", Lang.clojure },      .{ "edn", Lang.clojure },
        .{ "bb", Lang.clojure },      .{ "emacs-lisp", Lang.elisp }, .{ "elisp", Lang.elisp },           .{ "scheme", Lang.scheme },     .{ "guile", Lang.scheme },
        .{ "sh", Lang.sh },           .{ "bash", Lang.sh },          .{ "shell", Lang.sh },              .{ "fish", Lang.sh },           .{ "zsh", Lang.sh },
        .{ "python", Lang.python },   .{ "py", Lang.python },        .{ "go", Lang.go },                 .{ "js", Lang.js },             .{ "javascript", Lang.js },
        .{ "ts", Lang.js },           .{ "typescript", Lang.js },    .{ "zig", Lang.zig },               .{ "c", Lang.c },               .{ "cpp", Lang.c },
        .{ "nix", Lang.nix },         .{ "json", Lang.json },        .{ "quint", Lang.quint },           .{ "html", Lang.html },         .{ "css", Lang.css },
        .{ "toml", Lang.toml },       .{ "yaml", Lang.yaml },        .{ "yml", Lang.yaml },              .{ "markdown", Lang.markdown }, .{ "md", Lang.markdown },
        .{ "rust", Lang.rust },       .{ "rs", Lang.rust },
    };
    inline for (map) |m| if (std.ascii.eqlIgnoreCase(name, m[0])) return m[1];
    return .text;
}

/// A block's name and parameters: "src", "clojure :results" for #+begin_src clojure.
pub fn blockName(body: []const u8) struct { name: []const u8, params: []const u8 } {
    const r = body[@min(body.len, "#+begin_".len)..];
    const e = std.mem.indexOfAny(u8, r, " \t") orelse r.len;
    return .{ .name = r[0..e], .params = std.mem.trim(u8, r[e..], " \t") };
}

/// The state inside the block that line l opens.
fn openBlock(l: Line) lex.State {
    const bn = blockName(l.body);
    if (std.ascii.eqlIgnoreCase(bn.name, "quote") or std.ascii.eqlIgnoreCase(bn.name, "verse") or std.ascii.eqlIgnoreCase(bn.name, "center")) return 0;
    if (std.ascii.eqlIgnoreCase(bn.name, "comment")) return blockState(comment_slot, 0);
    if (std.ascii.eqlIgnoreCase(bn.name, "src")) {
        const e = std.mem.indexOfAny(u8, bn.params, " \t") orelse bn.params.len;
        const lang = srcLang(bn.params[0..e]);
        return blockState(@backingInt(if (lang == .org) Lang.text else lang), 0);
    }
    return blockState(@backingInt(Lang.text), 0);
}

fn levelClass(lv: u32) lex.Class {
    return switch ((lv - 1) % 4) {
        0 => .heading,
        1 => .h2,
        2 => .h3,
        else => .h4,
    };
}

/// Tern's varv transcripts (tern.varv.view) frame each tool call and its
/// result between lines of their own at column 0 rather than #+begin_ and
/// #+end_ lines: "╭─ clojure" opens one (its word names the language; any
/// other word, as result, is plain code) and "╰─" closes it. The lines
/// inside are indented, so only a frame line closes one: an indented
/// #+end_src a result quotes is text.
pub const frame_open = "╭─ ";
pub const frame_close = "╰─";
const frame_clojure = comment_slot + 1;
const frame_code = comment_slot + 2;

fn frameSlot(st: lex.State) ?usize {
    if (st < block_base) return null;
    const slot = (st - block_base) / 8;
    return if (slot == frame_clojure or slot == frame_code) slot else null;
}

/// A frame line's colours and the state after it, or null when s is not
/// one where state st could hold it.
fn frame(s: []const u8, st: lex.State, cls: []lex.Class) ?lex.State {
    const in = frameSlot(st);
    if (st >= block_base and in == null) return null;
    if (std.mem.startsWith(u8, s, frame_open)) {
        @memset(cls[0..s.len], .meta);
        const r = std.mem.trim(u8, s[frame_open.len..], " \t");
        const word = r[0 .. std.mem.indexOfAny(u8, r, " \t") orelse r.len];
        return blockState(if (srcLang(word) == .clojure) frame_clojure else frame_code, 0);
    }
    const slot = in orelse return null;
    if (std.mem.startsWith(u8, s, frame_close)) {
        @memset(cls[0..s.len], .meta);
        return 0;
    }
    if (slot == frame_code) {
        @memset(cls[0..s.len], .code);
        return st;
    }
    return blockState(slot, lex.line(.clojure, s, (st - block_base) % 8, cls));
}

pub fn colour(s: []const u8, st: lex.State, cls: []lex.Class) lex.State {
    if (frame(s, st, cls)) |next| return next;
    const l = parse(s);
    if (st >= block_base and l.kind != .heading) {
        if (l.kind == .block_end) {
            @memset(cls[0..s.len], .meta);
            return 0;
        }
        const slot = (st - block_base) / 8;
        const inner: lex.State = (st - block_base) % 8;
        if (slot == comment_slot) {
            @memset(cls[0..s.len], .comment);
            return st;
        }
        const lang: Lang = @fromBackingInt(@intCast(slot));
        if (lang == .text) {
            @memset(cls[0..s.len], .code);
            return st;
        }
        return blockState(slot, lex.line(lang, s, inner, cls));
    }
    switch (l.kind) {
        .heading => {
            const c = levelClass(l.level);
            @memset(cls[0..s.len], c);
            // org-hide-leading-stars, as Doom sets it.
            if (l.level > 1) @memset(cls[0 .. l.level - 1], .hide);
            var i: usize = l.level + l.sep1.len;
            if (l.todo.len > 0) @memset(cls[i .. i + l.todo.len], if (isDone(l.todo)) .done else .todo);
            i += l.todo.len + l.sep2.len;
            if (l.prio.len > 0) @memset(cls[i .. i + l.prio.len], .constant);
            i += l.prio.len + l.sep3.len;
            if (l.todo.len > 0 and isDone(l.todo)) @memset(cls[i .. i + l.body.len], .done) else inline_(s, i, i + l.body.len, cls);
            i += l.body.len + l.gap.len;
            if (l.tags.len > 0) @memset(cls[i .. i + l.tags.len], .tag);
            return 0;
        },
        .keyword => {
            const colon = std.mem.indexOfScalar(u8, s, ':') orelse s.len;
            @memset(cls[0..@min(colon + 1, s.len)], .meta);
            const key = s[l.lead.len + 2 .. colon];
            if (std.ascii.eqlIgnoreCase(key, "TITLE")) @memset(cls[@min(colon + 1, s.len)..s.len], .heading) else inline_(s, @min(colon + 1, s.len), s.len, cls);
            return st;
        },
        .block_begin => {
            @memset(cls[0..s.len], .meta);
            return openBlock(l);
        },
        .block_end, .drawer_begin, .drawer_end, .hrule => @memset(cls[0..s.len], .meta),
        .property => {
            const e = std.mem.indexOfScalarPos(u8, s, l.lead.len + 1, ':') orelse s.len;
            @memset(cls[0..@min(e + 1, s.len)], .meta);
            inline_(s, @min(e + 1, s.len), s.len, cls);
        },
        .planning => {
            @memset(cls[0..s.len], .meta);
            inline_(s, 0, s.len, cls);
        },
        .comment => @memset(cls[0..s.len], .comment),
        .fixed => @memset(cls[0..s.len], .code),
        .table, .rule => {
            @memset(cls[0..s.len], .table);
            if (l.kind == .table) inline_(s, 0, s.len, cls);
        },
        .item => {
            const m = l.lead.len;
            @memset(cls[m .. m + l.mark.len], .punct);
            const c = m + l.mark.len + l.sep1.len;
            if (l.todo.len > 0) @memset(cls[c .. c + l.todo.len], if (l.todo[1] == ' ' or l.todo[1] == '-') .todo else .done);
            const b = c + l.todo.len + l.sep2.len;
            inline_(s, b, s.len, cls);
        },
        .blank => {},
        .paragraph => {
            if (!colourVarvList(s, cls)) inline_(s, 0, s.len, cls);
        },
    }
    return if (st >= block_base) 0 else st;
}

fn glyphPrefix(s: []const u8) ?struct { len: usize, class: lex.Class, quiet: bool } {
    if (std.mem.startsWith(u8, s, "●")) return .{ .len = "●".len, .class = .date, .quiet = false };
    if (std.mem.startsWith(u8, s, "◐")) return .{ .len = "◐".len, .class = .heading, .quiet = false };
    if (std.mem.startsWith(u8, s, "✖")) return .{ .len = "✖".len, .class = .orgcode, .quiet = false };
    if (std.mem.startsWith(u8, s, "✓")) return .{ .len = "✓".len, .class = .done, .quiet = false };
    if (std.mem.startsWith(u8, s, "▪")) return .{ .len = "▪".len, .class = .meta, .quiet = true };
    if (std.mem.startsWith(u8, s, "·")) return .{ .len = "·".len, .class = .meta, .quiet = true };
    return null;
}

/// Semantic colouring for varv's `*varv threads*` rows and legend on VT/PTY
/// fallback, where no doc (ui/doc.zig) is laid out (its Mocha roles).
fn colourVarvList(s: []const u8, cls: []lex.Class) bool {
    const tr = std.mem.trimStart(u8, s, " ");
    if ((std.mem.startsWith(u8, tr, "▸ ") or std.mem.startsWith(u8, tr, "▾ ")) and std.mem.indexOf(u8, tr, " archived") != null) {
        @memset(cls[0..s.len], .meta);
        return true;
    }
    if (std.mem.startsWith(u8, tr, "● you") and std.mem.indexOf(u8, tr, "working") != null) {
        @memset(cls[0..s.len], .meta);
        var i: usize = 0;
        while (i < s.len) {
            if (glyphPrefix(s[i..])) |g| {
                @memset(cls[i .. i + g.len], g.class);
                i += g.len;
            } else if (std.mem.startsWith(u8, s[i..], "•")) {
                @memset(cls[i .. i + "•".len], .h2);
                i += "•".len;
            } else i += 1;
        }
        return true;
    }
    var i: usize = 0;
    var unseen = false;
    if (std.mem.startsWith(u8, s, "•")) {
        unseen = true;
        i = "•".len;
    } else if (s.len > 0 and s[0] == ' ') {
        i = 1;
    } else return false;
    const g = glyphPrefix(s[i..]) orelse return false;
    const after_g = i + g.len;
    if (after_g + 2 >= s.len or s[after_g] != ' ' or s[after_g + 1] != 'T' or !std.ascii.isDigit(s[after_g + 2])) return false;

    @memset(cls[0..s.len], if (g.quiet) .meta else if (unseen) .strong else .text);
    if (unseen) @memset(cls[0.."•".len], .h2);
    @memset(cls[i..after_g], g.class);
    var id_end = after_g + 2;
    while (id_end < s.len and std.ascii.isDigit(s[id_end])) id_end += 1;
    @memset(cls[after_g + 1 .. id_end], .meta);
    if (std.mem.lastIndexOf(u8, s[id_end..], "  ")) |gap| {
        const meta_start = id_end + gap + 2;
        @memset(cls[meta_start..s.len], .meta);
        var m = meta_start;
        while (m < s.len) : (m += 1) {
            if ((s[m] == '?' or s[m] == 'f') and m > meta_start and std.ascii.isDigit(s[m - 1])) {
                var a = m - 1;
                while (a > meta_start and std.ascii.isDigit(s[a - 1])) a -= 1;
                @memset(cls[a .. m + 1], if (s[m] == '?') .todo else .h2);
            }
        }
    }
    return true;
}

const pre_chars = " \t-('\"{";
const post_chars = " \t-.,;:!?')}[\"\\";

fn emphasisClass(c: u8) ?lex.Class {
    return switch (c) {
        '*' => .strong,
        '/' => .emph,
        '_' => .under,
        '+' => .strike,
        '=' => .verbatim,
        '~' => .orgcode,
        else => null,
    };
}

/// Links, timestamps, emphasis, cookies and bare paths and URLs within s[a..z].
fn inline_(s: []const u8, a: usize, z: usize, cls: []lex.Class) void {
    var i = a;
    while (i < z) {
        const word_start = i == 0 or std.mem.indexOfScalar(u8, pre_chars, s[i - 1]) != null;
        const c = s[i];
        if (c == '[' and i + 1 < z and s[i + 1] == '[') {
            if (std.mem.indexOfPos(u8, s[0..z], i + 2, "]]")) |e| {
                @memset(cls[i .. e + 2], .link);
                i = e + 2;
                continue;
            }
        }
        if ((c == '<' or c == '[') and i + 11 <= z and isDate(s[i + 1 .. i + 11])) {
            const close: u8 = if (c == '<') '>' else ']';
            if (std.mem.indexOfScalarPos(u8, s[0..z], i + 11, close)) |e| {
                @memset(cls[i .. e + 1], .date);
                i = e + 1;
                continue;
            }
        }
        if (c == '[') if (std.mem.indexOfScalarPos(u8, s[0..z], i + 1, ']')) |e| {
            @memset(cls[i .. e + 1], .constant);
            i = e + 1;
            continue;
        };
        if (word_start) if (emphasisClass(c)) |ec| {
            if (emphasisEnd(s[0..z], i)) |e| {
                @memset(cls[i .. e + 1], ec);
                i = e + 1;
                continue;
            }
        };
        if (word_start and (c == '/' or std.mem.startsWith(u8, s[i..z], "http://") or std.mem.startsWith(u8, s[i..z], "https://") or std.mem.startsWith(u8, s[i..z], "~/") or std.mem.startsWith(u8, s[i..z], "file:") or std.mem.startsWith(u8, s[i..z], "mailto:"))) {
            const e = std.mem.indexOfAnyPos(u8, s[0..z], i, " \t") orelse z;
            if (e > i + 1) {
                @memset(cls[i..e], .link);
                i = e;
                continue;
            }
        }
        i += 1;
    }
}

/// The closing marker of emphasis opened at i: contents that neither
/// start nor end with whitespace, then a marker followed by a post char.
fn emphasisEnd(s: []const u8, i: usize) ?usize {
    const m = s[i];
    if (i + 1 >= s.len or isWs(s[i + 1])) return null;
    var j = i + 2;
    while (j < s.len) : (j += 1) {
        if (s[j] != m) continue;
        if (isWs(s[j - 1])) continue;
        if (j + 1 < s.len and std.mem.indexOfScalar(u8, post_chars, s[j + 1]) == null) continue;
        return j;
    }
    return null;
}

fn isDate(s: []const u8) bool {
    return s.len == 10 and std.ascii.isDigit(s[0]) and std.ascii.isDigit(s[3]) and s[4] == '-' and s[7] == '-' and std.ascii.isDigit(s[9]);
}

/// Marks (bit 4 of mask) the bytes a link hides when only its
/// description shows: [[target][ and ]], or [[ and ]] around a bare target.
pub fn concealLinks(s: []const u8, mask: []u8) void {
    var i: usize = 0;
    while (std.mem.indexOfPos(u8, s, i, "[[")) |a| {
        const e = std.mem.indexOfPos(u8, s, a + 2, "]]") orelse return;
        const inner = s[a + 2 .. e];
        const hide_to = if (std.mem.indexOf(u8, inner, "][")) |m| a + 2 + m + 2 else a + 2;
        for (mask[a..hide_to]) |*x| x.* |= 4;
        for (mask[e .. e + 2]) |*x| x.* |= 4;
        i = e + 2;
    }
}

test "org conceals link markup" {
    const s = "a [[https://x.org][desc]] b [[t]]";
    var mask: [s.len]u8 = @splat(0);
    concealLinks(s, &mask);
    var shown: std.ArrayList(u8) = .empty;
    defer shown.deinit(testing.allocator);
    for (s, mask) |c, m| if (m & 4 == 0) try shown.append(testing.allocator, c);
    try testing.expectEqualStrings("a desc b t", shown.items);
}

// Folds: the lines a fold at a line hides.

pub const FoldKind = enum(u8) { subtree = 0, body = 1, block = 2 };

pub const Range = @import("../core/fold.zig").Range;

const peek_bytes = 512;

fn peek(b: *const Buffer, l: u64, buf: *[peek_bytes]u8) []const u8 {
    const n = @min(text.lineLen(b, l), peek_bytes);
    return b.read(text.start(b, l), buf[0..n]);
}

/// org-cycle-separator-lines = 2: a fold leaves two or more blank lines
/// before the next heading showing, and hides one.
fn trimBlanks(b: *const Buffer, a: u64, z: u64) u64 {
    var buf: [peek_bytes]u8 = undefined;
    var e = z;
    var n: u64 = 0;
    while (e >= a and std.mem.trim(u8, peek(b, e, &buf), " \t").len == 0) : (n += 1) {
        if (e == 0) break;
        e -= 1;
    }
    return if (n >= 2) z - n else z;
}

/// The lines hidden by a fold of kind at line l, or null when l is not a
/// heading (subtree, body), a block's or a drawer's first line (block).
pub fn foldRange(b: *const Buffer, l: u64, kind: FoldKind) ?Range {
    var buf: [peek_bytes]u8 = undefined;
    const last = text.lastLine(b);
    if (l >= last) return null;
    const s = peek(b, l, &buf);
    switch (kind) {
        .subtree, .body => {
            const lv = headingLevel(s);
            if (lv == 0) return null;
            var k = l + 1;
            while (k <= last) : (k += 1) {
                const h = headingLevel(peek(b, k, &buf));
                if (h > 0 and (kind == .body or h <= lv)) break;
            }
            if (k == l + 1) return null;
            const z = trimBlanks(b, l + 1, k - 1);
            return if (z >= l + 1) .{ .a = l + 1, .z = z } else null;
        },
        .block => {
            const p = parse(s);
            if (p.kind != .block_begin and p.kind != .drawer_begin) return null;
            var k = l + 1;
            while (k <= last) : (k += 1) {
                const q = parse(peek(b, k, &buf));
                if (q.kind == .heading) return null;
                if ((p.kind == .block_begin and q.kind == .block_end) or (p.kind == .drawer_begin and q.kind == .drawer_end)) return .{ .a = l + 1, .z = k };
            }
            return null;
        },
    }
}

/// The headings of a buffer: (line, level) pairs, in order.
pub fn headings(b: *const Buffer, out: *std.ArrayList([2]u64), a: std.mem.Allocator) !void {
    out.clearRetainingCapacity();
    var buf: [peek_bytes]u8 = undefined;
    const n = text.lines(b);
    var l: u64 = 0;
    while (l < n) : (l += 1) {
        const lv = headingLevel(peek(b, l, &buf));
        if (lv > 0) try out.append(a, .{ l, lv });
    }
}

// Tests.

const testing = std.testing;

fn roundTrip(s: []const u8) !void {
    const p = parse(s);
    const out = try printAlloc(testing.allocator, p);
    defer testing.allocator.free(out);
    try testing.expectEqualStrings(s, out);
    try testing.expect(eql(p, parse(out)));
}

test "org parse and print" {
    const h = parse("** TODO [#A] Write it :work:urgent:");
    try testing.expectEqual(Kind.heading, h.kind);
    try testing.expectEqual(@as(u32, 2), h.level);
    try testing.expectEqualStrings("TODO", h.todo);
    try testing.expectEqualStrings("[#A]", h.prio);
    try testing.expectEqualStrings("Write it", h.body);
    try testing.expectEqualStrings(":work:urgent:", h.tags);
    const i = parse("  - [X] milk");
    try testing.expectEqual(Kind.item, i.kind);
    try testing.expectEqualStrings("[X]", i.todo);
    try testing.expectEqualStrings("milk", i.body);
    try testing.expectEqual(Kind.property, parse(":ROLE:     Software Engineer").kind);
    try testing.expectEqual(Kind.drawer_begin, parse(":PROPERTIES:").kind);
    try testing.expectEqual(Kind.drawer_end, parse(":END:").kind);
    try testing.expectEqual(Kind.table, parse("| a | b |").kind);
    try testing.expectEqual(Kind.rule, parse("|---+---|").kind);
    try testing.expectEqual(Kind.paragraph, parse("*bold* text").kind);
    try testing.expectEqual(Kind.heading, parse("* :tag:").kind);
    try testing.expectEqualStrings(":tag:", parse("* :tag:").tags);
    try testing.expectEqualStrings("NEW X262 Org", parse("* NEW X262 Org").body);
    for ([_][]const u8{ "", "*", "* ", "*  TODO  x  :a:  ", "- ", "-", "1. one", "#+TITLE: x", "   ", "\t- [ ]", ":END:", "* TODO" }) |s| try roundTrip(s);
}

test "org edits keep the rest" {
    const a = testing.allocator;
    const src = "* TODO Write :a:";
    const up = try printAlloc(a, setLevel(parse(src), 3));
    defer a.free(up);
    try testing.expectEqualStrings("*** TODO Write :a:", up);
    const d = try printAlloc(a, setTodo(parse(src), nextTodo("TODO", false)));
    defer a.free(d);
    try testing.expectEqualStrings("* PROJ Write :a:", d);
    const none = try printAlloc(a, setTodo(parse(src), ""));
    defer a.free(none);
    try testing.expectEqualStrings("* Write :a:", none);
    const add = try printAlloc(a, setTodo(parse("* Write"), "TODO"));
    defer a.free(add);
    try testing.expectEqualStrings("* TODO Write", add);
    const cb = try printAlloc(a, setTodo(parse("- [ ] milk"), "[X]"));
    defer a.free(cb);
    try testing.expectEqualStrings("- [X] milk", cb);
    try testing.expectEqualStrings("", nextTodo("KILL", false));
    try testing.expectEqualStrings("TODO", nextTodo("", false));
}

test "org table align" {
    const a = testing.allocator;
    const rows = [_][]const u8{ "|a|bb|", "|-", "| 10 | [[https://x.org][x]] |", "| 7 |" };
    const out = try alignTable(a, &rows);
    defer {
        for (out) |r| a.free(r);
        a.free(out);
    }
    // The link counts as its description, x: one cell wide.
    try testing.expectEqualStrings("| a  | bb |", out[0]);
    try testing.expectEqualStrings("|----+----|", out[1]);
    try testing.expectEqualStrings("| 10 | [[https://x.org][x]]  |", out[2]);
    try testing.expectEqualStrings("|  7 |    |", out[3]);
}

/// Random lines from org's pieces and arbitrary non-newline bytes (control bytes,
/// uppercase, \r, 0x80..0xFF), so the parts meet in every order.
fn randomLine(r: std.Random, buf: []u8) []u8 {
    const pieces = [_][]const u8{ "*", "**", " ", "  ", "\t", "\r", "TODO", "DONE", "KILL", "[ ]", "[X]", "[x]", "[-]", "[#A]", "[#", ":a:", ":b:c:", "::", ":", "-", "+", "1.", "2)", "|", "|-", "#+", "#+begin_src clojure", "#+end_src", "#", ":PROPERTIES:", ":END:", ":ROLE:", "word", "Write", "[[https://x.org][x]]", "<2026-12-01 Tue>", "SCHEDULED:", "-----", "é", "日本", "/it/", "=v=", "x", "]", "[" };
    var n: usize = 0;
    const k = r.uintLessThan(usize, 9);
    var i: usize = 0;
    while (i < k) : (i += 1) {
        if (r.uintLessThan(u8, 6) == 0) {
            if (n >= buf.len) break;
            var b = r.int(u8);
            if (b == '\n') b = '\r';
            buf[n] = b;
            n += 1;
            continue;
        }
        const p = pieces[r.uintLessThan(usize, pieces.len)];
        if (n + p.len > buf.len) break;
        @memcpy(buf[n .. n + p.len], p);
        n += p.len;
    }
    for (buf[0..n]) |*c| if (c.* == '\n') {
        c.* = ' ';
    };
    return buf[0..n];
}

fn checkLine(a: std.mem.Allocator, s: []const u8) !void {
    const p = parse(s);
    const out = try printAlloc(a, p);
    defer a.free(out);
    try testing.expectEqualStrings(s, out);
    try testing.expect(eql(p, parse(out)));
    // Every edit changes only what it names: the edited line reads back
    // with that part changed and every meaning-bearing part kept.
    if (p.kind == .heading) {
        for ([_]u32{ 1, p.level + 1, if (p.level > 1) p.level - 1 else 1 }) |lv| {
            const e = try printAlloc(a, setLevel(p, lv));
            defer a.free(e);
            const q = parse(e);
            try testing.expectEqual(lv, q.level);
            try testing.expectEqualStrings(p.todo, q.todo);
            try testing.expectEqualStrings(p.body, q.body);
            try testing.expectEqualStrings(p.tags, q.tags);
            try testing.expectEqualStrings(e[lv..], s[p.level..]);
        }
        const kw = nextTodo(p.todo, false);
        // Removing a keyword before a title that starts with one makes
        // that word the keyword, in org as here; skip that case.
        if (!(kw.len == 0 and keywordAt(p.body) != null) and !(p.body.len == 0 and p.prio.len == 0 and kw.len == 0 and p.tags.len > 0)) {
            const e = try printAlloc(a, setTodo(p, kw));
            defer a.free(e);
            const q = parse(e);
            try testing.expectEqual(Kind.heading, q.kind);
            try testing.expectEqualStrings(kw, q.todo);
            try testing.expectEqualStrings(p.prio, q.prio);
            try testing.expectEqualStrings(p.tags, q.tags);
            if (p.prio.len == 0 and !(p.todo.len == 0 and p.body.len == 0)) try testing.expectEqualStrings(p.body, q.body);
        }
    }
    if (p.kind == .item) {
        const want: []const u8 = if (p.todo.len > 0 and p.todo[1] != ' ') "[ ]" else "[X]";
        const e = try printAlloc(a, setTodo(p, want));
        defer a.free(e);
        const q = parse(e);
        try testing.expectEqual(Kind.item, q.kind);
        try testing.expectEqualStrings(want, q.todo);
        if (p.todo.len > 0) try testing.expectEqualStrings(p.body, q.body);
    }
}

/// Display column offsets of every column separator ('|', or '+' on a rule row)
/// in an aligned Org table row, respecting link concealment as cellWidth does.
fn separatorOffsets(row: []const u8, rule: bool, out: *std.ArrayList(usize), a: std.mem.Allocator) !void {
    out.clearRetainingCapacity();
    var w: usize = 0;
    var i: usize = 0;
    while (i < row.len) {
        if (!rule and std.mem.startsWith(u8, row[i..], "[[")) if (std.mem.indexOfPos(u8, row, i + 2, "]]")) |e| {
            const inner = row[i + 2 .. e];
            const shown = if (std.mem.indexOf(u8, inner, "][")) |m| inner[m + 2 ..] else inner;
            w += textWidth(shown);
            i = e + 2;
            continue;
        };
        if (row[i] == '|' or (rule and row[i] == '+')) {
            try out.append(a, w);
        }
        const d = text.decodeAt(row, i);
        w += text.width(d.cp);
        i += d.len;
    }
}

test "org round trip: random lines" {
    const seed = test_seed.get(262);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    var buf: [256]u8 = undefined;
    const trials = test_seed.scale(50_000);
    var i: usize = 0;
    while (i < trials) : (i += 1) try checkLine(testing.allocator, randomLine(r, &buf));
}

test "org table align aligns columns, is idempotent, and keeps cells" {
    const a = testing.allocator;
    const seed = test_seed.get(41);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const words = [_][]const u8{ "", "a", "10", "-3.5", "日本", "[[https://x.org][desc]]", "[[id:1]]", "two words", "é" };
    const indents = [_][]const u8{ "", "  ", "\t" };
    const trials = test_seed.scale(2000);
    var t: usize = 0;
    while (t < trials) : (t += 1) {
        var rows: [6][]u8 = undefined;
        const n = 1 + r.uintLessThan(usize, 6);
        for (rows[0..n]) |*row| {
            var o: std.ArrayList(u8) = .empty;
            try o.appendSlice(a, indents[r.uintLessThan(usize, indents.len)]);
            if (r.uintLessThan(u8, 5) == 0) {
                try o.appendSlice(a, "|-+-");
            } else {
                const k = r.uintLessThan(usize, 4);
                var j: usize = 0;
                while (j < k) : (j += 1) {
                    try o.appendSlice(a, "|");
                    try o.appendNTimes(a, ' ', r.uintLessThan(usize, 3));
                    try o.appendSlice(a, words[r.uintLessThan(usize, words.len)]);
                    try o.appendNTimes(a, ' ', r.uintLessThan(usize, 3));
                }
                try o.appendSlice(a, "|");
            }
            row.* = try o.toOwnedSlice(a);
        }
        defer for (rows[0..n]) |row| a.free(row);
        const once = try alignTable(a, @ptrCast(rows[0..n]));
        defer {
            for (once) |x| a.free(x);
            a.free(once);
        }
        const twice = try alignTable(a, @ptrCast(once));
        defer {
            for (twice) |x| a.free(x);
            a.free(twice);
        }
        var c1: std.ArrayList([]const u8) = .empty;
        defer c1.deinit(a);
        var c2: std.ArrayList([]const u8) = .empty;
        defer c2.deinit(a);
        var want_seps: std.ArrayList(usize) = .empty;
        defer want_seps.deinit(a);
        var got_seps: std.ArrayList(usize) = .empty;
        defer got_seps.deinit(a);
        const want_lead = rows[0][0..wsRun(rows[0], 0)];
        const want_width = cellWidth(once[0]);
        try separatorOffsets(once[0], parse(once[0]).kind == .rule, &want_seps, a);
        try testing.expect(want_seps.items.len >= 2);
        for (rows[0..n], once, twice) |orig, x, y| {
            try testing.expectEqualStrings(x, y);
            try testing.expect(std.mem.startsWith(u8, x, want_lead));
            try testing.expectEqual(want_width, cellWidth(x));
            const rule = parse(x).kind == .rule;
            try testing.expectEqual(parse(orig).kind == .rule, rule);
            try separatorOffsets(x, rule, &got_seps, a);
            try testing.expectEqualSlices(usize, want_seps.items, got_seps.items);
            if (rule) continue;
            try cells(orig, &c1, a);
            try cells(x, &c2, a);
            try testing.expectEqual(want_seps.items.len - 1, c2.items.len);
            for (c1.items, 0..) |c, ci| try testing.expectEqualStrings(c, c2.items[ci]);
            for (c2.items[c1.items.len..]) |c| try testing.expectEqualStrings("", c);
        }
    }
}

test "org property: setTags, setLead, nextTodo reverse, foldRange and headings" {
    const a = testing.allocator;
    const seed = test_seed.get(263);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const piece = @import("../core/piece.zig");

    // 1. nextTodo forward & backward are exact inverses across every sequence.
    for (sequences) |seq| {
        for (seq, 0..) |kw, idx| {
            const fwd = nextTodo(kw, false);
            const bwd = nextTodo(kw, true);
            if (idx + 1 < seq.len) {
                try testing.expectEqualStrings(seq[idx + 1], fwd);
                try testing.expectEqualStrings(kw, nextTodo(fwd, true));
            } else {
                try testing.expectEqualStrings("", fwd);
            }
            if (idx > 0) {
                try testing.expectEqualStrings(seq[idx - 1], bwd);
                try testing.expectEqualStrings(kw, nextTodo(bwd, false));
            } else {
                try testing.expectEqualStrings("", bwd);
            }
        }
    }
    try testing.expectEqualStrings(sequences[0][sequences[0].len - 1], nextTodo("", true));
    try testing.expectEqualStrings(sequences[0][0], nextTodo("", false));

    // 2. setTags & setLead preserve untouched parts.
    const bodies = [_][]const u8{ "Write docs", "Task 42", "日本語 title", "plain" };
    const tag_opts = [_][]const u8{ "", ":a:", ":work:urgent:", ":é:x_1:" };
    const leads = [_][]const u8{ "", "  ", "    ", "\t" };
    const trials = test_seed.scale(400);
    for (0..trials) |_| {
        const lv: u32 = 1 + r.uintLessThan(u32, 5);
        const body = bodies[r.uintLessThan(usize, bodies.len)];
        const old_tags = tag_opts[r.uintLessThan(usize, tag_opts.len)];
        const new_tags = tag_opts[r.uintLessThan(usize, tag_opts.len)];
        var hbuf: std.ArrayList(u8) = .empty;
        defer hbuf.deinit(a);
        try hbuf.appendNTimes(a, '*', lv);
        try hbuf.appendSlice(a, " ");
        if (r.boolean()) try hbuf.appendSlice(a, "TODO ");
        if (r.boolean()) try hbuf.appendSlice(a, "[#A] ");
        try hbuf.appendSlice(a, body);
        if (old_tags.len > 0) {
            try hbuf.appendSlice(a, "  ");
            try hbuf.appendSlice(a, old_tags);
        }
        const p = parse(hbuf.items);
        const edited = try printAlloc(a, setTags(p, new_tags));
        defer a.free(edited);
        const q = parse(edited);
        try testing.expectEqual(Kind.heading, q.kind);
        try testing.expectEqual(p.level, q.level);
        try testing.expectEqualStrings(p.todo, q.todo);
        try testing.expectEqualStrings(p.prio, q.prio);
        try testing.expectEqualStrings(p.body, q.body);
        try testing.expectEqualStrings(new_tags, q.tags);

        // setLead on items & paragraphs keeps everything after lead identical
        const old_lead = leads[r.uintLessThan(usize, leads.len)];
        const new_lead = leads[r.uintLessThan(usize, leads.len)];
        const stem = if (r.boolean()) "- [ ] item text" else "plain paragraph";
        const src_line = try std.mem.concat(a, u8, &.{ old_lead, stem });
        defer a.free(src_line);
        const lp = parse(src_line);
        const le = try printAlloc(a, setLead(lp, new_lead));
        defer a.free(le);
        try testing.expect(std.mem.startsWith(u8, le, new_lead));
        try testing.expectEqualStrings(stem, le[new_lead.len..]);
        try testing.expectEqual(lp.kind, parse(le).kind);
    }

    // 3. foldRange & headings on random multi-line Org buffers.
    const templates = [_][]const u8{
        "* h1",
        "** h2",
        "*** h3",
        "body line",
        "",
        "   ",
        "#+begin_src clojure",
        "  (+ 1 2)",
        "#+end_src",
        ":PROPERTIES:",
        ":ID: 123",
        ":END:",
    };
    const doc_trials = test_seed.scale(150);
    for (0..doc_trials) |_| {
        var doc: std.ArrayList(u8) = .empty;
        defer doc.deinit(a);
        const nlines = 1 + r.uintLessThan(usize, 24);
        for (0..nlines) |li| {
            if (li > 0) try doc.append(a, '\n');
            try doc.appendSlice(a, templates[r.uintLessThan(usize, templates.len)]);
        }
        var pool = piece.Pool{};
        const b = try Buffer.initBytes(&pool, doc.items, false);
        defer b.deinit();

        var hs: std.ArrayList([2]u64) = .empty;
        defer hs.deinit(a);
        try headings(b, &hs, a);
        var buf_line: [peek_bytes]u8 = undefined;
        var want_h: usize = 0;
        const total = text.lines(b);
        for (0..total) |l| {
            const lv = headingLevel(peek(b, l, &buf_line));
            if (lv > 0) {
                try testing.expect(want_h < hs.items.len);
                try testing.expectEqual(@as(u64, l), hs.items[want_h][0]);
                try testing.expectEqual(@as(u64, lv), hs.items[want_h][1]);
                want_h += 1;
            }
            for ([_]FoldKind{ .subtree, .body, .block }) |fk| {
                if (foldRange(b, l, fk)) |rng| {
                    try testing.expect(l < rng.a and rng.a <= rng.z and rng.z <= text.lastLine(b));
                    switch (fk) {
                        .subtree => {
                            try testing.expect(lv > 0);
                            for (rng.a..rng.z + 1) |k| {
                                const klv = headingLevel(peek(b, k, &buf_line));
                                try testing.expect(klv == 0 or klv > lv);
                            }
                        },
                        .body => {
                            try testing.expect(lv > 0);
                            for (rng.a..rng.z + 1) |k| {
                                try testing.expectEqual(@as(u32, 0), headingLevel(peek(b, k, &buf_line)));
                            }
                        },
                        .block => {
                            const start_kind = parse(peek(b, l, &buf_line)).kind;
                            const end_kind = parse(peek(b, rng.z, &buf_line)).kind;
                            try testing.expect((start_kind == .block_begin and end_kind == .block_end) or
                                (start_kind == .drawer_begin and end_kind == .drawer_end));
                            for (rng.a..rng.z + 1) |k| {
                                try testing.expectEqual(@as(u32, 0), headingLevel(peek(b, k, &buf_line)));
                            }
                        },
                    }
                }
            }
        }
        try testing.expectEqual(want_h, hs.items.len);
    }
}

// Your own Org files, read only: every line round-trips and
// colouring a whole file leaves no block open at its end. Files come from
// TERN_ORG_FILES (colon-separated; check.sh reads it from local.env); none named, nothing
// to do. In the files of TERN_ORG_ALIGNED, which Emacs saved,
// every table is also already aligned as org-table-align left it.
test "org round trip: your own files" {
    const a = testing.allocator;
    for ([_][]const u8{ "TERN_ORG_FILES", "TERN_ORG_ALIGNED" }) |v| try personsFiles(a, v);
}

fn personsFiles(a: std.mem.Allocator, v: []const u8) !void {
    const aligned = std.mem.eql(u8, v, "TERN_ORG_ALIGNED");
    const list = sys.getenv(v) orelse return;
    var it = std.mem.tokenizeScalar(u8, list, ':');
    while (it.next()) |path| {
        const data = std.Io.Dir.cwd().readFileAlloc(sys.io(), path, a, .limited(64 << 20)) catch continue;
        defer a.free(data);
        var table: std.ArrayList([]const u8) = .empty;
        defer table.deinit(a);
        var cls: std.ArrayList(lex.Class) = .empty;
        defer cls.deinit(a);
        var st: lex.State = 0;
        var lines = std.mem.splitScalar(u8, data, '\n');
        while (lines.next()) |ln| {
            try checkLine(a, ln);
            try cls.resize(a, ln.len);
            st = colour(ln, st, cls.items);
            const k = parse(ln).kind;
            if (k == .table or k == .rule) {
                try table.append(a, ln);
                continue;
            }
            if (table.items.len > 0 and !aligned) table.clearRetainingCapacity();
            if (table.items.len > 0) {
                const al = try alignTable(a, table.items);
                defer {
                    for (al) |x| a.free(x);
                    a.free(al);
                }
                for (table.items, al) |x, y| testing.expectEqualStrings(x, y) catch |e| {
                    std.debug.print("{s}: table not aligned as Emacs left it\n", .{path});
                    return e;
                };
                table.clearRetainingCapacity();
            }
        }
        try testing.expectEqual(@as(lex.State, 0), st);
    }
}
