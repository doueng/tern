//! Parinfer, ported line for line from parinfer.js 3.13 (Shaun Lebron,
//! MIT): Indent Mode, Paren Mode and Smart Mode. The port keeps the
//! JS structure and names so the two can be read side by side; the only
//! changes are Zig's: errors are an error union instead of throws, the
//! result's arrays live in one arena, and a column counts code points
//! (JS counts UTF-16 units; they differ only outside the BMP).
//! returnParens is not ported: Tern's structural editing reads the paren
//! tree from its own lexer (docs/decisions.html).
//! Tests: parinfer.js's 154 cases (test/parinfer/*.json), run by zig build test.
const std = @import("std");
const Allocator = std.mem.Allocator;

pub const NULL: i32 = -999;

pub const Mode = enum { indent, paren, smart };

pub const Change = struct {
    line_no: i32,
    x: i32,
    old_text: []const u8,
    new_text: []const u8,
};

pub const Options = struct {
    cursor_x: i32 = NULL,
    cursor_line: i32 = NULL,
    prev_cursor_x: i32 = NULL,
    prev_cursor_line: i32 = NULL,
    selection_start_line: i32 = NULL,
    changes: []const Change = &.{},
    partial_result: bool = false,
    force_balance: bool = false,
    comment_chars: []const u21 = &.{';'},
    open_paren_chars: []const u21 = &.{ '(', '[', '{' },
    close_paren_chars: []const u21 = &.{ ')', ']', '}' },
};

pub const ErrorName = enum(u8) {
    quote_danger,
    eol_backslash,
    unclosed_quote,
    unclosed_paren,
    unmatched_close_paren,
    unmatched_open_paren,
    leading_close_paren,
    unhandled,

    pub fn str(e: ErrorName) []const u8 {
        return switch (e) {
            .quote_danger => "quote-danger",
            .eol_backslash => "eol-backslash",
            .unclosed_quote => "unclosed-quote",
            .unclosed_paren => "unclosed-paren",
            .unmatched_close_paren => "unmatched-close-paren",
            .unmatched_open_paren => "unmatched-open-paren",
            .leading_close_paren => "leading-close-paren",
            .unhandled => "unhandled",
        };
    }
    pub fn message(e: ErrorName) []const u8 {
        return switch (e) {
            .quote_danger => "Quotes must balanced inside comment blocks.",
            .eol_backslash => "Line cannot end in a hanging backslash.",
            .unclosed_quote => "String is missing a closing quote.",
            .unclosed_paren => "Unclosed open-paren.",
            .unmatched_close_paren => "Unmatched close-paren.",
            .unmatched_open_paren => "Unmatched open-paren.",
            .leading_close_paren => "Line cannot lead with a close-paren.",
            .unhandled => "Unhandled error.",
        };
    }
};

pub const Error = struct {
    name: ErrorName,
    line_no: i32,
    x: i32,
    extra: ?struct { name: ErrorName, line_no: i32, x: i32 } = null,
};

pub const TabStop = struct { ch: u21, x: i32, line_no: i32, arg_x: i32 = NULL };
pub const ParenTrail = struct { line_no: i32, start_x: i32, end_x: i32 };

pub const Answer = struct {
    text: []const u8,
    success: bool,
    cursor_x: i32 = NULL,
    cursor_line: i32 = NULL,
    err: ?Error = null,
    tab_stops: []const TabStop = &.{},
    paren_trails: ?[]const ParenTrail = null,
};

const Fail = error{ ExitToParenMode, Parinfer, OutOfMemory };

/// result.ch: '' (n 0), one code point (n 1), or the two spaces a tab
/// becomes (n 2).
const Ch = struct {
    n: u2 = 0,
    c: u21 = 0,
    fn one(c: u21) Ch {
        return .{ .n = 1, .c = c };
    }
    fn is(ch: Ch, c: u21) bool {
        return ch.n == 1 and ch.c == c;
    }
    fn eql(a: Ch, b: Ch) bool {
        return a.n == b.n and (a.n != 1 or a.c == b.c);
    }
    fn len(ch: Ch) i32 {
        return ch.n;
    }
    fn slice(ch: *const Ch) []const u21 {
        return switch (ch.n) {
            0 => &.{},
            1 => @as(*const [1]u21, &ch.c),
            else => &.{ ' ', ' ' },
        };
    }
};
const empty: Ch = .{};
const double_space: Ch = .{ .n = 2, .c = ' ' };

const Opener = struct {
    input_line_no: i32,
    input_x: i32,
    line_no: i32,
    x: i32,
    ch: u21,
    indent_delta: i32,
    max_child_indent: i32 = NULL,
    arg_x: i32 = NULL,
};
const Ids = std.ArrayList(u32);

const Trail = struct {
    line_no: i32 = NULL,
    start_x: i32 = NULL,
    end_x: i32 = NULL,
    openers: Ids = .empty,
    clamped: struct { start_x: i32 = NULL, end_x: i32 = NULL, openers: Ids = .empty } = .{},
};

const ErrPos = struct { line_no: i32, x: i32, input_line_no: i32, input_x: i32 };

const XChange = struct { lookup_line_no: i32, lookup_x: i32, old_end_x: i32, new_end_x: i32 };

const Line = std.ArrayList(u21);

const R = struct {
    a: Allocator,
    mode: Mode,
    smart: bool,
    orig_text: []const u8,
    orig_cursor_x: i32 = NULL,
    orig_cursor_line: i32 = NULL,
    input_lines: []const []const u21,
    input_line_no: i32 = -1,
    input_x: i32 = -1,
    lines: std.ArrayList(Line) = .empty,
    line_no: i32 = -1,
    ch: Ch = empty,
    x: i32 = 0,
    indent_x: i32 = NULL,
    pool: std.ArrayList(Opener) = .empty,
    paren_stack: Ids = .empty,
    tab_stops: std.ArrayList(TabStop) = .empty,
    paren_trail: Trail = .{},
    paren_trails: std.ArrayList(ParenTrail) = .empty,
    cursor_x: i32 = NULL,
    cursor_line: i32 = NULL,
    prev_cursor_x: i32 = NULL,
    prev_cursor_line: i32 = NULL,
    comment_chars: []const u21,
    open_paren_chars: []const u21,
    close_paren_chars: []const u21,
    selection_start_line: i32 = NULL,
    changes: []const XChange = &.{},
    is_in_code: bool = true,
    is_escaping: bool = false,
    is_escaped: bool = false,
    is_in_str: bool = false,
    is_in_comment: bool = false,
    comment_x: i32 = NULL,
    quote_danger: bool = false,
    tracking_indent: bool = false,
    skip_char: bool = false,
    success: bool = false,
    partial_result: bool = false,
    force_balance: bool = false,
    max_indent: i32 = NULL,
    indent_delta: i32 = 0,
    tracking_arg_tab_stop: enum { none, space, arg } = .none,
    err: Error = .{ .name = .unhandled, .line_no = 0, .x = 0 },
    error_pos_cache: [8]?ErrPos = @splat(null),

    fn op(r: *R, id: u32) *Opener {
        return &r.pool.items[id];
    }
    fn cache(r: *R, name: ErrorName) *?ErrPos {
        return &r.error_pos_cache[@intFromEnum(name)];
    }
};

fn matchParen(c: u21) u21 {
    return switch (c) {
        '{' => '}',
        '}' => '{',
        '[' => ']',
        ']' => '[',
        '(' => ')',
        ')' => '(',
        else => 0,
    };
}

fn peek(s: []const u32, idx_from_back: usize) ?u32 {
    if (idx_from_back >= s.len) return null;
    return s[s.len - 1 - idx_from_back];
}

fn decode(a: Allocator, s: []const u8) ![]u21 {
    var out: std.ArrayList(u21) = .empty;
    var it = std.unicode.Utf8Iterator{ .bytes = s, .i = 0 };
    while (it.i < s.len) {
        const n = std.unicode.utf8ByteSequenceLength(s[it.i]) catch {
            try out.append(a, s[it.i]);
            it.i += 1;
            continue;
        };
        if (it.i + n > s.len) {
            try out.append(a, s[it.i]);
            it.i += 1;
            continue;
        }
        const c = std.unicode.utf8Decode(s[it.i .. it.i + n]) catch s[it.i];
        try out.append(a, c);
        it.i += n;
    }
    return out.items;
}

/// text.split(/\r?\n/), decoded.
fn splitLines(a: Allocator, text: []const u8) ![]const []const u21 {
    var out: std.ArrayList([]const u21) = .empty;
    var start: usize = 0;
    var i: usize = 0;
    while (i <= text.len) : (i += 1) {
        if (i == text.len or text[i] == '\n') {
            var end = i;
            if (i < text.len and end > start and text[end - 1] == '\r') end -= 1;
            try out.append(a, try decode(a, text[start..end]));
            start = i + 1;
        }
    }
    return out.items;
}

fn lastLineLen(a: Allocator, s: []const u8) !struct { lines: usize, last: i32 } {
    const ls = try splitLines(a, s);
    return .{ .lines = ls.len, .last = @intCast(ls[ls.len - 1].len) };
}

fn transformChanges(a: Allocator, changes: []const Change) ![]const XChange {
    var out: std.ArrayList(XChange) = .empty;
    for (changes) |c| {
        const new = try lastLineLen(a, c.new_text);
        const old = try lastLineLen(a, c.old_text);
        const old_end_x = (if (old.lines == 1) c.x else 0) + old.last;
        const new_end_x = (if (new.lines == 1) c.x else 0) + new.last;
        const new_end_line_no = c.line_no + @as(i32, @intCast(new.lines)) - 1;
        try out.append(a, .{ .lookup_line_no = new_end_line_no, .lookup_x = new_end_x, .old_end_x = old_end_x, .new_end_x = new_end_x });
    }
    return out.items;
}

fn initialResult(a: Allocator, text: []const u8, o: Options, mode: Mode, smart: bool) !R {
    return .{
        .a = a,
        .mode = mode,
        .smart = smart,
        .orig_text = text,
        .input_lines = try splitLines(a, text),
        .cursor_x = o.cursor_x,
        .orig_cursor_x = o.cursor_x,
        .cursor_line = o.cursor_line,
        .orig_cursor_line = o.cursor_line,
        .prev_cursor_x = o.prev_cursor_x,
        .prev_cursor_line = o.prev_cursor_line,
        .selection_start_line = o.selection_start_line,
        .changes = try transformChanges(a, o.changes),
        .partial_result = o.partial_result,
        .force_balance = o.force_balance,
        .comment_chars = o.comment_chars,
        .open_paren_chars = o.open_paren_chars,
        .close_paren_chars = o.close_paren_chars,
    };
}

fn cacheErrorPos(r: *R, name: ErrorName) *ErrPos {
    const p = r.cache(name);
    p.* = .{ .line_no = r.line_no, .x = r.x, .input_line_no = r.input_line_no, .input_x = r.input_x };
    return &p.*.?;
}

fn createError(r: *R, name: ErrorName) Fail {
    const partial = r.partial_result;
    const c = r.cache(name).*;
    var e: Error = .{ .name = name, .line_no = 0, .x = 0 };
    if (c) |p| {
        e.line_no = if (partial) p.line_no else p.input_line_no;
        e.x = if (partial) p.x else p.input_x;
    } else {
        e.line_no = if (partial) r.line_no else r.input_line_no;
        e.x = if (partial) r.x else r.input_x;
    }
    const opener: ?*Opener = if (peek(r.paren_stack.items, 0)) |id| r.op(id) else null;
    if (name == .unmatched_close_paren) {
        const c2 = r.cache(.unmatched_open_paren).*;
        if (c2) |p| {
            e.extra = .{ .name = .unmatched_open_paren, .line_no = if (partial) p.line_no else p.input_line_no, .x = if (partial) p.x else p.input_x };
        } else if (opener) |o| {
            e.extra = .{ .name = .unmatched_open_paren, .line_no = if (partial) o.line_no else o.input_line_no, .x = if (partial) o.x else o.input_x };
        }
    } else if (name == .unclosed_paren) {
        const o = opener.?;
        e.line_no = if (partial) o.line_no else o.input_line_no;
        e.x = if (partial) o.x else o.input_x;
    }
    r.err = e;
    return error.Parinfer;
}

fn isCursorAffected(r: *R, start: i32, end: i32) bool {
    if (r.cursor_x == start and r.cursor_x == end) return r.cursor_x == 0;
    return r.cursor_x >= end;
}

fn shiftCursorOnEdit(r: *R, line_no: i32, start: i32, end: i32, replace_len: i32) void {
    const dx = replace_len - (end - start);
    if (dx != 0 and r.cursor_line == line_no and r.cursor_x != NULL and isCursorAffected(r, start, end)) {
        r.cursor_x += dx;
    }
}

fn replaceWithinLine(r: *R, line_no: i32, start: i32, end: i32, replace: []const u21) !void {
    const line = &r.lines.items[@intCast(line_no)];
    // JS's substring clamps; the newline a line ends with is not stored.
    const n: i32 = @intCast(line.items.len);
    const s = std.math.clamp(start, 0, n);
    const e = std.math.clamp(end, s, n);
    try line.replaceRange(r.a, @intCast(s), @intCast(e - s), replace);
    shiftCursorOnEdit(r, line_no, start, end, @intCast(replace.len));
}

fn insertWithinLine(r: *R, line_no: i32, idx: i32, insert: []const u21) !void {
    try replaceWithinLine(r, line_no, idx, idx, insert);
}

fn initLine(r: *R) void {
    r.x = 0;
    r.line_no += 1;
    r.indent_x = NULL;
    r.comment_x = NULL;
    r.indent_delta = 0;
    r.cache(.unmatched_close_paren).* = null;
    r.cache(.unmatched_open_paren).* = null;
    r.cache(.leading_close_paren).* = null;
    r.tracking_arg_tab_stop = .none;
    r.tracking_indent = !r.is_in_str;
}

fn commitChar(r: *R, orig_ch: Ch) !void {
    const ch = r.ch;
    if (!orig_ch.eql(ch)) {
        try replaceWithinLine(r, r.line_no, r.x, r.x + orig_ch.len(), ch.slice());
        // As parinfer.js (it subtracts both lengths).
        r.indent_delta = r.indent_delta - orig_ch.len() - ch.len();
    }
    r.x += ch.len();
}

fn clamp(val: i32, min_n: i32, max_n: i32) i32 {
    var v = val;
    if (min_n != NULL) v = @max(min_n, v);
    if (max_n != NULL) v = @min(max_n, v);
    return v;
}

fn member(ch: Ch, set: []const u21) bool {
    return ch.n == 1 and std.mem.indexOfScalar(u21, set, ch.c) != null;
}

fn isValidCloseParen(r: *R, ch: Ch) bool {
    const top = peek(r.paren_stack.items, 0) orelse return false;
    return ch.n == 1 and r.op(top).ch == matchParen(ch.c);
}

fn isWhitespace(r: *R) bool {
    return !r.is_escaped and (r.ch.is(' ') or r.ch.eql(double_space));
}

fn isClosable(r: *R) bool {
    const is_closer = member(r.ch, r.close_paren_chars) and !r.is_escaped;
    return r.is_in_code and !isWhitespace(r) and r.ch.n != 0 and !is_closer;
}

fn checkCursorHolding(r: *R) Fail!bool {
    const opener = r.op(peek(r.paren_stack.items, 0).?);
    const hold_min_x: i32 = if (peek(r.paren_stack.items, 1)) |p| r.op(p).x + 1 else 0;
    const hold_max_x = opener.x;
    const holding = r.cursor_line == opener.line_no and hold_min_x <= r.cursor_x and r.cursor_x <= hold_max_x;
    const should_check_prev = r.changes.len == 0 and r.prev_cursor_line != NULL;
    if (should_check_prev) {
        const prev_holding = r.prev_cursor_line == opener.line_no and hold_min_x <= r.prev_cursor_x and r.prev_cursor_x <= hold_max_x;
        if (prev_holding and !holding) return error.ExitToParenMode;
    }
    return holding;
}

fn trackArgTabStop(r: *R) void {
    switch (r.tracking_arg_tab_stop) {
        .space => if (r.is_in_code and isWhitespace(r)) {
            r.tracking_arg_tab_stop = .arg;
        },
        .arg => if (!isWhitespace(r)) {
            r.op(peek(r.paren_stack.items, 0).?).arg_x = r.x;
            r.tracking_arg_tab_stop = .none;
        },
        .none => {},
    }
}

fn onOpenParen(r: *R) !void {
    if (!r.is_in_code) return;
    const id: u32 = @intCast(r.pool.items.len);
    try r.pool.append(r.a, .{ .input_line_no = r.input_line_no, .input_x = r.input_x, .line_no = r.line_no, .x = r.x, .ch = r.ch.c, .indent_delta = r.indent_delta });
    try r.paren_stack.append(r.a, id);
    r.tracking_arg_tab_stop = .space;
}

fn onMatchedCloseParen(r: *R) Fail!void {
    const opener = peek(r.paren_stack.items, 0).?;
    r.paren_trail.end_x = r.x + 1;
    try r.paren_trail.openers.append(r.a, opener);
    if (r.mode == .indent and r.smart and try checkCursorHolding(r)) {
        const orig_start_x = r.paren_trail.start_x;
        const orig_end_x = r.paren_trail.end_x;
        const orig_openers = r.paren_trail.openers;
        resetParenTrail(r, r.line_no, r.x + 1);
        r.paren_trail.clamped.start_x = orig_start_x;
        r.paren_trail.clamped.end_x = orig_end_x;
        r.paren_trail.clamped.openers = orig_openers;
    }
    _ = r.paren_stack.pop();
    r.tracking_arg_tab_stop = .none;
}

fn onUnmatchedCloseParen(r: *R) Fail!void {
    if (r.mode == .paren) {
        const trail = &r.paren_trail;
        const in_leading_paren_trail = trail.line_no == r.line_no and trail.start_x == r.indent_x;
        const can_remove = r.smart and in_leading_paren_trail;
        if (!can_remove) return createError(r, .unmatched_close_paren);
    } else if (r.mode == .indent and r.cache(.unmatched_close_paren).* == null) {
        _ = cacheErrorPos(r, .unmatched_close_paren);
        if (peek(r.paren_stack.items, 0)) |id| {
            const e = cacheErrorPos(r, .unmatched_open_paren);
            e.input_line_no = r.op(id).input_line_no;
            e.input_x = r.op(id).input_x;
        }
    }
    r.ch = empty;
}

fn onCloseParen(r: *R) Fail!void {
    if (!r.is_in_code) return;
    if (isValidCloseParen(r, r.ch)) try onMatchedCloseParen(r) else try onUnmatchedCloseParen(r);
}

fn onTab(r: *R) void {
    if (r.is_in_code) r.ch = double_space;
}

fn onCommentChar(r: *R) void {
    if (r.is_in_code) {
        r.is_in_comment = true;
        r.comment_x = r.x;
        r.tracking_arg_tab_stop = .none;
    }
}

fn onNewline(r: *R) void {
    r.is_in_comment = false;
    r.ch = empty;
}

fn onQuote(r: *R) void {
    if (r.is_in_str) {
        r.is_in_str = false;
    } else if (r.is_in_comment) {
        r.quote_danger = !r.quote_danger;
        if (r.quote_danger) _ = cacheErrorPos(r, .quote_danger);
    } else {
        r.is_in_str = true;
        _ = cacheErrorPos(r, .unclosed_quote);
    }
}

fn afterBackslash(r: *R) Fail!void {
    r.is_escaping = false;
    r.is_escaped = true;
    if (r.ch.is('\n')) {
        if (r.is_in_code) return createError(r, .eol_backslash);
        onNewline(r);
    }
}

fn onChar(r: *R) Fail!void {
    const ch = r.ch;
    r.is_escaped = false;
    if (r.is_escaping) {
        try afterBackslash(r);
    } else if (member(ch, r.open_paren_chars)) {
        try onOpenParen(r);
    } else if (member(ch, r.close_paren_chars)) {
        try onCloseParen(r);
    } else if (ch.is('"')) {
        onQuote(r);
    } else if (member(ch, r.comment_chars)) {
        onCommentChar(r);
    } else if (ch.is('\\')) {
        r.is_escaping = true;
    } else if (ch.is('\t')) {
        onTab(r);
    } else if (ch.is('\n')) {
        onNewline(r);
    }
    r.is_in_code = !r.is_in_comment and !r.is_in_str;
    if (isClosable(r)) resetParenTrail(r, r.line_no, r.x + r.ch.len());
    if (r.tracking_arg_tab_stop != .none) trackArgTabStop(r);
}

fn isCursorLeftOf(cursor_x: i32, cursor_line: i32, x: i32, line_no: i32) bool {
    return cursor_line == line_no and x != NULL and cursor_x != NULL and cursor_x <= x;
}

fn isCursorRightOf(cursor_x: i32, cursor_line: i32, x: i32, line_no: i32) bool {
    return cursor_line == line_no and x != NULL and cursor_x != NULL and cursor_x > x;
}

fn isCursorInComment(r: *R, cursor_x: i32, cursor_line: i32) bool {
    return isCursorRightOf(cursor_x, cursor_line, r.comment_x, r.line_no);
}

fn handleChangeDelta(r: *R) void {
    if (r.changes.len != 0 and (r.smart or r.mode == .paren)) {
        // The last change at a spot wins, as JS's object assignment.
        var i = r.changes.len;
        while (i > 0) {
            i -= 1;
            const c = r.changes[i];
            if (c.lookup_line_no == r.input_line_no and c.lookup_x == r.input_x) {
                r.indent_delta = r.indent_delta + c.new_end_x - c.old_end_x;
                return;
            }
        }
    }
}

fn resetParenTrail(r: *R, line_no: i32, x: i32) void {
    r.paren_trail.line_no = line_no;
    r.paren_trail.start_x = x;
    r.paren_trail.end_x = x;
    r.paren_trail.openers = .empty;
    r.paren_trail.clamped = .{};
}

fn isCursorClampingParenTrail(r: *R, cursor_x: i32, cursor_line: i32) bool {
    return isCursorRightOf(cursor_x, cursor_line, r.paren_trail.start_x, r.line_no) and
        !isCursorInComment(r, cursor_x, cursor_line);
}

fn clampParenTrailToCursor(r: *R) !void {
    const start_x = r.paren_trail.start_x;
    const end_x = r.paren_trail.end_x;
    if (!isCursorClampingParenTrail(r, r.cursor_x, r.cursor_line)) return;
    const new_start_x = @max(start_x, r.cursor_x);
    const new_end_x = @max(end_x, r.cursor_x);
    const line = r.lines.items[@intCast(r.line_no)].items;
    var remove_count: usize = 0;
    var i = start_x;
    while (i < new_start_x) : (i += 1) {
        if (member(Ch.one(line[@intCast(i)]), r.close_paren_chars)) remove_count += 1;
    }
    const openers = r.paren_trail.openers.items;
    var kept: Ids = .empty;
    try kept.appendSlice(r.a, openers[@min(remove_count, openers.len)..]);
    var cut: Ids = .empty;
    try cut.appendSlice(r.a, openers[0..@min(remove_count, openers.len)]);
    r.paren_trail.openers = kept;
    r.paren_trail.start_x = new_start_x;
    r.paren_trail.end_x = new_end_x;
    r.paren_trail.clamped.openers = cut;
    r.paren_trail.clamped.start_x = start_x;
    r.paren_trail.clamped.end_x = end_x;
}

fn popParenTrail(r: *R) !void {
    if (r.paren_trail.start_x == r.paren_trail.end_x) return;
    while (r.paren_trail.openers.pop()) |id| try r.paren_stack.append(r.a, id);
}

fn getParentOpenerIndex(r: *R, indent_x: i32) usize {
    const n = r.paren_stack.items.len;
    var i: usize = 0;
    while (i < n) : (i += 1) {
        const opener = r.op(peek(r.paren_stack.items, i).?);
        const curr_outside = opener.x < indent_x;
        const prev_indent_x = indent_x - r.indent_delta;
        const prev_outside = opener.x - opener.indent_delta < prev_indent_x;
        var is_parent = false;
        if (prev_outside and curr_outside) {
            is_parent = true;
        } else if (!prev_outside and !curr_outside) {
            is_parent = false;
        } else if (prev_outside and !curr_outside) {
            is_parent = r.indent_delta == 0;
        } else if (!prev_outside and curr_outside) {
            const next: ?*Opener = if (peek(r.paren_stack.items, i + 1)) |id| r.op(id) else null;
            if (next != null and next.?.indent_delta <= opener.indent_delta) {
                is_parent = indent_x + next.?.indent_delta > opener.x;
            } else if (next != null and next.?.indent_delta > opener.indent_delta) {
                is_parent = true;
            } else if (r.indent_delta > opener.indent_delta) {
                is_parent = true;
            }
            if (is_parent) opener.indent_delta = 0;
        }
        if (is_parent) break;
    }
    return i;
}

fn correctParenTrail(r: *R, indent_x: i32) !void {
    const opener_idx = getParentOpenerIndex(r, indent_x);
    var parens: std.ArrayList(u21) = .empty;
    var i: usize = 0;
    while (i < opener_idx) : (i += 1) {
        const id = r.paren_stack.pop().?;
        try r.paren_trail.openers.append(r.a, id);
        try parens.append(r.a, matchParen(r.op(id).ch));
    }
    if (r.paren_trail.line_no != NULL) {
        try replaceWithinLine(r, r.paren_trail.line_no, r.paren_trail.start_x, r.paren_trail.end_x, parens.items);
        r.paren_trail.end_x = r.paren_trail.start_x + @as(i32, @intCast(parens.items.len));
        try rememberParenTrail(r);
    }
}

fn cleanParenTrail(r: *R) !void {
    const start_x = r.paren_trail.start_x;
    const end_x = r.paren_trail.end_x;
    if (start_x == end_x or r.line_no != r.paren_trail.line_no) return;
    const line = r.lines.items[@intCast(r.line_no)].items;
    var new_trail: std.ArrayList(u21) = .empty;
    var space_count: i32 = 0;
    var i = start_x;
    while (i < end_x) : (i += 1) {
        const c = line[@intCast(i)];
        if (member(Ch.one(c), r.close_paren_chars)) try new_trail.append(r.a, c) else space_count += 1;
    }
    if (space_count > 0) {
        try replaceWithinLine(r, r.line_no, start_x, end_x, new_trail.items);
        r.paren_trail.end_x -= space_count;
    }
}

fn setMaxIndent(r: *R, opener: ?u32) void {
    const o = opener orelse return;
    if (peek(r.paren_stack.items, 0)) |parent| {
        r.op(parent).max_child_indent = r.op(o).x;
    } else {
        r.max_indent = r.op(o).x;
    }
}

fn appendParenTrail(r: *R) !void {
    const opener = r.paren_stack.pop().?;
    const close_ch = matchParen(r.op(opener).ch);
    setMaxIndent(r, opener);
    try insertWithinLine(r, r.paren_trail.line_no, r.paren_trail.end_x, &.{close_ch});
    r.paren_trail.end_x += 1;
    try r.paren_trail.openers.append(r.a, opener);
    try updateRememberedParenTrail(r);
}

fn invalidateParenTrail(r: *R) void {
    r.paren_trail = .{};
}

fn checkUnmatchedOutsideParenTrail(r: *R) Fail!void {
    if (r.cache(.unmatched_close_paren).*) |c| {
        if (c.x < r.paren_trail.start_x) return createError(r, .unmatched_close_paren);
    }
}

fn rememberParenTrail(r: *R) !void {
    const t = &r.paren_trail;
    if (t.clamped.openers.items.len + t.openers.items.len == 0) return;
    const is_clamped = t.clamped.start_x != NULL;
    const all_clamped = t.openers.items.len == 0;
    try r.paren_trails.append(r.a, .{
        .line_no = t.line_no,
        .start_x = if (is_clamped) t.clamped.start_x else t.start_x,
        .end_x = if (all_clamped) t.clamped.end_x else t.end_x,
    });
}

fn updateRememberedParenTrail(r: *R) !void {
    const n = r.paren_trails.items.len;
    if (n == 0 or r.paren_trails.items[n - 1].line_no != r.paren_trail.line_no) {
        try rememberParenTrail(r);
    } else {
        r.paren_trails.items[n - 1].end_x = r.paren_trail.end_x;
    }
}

fn finishNewParenTrail(r: *R) !void {
    if (r.is_in_str) {
        invalidateParenTrail(r);
    } else if (r.mode == .indent) {
        try clampParenTrailToCursor(r);
        try popParenTrail(r);
    } else if (r.mode == .paren) {
        setMaxIndent(r, peek(r.paren_trail.openers.items, 0));
        if (r.line_no != r.cursor_line) try cleanParenTrail(r);
        try rememberParenTrail(r);
    }
}

fn addIndent(r: *R, delta: i32) !void {
    const orig_indent = r.x;
    const new_indent = orig_indent + delta;
    const spaces = try r.a.alloc(u21, @intCast(new_indent));
    @memset(spaces, ' ');
    try replaceWithinLine(r, r.line_no, 0, orig_indent, spaces);
    r.x = new_indent;
    r.indent_x = new_indent;
    r.indent_delta += delta;
}

fn shouldAddOpenerIndent(r: *R, opener: *Opener) bool {
    return opener.indent_delta != r.indent_delta;
}

fn correctIndent(r: *R) !void {
    const orig_indent = r.x;
    var new_indent = orig_indent;
    var min_indent: i32 = 0;
    var max_indent = r.max_indent;
    if (peek(r.paren_stack.items, 0)) |id| {
        const opener = r.op(id);
        min_indent = opener.x + 1;
        max_indent = opener.max_child_indent;
        if (shouldAddOpenerIndent(r, opener)) new_indent += opener.indent_delta;
    }
    new_indent = clamp(new_indent, min_indent, max_indent);
    if (new_indent != orig_indent) try addIndent(r, new_indent - orig_indent);
}

fn onIndent(r: *R) Fail!void {
    r.indent_x = r.x;
    r.tracking_indent = false;
    if (r.quote_danger) return createError(r, .quote_danger);
    if (r.mode == .indent) {
        try correctParenTrail(r, r.x);
        if (peek(r.paren_stack.items, 0)) |id| {
            if (shouldAddOpenerIndent(r, r.op(id))) try addIndent(r, r.op(id).indent_delta);
        }
    } else if (r.mode == .paren) {
        try correctIndent(r);
    }
}

fn checkLeadingCloseParen(r: *R) Fail!void {
    if (r.cache(.leading_close_paren).* != null and r.paren_trail.line_no == r.line_no) {
        return createError(r, .leading_close_paren);
    }
}

fn onLeadingCloseParen(r: *R) Fail!void {
    if (r.mode == .indent) {
        if (!r.force_balance) {
            if (r.smart) return error.ExitToParenMode;
            if (r.cache(.leading_close_paren).* == null) _ = cacheErrorPos(r, .leading_close_paren);
        }
        r.skip_char = true;
    }
    if (r.mode == .paren) {
        if (!isValidCloseParen(r, r.ch)) {
            if (r.smart) r.skip_char = true else return createError(r, .unmatched_close_paren);
        } else if (isCursorLeftOf(r.cursor_x, r.cursor_line, r.x, r.line_no)) {
            resetParenTrail(r, r.line_no, r.x);
            try onIndent(r);
        } else {
            try appendParenTrail(r);
            r.skip_char = true;
        }
    }
}

fn onCommentLine(r: *R) !void {
    const n = r.paren_trail.openers.items.len;
    if (r.mode == .paren) {
        var i: usize = 0;
        while (i < n) : (i += 1) try r.paren_stack.append(r.a, peek(r.paren_trail.openers.items, i).?);
    }
    const opener_idx = getParentOpenerIndex(r, r.x);
    if (peek(r.paren_stack.items, opener_idx)) |id| {
        if (shouldAddOpenerIndent(r, r.op(id))) try addIndent(r, r.op(id).indent_delta);
    }
    if (r.mode == .paren) {
        var i: usize = 0;
        while (i < n) : (i += 1) _ = r.paren_stack.pop();
    }
}

fn checkIndent(r: *R) Fail!void {
    if (member(r.ch, r.close_paren_chars)) {
        try onLeadingCloseParen(r);
    } else if (member(r.ch, r.comment_chars)) {
        try onCommentLine(r);
        r.tracking_indent = false;
    } else if (!r.ch.is('\n') and !r.ch.is(' ') and !r.ch.is('\t')) {
        try onIndent(r);
    }
}

fn makeTabStop(r: *R, id: u32) TabStop {
    const o = r.op(id);
    return .{ .ch = o.ch, .x = o.x, .line_no = o.line_no, .arg_x = if (o.arg_x >= 0) o.arg_x else NULL };
}

fn setTabStops(r: *R) !void {
    const line = if (r.selection_start_line != NULL) r.selection_start_line else r.cursor_line;
    if (line != r.line_no) return;
    for (r.paren_stack.items) |id| try r.tab_stops.append(r.a, makeTabStop(r, id));
    if (r.mode == .paren) {
        var i = r.paren_trail.openers.items.len;
        while (i > 0) {
            i -= 1;
            try r.tab_stops.append(r.a, makeTabStop(r, r.paren_trail.openers.items[i]));
        }
    }
    const ts = r.tab_stops.items;
    var i: usize = 1;
    while (i < ts.len) : (i += 1) {
        if (ts[i - 1].arg_x != NULL and ts[i - 1].arg_x >= ts[i].x) ts[i - 1].arg_x = NULL;
    }
}

fn processChar(r: *R, orig_ch: Ch) Fail!void {
    r.ch = orig_ch;
    r.skip_char = false;
    handleChangeDelta(r);
    if (r.tracking_indent) try checkIndent(r);
    if (r.skip_char) r.ch = empty else try onChar(r);
    try commitChar(r, orig_ch);
}

fn processLine(r: *R, line_no: usize) Fail!void {
    initLine(r);
    var line: Line = .empty;
    try line.appendSlice(r.a, r.input_lines[line_no]);
    try r.lines.append(r.a, line);
    try setTabStops(r);
    for (r.input_lines[line_no], 0..) |c, x| {
        r.input_x = @intCast(x);
        try processChar(r, Ch.one(c));
    }
    try processChar(r, Ch.one('\n'));
    if (!r.force_balance) {
        try checkUnmatchedOutsideParenTrail(r);
        try checkLeadingCloseParen(r);
    }
    if (r.line_no == r.paren_trail.line_no) try finishNewParenTrail(r);
}

fn finalizeResult(r: *R) Fail!void {
    if (r.quote_danger) return createError(r, .quote_danger);
    if (r.is_in_str) return createError(r, .unclosed_quote);
    if (r.paren_stack.items.len != 0 and r.mode == .paren) return createError(r, .unclosed_paren);
    if (r.mode == .indent) {
        initLine(r);
        try onIndent(r);
    }
    r.success = true;
}

fn processText(a: Allocator, text: []const u8, o: Options, mode: Mode, smart: bool) !R {
    var r = try initialResult(a, text, o, mode, smart);
    run(&r) catch |e| switch (e) {
        error.ExitToParenMode => return processText(a, text, o, .paren, smart),
        error.Parinfer => r.success = false,
        error.OutOfMemory => return error.OutOfMemory,
    };
    return r;
}

fn run(r: *R) Fail!void {
    for (0..r.input_lines.len) |i| {
        r.input_line_no = @intCast(i);
        try processLine(r, i);
    }
    try finalizeResult(r);
}

fn joinLines(r: *R) ![]const u8 {
    const ending: []const u8 = if (std.mem.indexOfScalar(u8, r.orig_text, '\r') != null) "\r\n" else "\n";
    var out: std.ArrayList(u8) = .empty;
    for (r.lines.items, 0..) |line, i| {
        if (i > 0) try out.appendSlice(r.a, ending);
        for (line.items) |c| {
            var buf: [4]u8 = undefined;
            const n = std.unicode.utf8Encode(c, &buf) catch blk: {
                buf[0] = @truncate(c);
                break :blk 1;
            };
            try out.appendSlice(r.a, buf[0..n]);
        }
    }
    return out.items;
}

fn publicResult(r: *R) !Answer {
    if (r.success) {
        return .{ .text = try joinLines(r), .success = true, .cursor_x = r.cursor_x, .cursor_line = r.cursor_line, .tab_stops = r.tab_stops.items, .paren_trails = r.paren_trails.items };
    }
    if (r.partial_result) {
        return .{ .text = try joinLines(r), .success = false, .err = r.err, .cursor_x = r.cursor_x, .cursor_line = r.cursor_line, .paren_trails = r.paren_trails.items };
    }
    return .{ .text = r.orig_text, .success = false, .err = r.err, .cursor_x = r.orig_cursor_x, .cursor_line = r.orig_cursor_line };
}

/// Runs parinfer over text. Everything the answer points at lives in a,
/// so pass an arena and free it after reading the answer.
pub fn process(a: Allocator, text: []const u8, mode: Mode, o: Options) !Answer {
    var r = switch (mode) {
        .indent => try processText(a, text, o, .indent, false),
        .paren => try processText(a, text, o, .paren, false),
        .smart => try processText(a, text, o, .indent, o.selection_start_line == NULL),
    };
    return publicResult(&r);
}

test {
    _ = @import("parinfer_test.zig");
}
