//! parinfer.js's own cases (src/lisp/cases, copied from parinfer.js 3.13,
//! MIT), checked the way its test.js does: text, success, cursor, the
//! error's name and position, tab stops and paren trails, then the
//! idempotence and cross-mode checks.
const std = @import("std");
const sys = @import("sys");
const parinfer = @import("parinfer.zig");
const NULL = parinfer.NULL;

const JChange = struct { lineNo: i32, x: i32, oldText: []const u8, newText: []const u8 };
const JOptions = struct {
    cursorX: ?i32 = null,
    cursorLine: ?i32 = null,
    prevCursorX: ?i32 = null,
    prevCursorLine: ?i32 = null,
    selectionStartLine: ?i32 = null,
    changes: ?[]const JChange = null,
    commentChars: ?std.json.Value = null,
    openParenChars: ?std.json.Value = null,
    closeParenChars: ?std.json.Value = null,
    forceBalance: ?bool = null,
    partialResult: ?bool = null,
};
const JError = struct { name: []const u8, lineNo: i32, x: i32 };
const JTab = struct { ch: []const u8, x: i32, lineNo: i32, argX: ?i32 = null };
const JTrail = struct { lineNo: i32, startX: i32, endX: i32 };
const JResult = struct {
    text: []const u8,
    success: bool,
    cursorX: ?i32 = null,
    cursorLine: ?i32 = null,
    @"error": ?JError = null,
    tabStops: ?[]const JTab = null,
    parenTrails: ?[]const JTrail = null,
};
const JCase = struct { text: []const u8, options: JOptions, result: JResult, id: i32 };

fn chars(a: std.mem.Allocator, v: ?std.json.Value, default: []const u21) ![]const u21 {
    const val = v orelse return default;
    var out: std.ArrayList(u21) = .empty;
    switch (val) {
        .string => |s| try out.append(a, s[0]),
        .array => |arr| for (arr.items) |x| try out.append(a, x.string[0]),
        else => return default,
    }
    return out.items;
}

fn options(a: std.mem.Allocator, o: JOptions) !parinfer.Options {
    var changes: std.ArrayList(parinfer.Change) = .empty;
    if (o.changes) |cs| for (cs) |c| try changes.append(a, .{ .line_no = c.lineNo, .x = c.x, .old_text = c.oldText, .new_text = c.newText });
    const d: parinfer.Options = .{};
    return .{
        .cursor_x = o.cursorX orelse NULL,
        .cursor_line = o.cursorLine orelse NULL,
        .prev_cursor_x = o.prevCursorX orelse NULL,
        .prev_cursor_line = o.prevCursorLine orelse NULL,
        .selection_start_line = o.selectionStartLine orelse NULL,
        .changes = changes.items,
        .force_balance = o.forceBalance orelse false,
        .partial_result = o.partialResult orelse false,
        .comment_chars = try chars(a, o.commentChars, d.comment_chars),
        .open_paren_chars = try chars(a, o.openParenChars, d.open_paren_chars),
        .close_paren_chars = try chars(a, o.closeParenChars, d.close_paren_chars),
    };
}

fn opt(x: i32) ?i32 {
    return if (x == NULL) null else x;
}

/// Compares an answer with an expected one; returns a reason or null.
fn differ(got: parinfer.Answer, want: JResult) ?[]const u8 {
    if (!std.mem.eql(u8, got.text, want.text)) return "text";
    if (got.success != want.success) return "success";
    if (!std.meta.eql(opt(got.cursor_x), want.cursorX)) return "cursorX";
    if (!std.meta.eql(opt(got.cursor_line), want.cursorLine)) return "cursorLine";
    if ((got.err == null) != (want.@"error" == null)) return "error presence";
    if (got.err) |e| {
        const w = want.@"error".?;
        if (!std.mem.eql(u8, e.name.str(), w.name)) return "error name";
        if (e.line_no != w.lineNo) return "error lineNo";
        if (e.x != w.x) return "error x";
    }
    if (want.tabStops) |ts| {
        if (got.tab_stops.len != ts.len) return "tabStops length";
        for (ts, got.tab_stops) |w, g| {
            if (w.lineNo != g.line_no or w.x != g.x or w.ch[0] != g.ch) return "tabStop";
            if (!std.meta.eql(w.argX, opt(g.arg_x))) return "tabStop argX";
        }
    }
    if (want.parenTrails) |pts| {
        const g = got.paren_trails orelse return "parenTrails missing";
        if (g.len != pts.len) return "parenTrails length";
        for (pts, g) |w, x| if (w.lineNo != x.line_no or w.startX != x.start_x or w.endX != x.end_x) return "parenTrail";
    }
    return null;
}

fn asResult(g: parinfer.Answer) JResult {
    return .{ .text = g.text, .success = g.success, .cursorX = opt(g.cursor_x), .cursorLine = opt(g.cursor_line) };
}

fn runFile(comptime file: []const u8, mode: parinfer.Mode) !void {
    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const cases = try std.json.parseFromSliceLeaky([]const JCase, a, @embedFile(file), .{ .ignore_unknown_fields = true });
    var failed: usize = 0;
    for (cases) |c| {
        const o = try options(a, c.options);
        const got = try parinfer.process(a, c.text, mode, o);
        if (differ(got, c.result)) |why| {
            failed += 1;
            std.debug.print("parinfer {s} case {d}: {s}\n  got  {s}\n  want {s}\n", .{ @tagName(mode), c.id, why, got.text, c.result.text });
            continue;
        }
        if (c.result.@"error" != null or c.result.tabStops != null or c.result.parenTrails != null or o.changes.len != 0) continue;
        var o2 = o;
        o2.cursor_x = got.cursor_x;
        o2.cursor_line = got.cursor_line;
        const again = try parinfer.process(a, got.text, mode, o2);
        if (differ(again, asResult(got))) |why| {
            failed += 1;
            std.debug.print("parinfer {s} case {d}: idempotence {s}\n", .{ @tagName(mode), c.id, why });
        }
        if (c.result.cursorX == null) {
            const cross_mode: parinfer.Mode = switch (mode) {
                .indent => .paren,
                .paren => .indent,
                .smart => .paren,
            };
            const cross = try parinfer.process(a, got.text, cross_mode, o);
            if (differ(cross, asResult(got))) |why| {
                failed += 1;
                std.debug.print("parinfer {s} case {d}: cross-mode ({s}) {s}\n", .{ @tagName(mode), c.id, @tagName(cross_mode), why });
            }
        }
    }
    if (sys.getenv("PARINFER_VERBOSE") != null) std.debug.print("parinfer {s}: {d} cases, {d} failed\n", .{ @tagName(mode), cases.len, failed });
    try std.testing.expectEqual(@as(usize, 0), failed);
}

test "parinfer indent mode" {
    try runFile("cases/indent-mode.json", .indent);
}
test "parinfer paren mode" {
    try runFile("cases/paren-mode.json", .paren);
}
test "parinfer smart mode" {
    try runFile("cases/smart-mode.json", .smart);
}
