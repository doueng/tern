//! The headless driver: open a file, run keys in Vim notation, print the
//! lines and the cursor as JSON. The Neovim differential test (test/nvim)
//! and Quint trace replay call it; nothing is drawn.
const std = @import("std");
const sys = @import("sys.zig");
const keys = @import("keys.zig");
const text = @import("core/text.zig");
const Editor = @import("editor.zig").Editor;
const engine = @import("vim/engine.zig");
const lisp = @import("lisp/lisp.zig");

const gpa = std.heap.page_allocator;

pub const Result = struct { lines: [][]u8, line: u64, col: u64, mode: engine.Mode };

/// Runs keys over contents; the editor is fresh each time.
pub fn run(ed: *Editor, v: *engine.Vim, contents: []const u8, key_text: []const u8) !void {
    return runNamed(ed, v, "test.txt", contents, key_text);
}

/// As run, in a buffer named name (its extension picks the language).
pub fn runNamed(ed: *Editor, v: *engine.Vim, name: []const u8, contents: []const u8, key_text: []const u8) !void {
    const h = try ed.scratch(name, contents);
    ed.show(h);
    ed.win().cursor = 0;
    var ks: std.ArrayList(keys.Key) = .empty;
    defer ks.deinit(gpa);
    try keys.parseVim(key_text, &ks, gpa);
    // Typed keys come one at a time; what a macro or '.' queues runs
    // before the next, and a failure drops the rest of the queue only.
    var guard: usize = 0;
    for (ks.items) |k| {
        try v.feed(k, true, false);
        while (ed.nextQueued()) |q| : (guard += 1) {
            if (guard > 1_000_000) return error.Runaway;
            try v.feed(q.key, false, q.dot);
            if (ed.quit) break;
        }
        if (ed.quit) break;
    }
    // As Neovim's feedkeys with x (and :normal): an unfinished Insert,
    // command line or Visual mode ends as if Esc were typed.
    if (v.mode != .normal) try v.feed(keys.esc, true, false);
    if (v.mode != .normal) try v.feed(keys.esc, true, false);
    if (v.pending != .none or v.op != .none) try v.feed(keys.esc, true, false);
}

fn writeJsonString(out: *std.ArrayList(u8), s: []const u8) !void {
    try out.append(gpa, '"');
    for (s) |c| switch (c) {
        '"' => try out.appendSlice(gpa, "\\\""),
        '\\' => try out.appendSlice(gpa, "\\\\"),
        '\n' => try out.appendSlice(gpa, "\\n"),
        '\t' => try out.appendSlice(gpa, "\\t"),
        0...8, 11, 12, 14...31, 127 => {
            var nb: [8]u8 = undefined;
            try out.appendSlice(gpa, std.fmt.bufPrint(&nb, "\\u{x:0>4}", .{c}) catch "");
        },
        else => try out.append(gpa, c),
    };
    try out.append(gpa, '"');
}

/// {"lines": [...], "line": L, "col": C, "mode": M} with line from 1
/// and col a byte index from 0, as nvim_win_get_cursor.
pub fn json(ed: *Editor, v: *engine.Vim, out: *std.ArrayList(u8)) !void {
    const b = ed.curBuf();
    try out.appendSlice(gpa, "{\"lines\":[");
    var l: u64 = 0;
    const n = text.lines(b);
    while (l < n) : (l += 1) {
        if (l > 0) try out.append(gpa, ',');
        const s = try text.dupe(gpa, b, text.start(b, l), text.nul(b, l));
        defer gpa.free(s);
        try writeJsonString(out, s);
    }
    const c = ed.win().cursor;
    const line = text.lineOf(b, c);
    var nb: [96]u8 = undefined;
    try out.appendSlice(gpa, std.fmt.bufPrint(&nb, "],\"line\":{d},\"col\":{d},\"mode\":\"{s}\"}}", .{ line + 1, c - text.start(b, line), @tagName(v.mode) }) catch "");
}

/// Reads cases from stdin, one JSON object a line {"text":..,"keys":..},
/// and prints one result a line: the batch form test/nvim uses, so a
/// thousand cases cost one process.
pub fn batch(opts_cmd: []const u8) !void {
    const stdin = std.Io.File.stdin();
    const data = try sys.readToEndAlloc(stdin, gpa, 1 << 30);
    defer gpa.free(data);
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    var it = std.mem.splitScalar(u8, data, '\n');
    while (it.next()) |line| {
        if (line.len == 0) continue;
        const parsed = std.json.parseFromSlice(struct { text: []const u8, keys: []const u8 }, gpa, line, .{ .ignore_unknown_fields = true }) catch {
            try out.appendSlice(gpa, "{\"error\":\"bad case\"}\n");
            continue;
        };
        defer parsed.deinit();
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        ed.rows = 24;
        ed.cols = 80;
        ed.arrange();
        var v = engine.Vim{ .ed = ed };
        lisp.install(&v);
        ed.opts.parinfer = false;
        if (opts_cmd.len > 0) try @import("vim/ex.zig").run(&v, opts_cmd);
        run(ed, &v, parsed.value.text, parsed.value.keys) catch |e| {
            var nb: [128]u8 = undefined;
            try out.appendSlice(gpa, std.fmt.bufPrint(&nb, "{{\"error\":\"{s}\"}}\n", .{@errorName(e)}) catch "");
            continue;
        };
        try json(ed, &v, &out);
        try out.append(gpa, '\n');
        if (out.items.len > 1 << 20) {
            try std.Io.File.stdout().writeStreamingAll(sys.io(), out.items);
            out.clearRetainingCapacity();
        }
    }
    try std.Io.File.stdout().writeStreamingAll(sys.io(), out.items);
}
