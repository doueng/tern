//! Engine unit tests: key sequences and the text and cursor they leave,
//! each checked by hand against Neovim 0.12.
const std = @import("std");
const headless = @import("../headless.zig");
const Editor = @import("../editor.zig").Editor;
const engine = @import("engine.zig");
const gpa = std.heap.page_allocator;

fn check(contents: []const u8, ks: []const u8, want: []const u8) !void {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.run(ed, &v, contents, ks);
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    try headless.json(ed, &v, &out);
    try std.testing.expectEqualStrings(want, out.items);
}

test "dw, cw, dd, p" {
    try check("one two three\n", "dw", "{\"lines\":[\"two three\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    try check("one two three\n", "wcwX<Esc>", "{\"lines\":[\"one X three\"],\"line\":1,\"col\":4,\"mode\":\"normal\"}");
    try check("a\nb\nc\n", "ddp", "{\"lines\":[\"b\",\"a\",\"c\"],\"line\":2,\"col\":0,\"mode\":\"normal\"}");
    try check("a\nb\nc\n", "Gdd", "{\"lines\":[\"a\",\"b\"],\"line\":2,\"col\":0,\"mode\":\"normal\"}");
}

test "undo, redo, dot, counts, macros" {
    try check("abc\n", "xxu", "{\"lines\":[\"bc\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    try check("a b c d\n", "dw..", "{\"lines\":[\"d\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    try check("x\n", "3ia<Esc>", "{\"lines\":[\"aaax\"],\"line\":1,\"col\":2,\"mode\":\"normal\"}");
    try check("1\n2\n3\n", "qaA!<Esc>jq2@a", "{\"lines\":[\"1!\",\"2!\",\"3!\"],\"line\":3,\"col\":1,\"mode\":\"normal\"}");
}

test "ex substitute and global" {
    try check("foo bar foo\nfoo\n", ":%s/foo/x/g<CR>", "{\"lines\":[\"x bar x\",\"x\"],\"line\":2,\"col\":0,\"mode\":\"normal\"}");
    try check("a1\nb\na2\n", ":g/a/d<CR>", "{\"lines\":[\"b\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
}
