//! Engine unit tests: key sequences and the text and cursor they leave,
//! each checked by hand against Neovim 0.12.
const std = @import("std");
const test_seed = @import("../core/test_seed.zig");
const headless = @import("../headless.zig");
const Editor = @import("../editor.zig").Editor;
const Lang = @import("../editor.zig").Lang;
const sys = @import("sys");
const engine = @import("engine.zig");
const jump = @import("jump.zig");
const ex = @import("ex.zig");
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

// Line numbers start off; :set changes the default for
// every buffer, :setlocal one buffer's, and name< returns it to the default.
test "line numbers: off by default, :set global, :setlocal per buffer" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.run(ed, &v, "a\nb\n", "");
    const a = ed.curSlot();
    const sign = ed.signWidth();
    try std.testing.expectEqual(sign, ed.gutter(a));
    try ex.run(&v, "setlocal number");
    try std.testing.expectEqual(sign + 4, ed.gutter(a));
    try std.testing.expect(!ed.opts.number);
    // Another buffer follows the global default, still off.
    const h2 = try ed.scratch("*other*", "x\n");
    const o = ed.slot(h2).?;
    try std.testing.expectEqual(sign, ed.gutter(o));
    try ex.run(&v, "set relativenumber");
    try std.testing.expect(ed.numbers(o).relative);
    try std.testing.expect(ed.numbers(a).relative);
    try ex.run(&v, "setlocal nornu");
    try std.testing.expect(!ed.numbers(a).relative and ed.numbers(a).number);
    try ex.run(&v, "setlocal number< rnu<");
    try std.testing.expectEqual(@as(?bool, null), a.number);
    try std.testing.expect(ed.numbers(a).relative and !ed.numbers(a).number);
    try ex.run(&v, "setl nu! | set nornu");
    try std.testing.expect(ed.numbers(a).number and !ed.numbers(o).number and !ed.numbers(o).relative);
}

// A new file saved under a name with no extension takes its language from
// its shebang; one with an extension keeps the extension's.
test ":w of a new script: the shebang names the language unless the name has an extension" {
    const t = std.testing;
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.runNamed(ed, &v, "draft.txt", "#!/usr/bin/env python3\nprint(1)\n", "");
    try t.expectEqual(Lang.text, ed.curSlot().lang);
    var dir = t.tmpDir(.{});
    defer dir.cleanup();
    var path_buf: [std.fs.max_path_bytes]u8 = undefined;
    const dpath = path_buf[0..try dir.dir.realPath(sys.io(), &path_buf)];
    var cmd: [std.fs.max_path_bytes + 8]u8 = undefined;
    try ex.run(&v, try std.fmt.bufPrint(&cmd, "w {s}/run", .{dpath}));
    try t.expectEqual(Lang.python, ed.curSlot().lang);
    try ex.run(&v, try std.fmt.bufPrint(&cmd, "w {s}/run.sh", .{dpath}));
    try t.expectEqual(Lang.sh, ed.curSlot().lang);
    // :e! reads the file again, and with it the shebang, unedited or not.
    try ex.run(&v, try std.fmt.bufPrint(&cmd, "e {s}/run", .{dpath}));
    try t.expectEqual(Lang.python, ed.curSlot().lang);
    try dir.dir.writeFile(sys.io(), .{ .sub_path = "run", .data = "#!/bin/bash\necho 1\n" });
    try ex.run(&v, "e!");
    try t.expectEqual(Lang.sh, ed.curSlot().lang);
}

// Typed into a script with no extension, the first line picks the language
// when the buffer is next drawn (sniffAgain); set-lang!'s choice stays.
test "a script's first line edited: its language read again, until something sets it" {
    const t = std.testing;
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.runNamed(ed, &v, "bin/run", "echo hi\n", "O#!/usr/bin/env bash<Esc>");
    const s = ed.curSlot();
    s.sniffAgain();
    try t.expectEqual(Lang.sh, s.lang);
    try feed(&v, "$ciwsnabb<Esc>");
    s.sniffAgain();
    try t.expectEqual(Lang.clojure, s.lang);
    try feed(&v, "jcc#!/usr/bin/env node<Esc>");
    s.sniffAgain();
    try t.expectEqual(Lang.clojure, s.lang);
    try feed(&v, "ggdd");
    s.sniffAgain();
    try t.expectEqual(Lang.js, s.lang);
    s.sniff = false; // as (set-lang! "org")
    s.lang = .org;
    try feed(&v, "ggO#!/bin/sh<Esc>");
    s.sniffAgain();
    try t.expectEqual(Lang.org, s.lang);
}

fn feed(v: *engine.Vim, ks: []const u8) !void {
    var list: std.ArrayList(@import("../keys.zig").Key) = .empty;
    defer list.deinit(gpa);
    try @import("../keys.zig").parseVim(ks, &list, gpa);
    for (list.items) |k| try v.feed(k, false, false);
}

// Soft wrap: off by default; with it on, bare j and k move by
// visual rows and keep their column on the row; an operator's j stays
// linewise; the text never changes.
test "wrap: j and k by visual rows, dj by lines" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.run(ed, &v, "the quick brown fox jumps\nend\n", "");
    try std.testing.expect(!ed.wraps(ed.curSlot()));
    ed.win().w = 10 + ed.gutter(ed.curSlot());
    try feed(&v, "5lj");
    try std.testing.expectEqual(@as(u64, 28), ed.win().cursor); // no wrap: line 2's last character
    try feed(&v, "gg0");
    try ex.run(&v, "setlocal wrap");
    try std.testing.expect(ed.wraps(ed.curSlot()) and !ed.opts.wrap);
    // Rows: "the quick " "brown fox " "jumps" "end".
    try feed(&v, "5lj");
    try std.testing.expectEqual(@as(u64, 15), ed.win().cursor);
    try feed(&v, "j");
    try std.testing.expectEqual(@as(u64, 24), ed.win().cursor); // the s of jumps
    try feed(&v, "j");
    try std.testing.expectEqual(@as(u64, 28), ed.win().cursor); // the d of end
    try feed(&v, "kk");
    try std.testing.expectEqual(@as(u64, 15), ed.win().cursor); // back on column 5
    try feed(&v, "5gk");
    try std.testing.expectEqual(@as(u64, 5), ed.win().cursor); // as far as the first row
    try feed(&v, "gk");
    try std.testing.expectEqual(@as(u64, 5), ed.win().cursor); // none above it
    try feed(&v, "G$k");
    try std.testing.expectEqual(@as(u64, 24), ed.win().cursor); // $ aims at each row's end
    try feed(&v, "ggdj");
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    try headless.json(ed, &v, &out);
    try std.testing.expectEqualStrings("{\"lines\":[\"\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}", out.items);
    try ex.run(&v, "setlocal wrap<");
    try std.testing.expect(!ed.wraps(ed.curSlot()));
}

// status, eob, glass and cursor (T426): on, on, off and on by default; :setlocal sets
// one buffer's, and without a status line the window's last row shows
// text, so L lands one line lower.
test "status, eob, glass, cursor: :setlocal per buffer, nostatus gives the window its last row" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.run(ed, &v, "1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n11\n12\n", "");
    const a = ed.curSlot();
    try std.testing.expect(ed.local(a, "status") and ed.local(a, "eob") and !ed.local(a, "glass") and ed.local(a, "cursor"));
    ed.win().h = 6;
    try std.testing.expectEqual(@as(u16, 5), ed.textRows(ed.win()));
    try feed(&v, "L");
    try std.testing.expectEqual(@as(u64, 8), ed.win().cursor); // line 5
    try ex.run(&v, "setlocal nostatus noeob glass nocursor");
    try std.testing.expect(!ed.local(a, "status") and !ed.local(a, "eob") and ed.local(a, "glass") and !ed.local(a, "cursor"));
    try std.testing.expect(ed.opts.status and ed.opts.eob and !ed.opts.glass and ed.opts.cursor);
    try std.testing.expectEqual(@as(u16, 6), ed.textRows(ed.win()));
    try feed(&v, "ggL");
    try std.testing.expectEqual(@as(u64, 10), ed.win().cursor); // line 6
    const h2 = try ed.scratch("*other*", "x\n");
    const o = ed.slot(h2).?;
    try std.testing.expect(ed.local(o, "status") and ed.local(o, "eob") and !ed.local(o, "glass"));
    try ex.run(&v, "setlocal status< eob< glass< cursor<");
    try std.testing.expect(ed.local(a, "status") and ed.local(a, "eob") and !ed.local(a, "glass") and ed.local(a, "cursor"));
    // echo: on by default; noecho is this buffer's only.
    try std.testing.expect(ed.local(a, "echo") and ed.local(o, "echo"));
    try ex.run(&v, "setlocal noecho");
    try std.testing.expect(!ed.local(a, "echo") and ed.local(o, "echo") and ed.opts.echo);
    // cursorline: on by default; nocursorline is this buffer's only (an input box, o7635).
    try std.testing.expect(ed.local(a, "cursorline") and ed.local(o, "cursorline"));
    try ex.run(&v, "setlocal nocul");
    try std.testing.expect(!ed.local(a, "cursorline") and ed.local(o, "cursorline") and ed.opts.cursorline);
    try ex.run(&v, "setlocal cursorline<");
    try std.testing.expect(ed.local(a, "cursorline"));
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

// s and S, as Doom's evil-avy-goto-char-2-below and -above: labels from
// avy-keys (a s d f ...) in buffer order, one candidate jumps at once.
test "s and S jump: normal, backward, operators, visual, escape, miss, case, newline, dot" {
    try check("xx ab ab ab\n", "sabs", "{\"lines\":[\"xx ab ab ab\"],\"line\":1,\"col\":6,\"mode\":\"normal\"}");
    try check("one two\n", "stw", "{\"lines\":[\"one two\"],\"line\":1,\"col\":4,\"mode\":\"normal\"}");
    try check("ab ab cd\n", "$Sabs", "{\"lines\":[\"ab ab cd\"],\"line\":1,\"col\":3,\"mode\":\"normal\"}");
    // Inclusive: d s takes the match's first character too; d S the cursor's.
    try check("abc xyz\n", "dsxy", "{\"lines\":[\"yz\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    try check("ab cd ef\n", "$dScd", "{\"lines\":[\"ab \"],\"line\":1,\"col\":2,\"mode\":\"normal\"}");
    try check("ab cd ef\n", "csefX<Esc>", "{\"lines\":[\"Xf\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    try check("one two three\n", "vsthd", "{\"lines\":[\"hree\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    // Escape ends the jump and the operator; a key that is no label waits.
    try check("ab ab\n", "dsab<Esc>x", "{\"lines\":[\"b ab\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    // In Visual mode the first Escape ends only the jump, as in Doom.
    try check("ab ab\n", "vsab<Esc>d", "{\"lines\":[\"b ab\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    try check("ab ab\n", "sabxs", "{\"lines\":[\"ab ab\"],\"line\":1,\"col\":3,\"mode\":\"normal\"}");
    // No match: nothing moves and the operator is dropped.
    try check("ab ab\n", "dsqqx", "{\"lines\":[\"b ab\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    // Case is ignored; RET is a newline; a count is ignored.
    try check("Ab AB\n", "lsab", "{\"lines\":[\"Ab AB\"],\"line\":1,\"col\":3,\"mode\":\"normal\"}");
    try check("ab\ncd\n", "jSb<CR>", "{\"lines\":[\"ab\",\"cd\"],\"line\":1,\"col\":1,\"mode\":\"normal\"}");
    try check("ab ab ab\n", "3sabd", "{\"lines\":[\"ab ab ab\"],\"line\":1,\"col\":6,\"mode\":\"normal\"}");
    // '.' repeats the change before the jump (x), not the jump's.
    try check("aXbXcX\n", "xdscX.", "{\"lines\":[\"\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
    // Vim's s and S stay as cl and cc.
    try check("abc\n", "clX<Esc>", "{\"lines\":[\"Xbc\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
}

test "property: a jump lands on the match its label names; d with it deletes through that match" {
    const seed = test_seed.get(252);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const alphabet = "ab xAB\t";
    const tabstops = [_]u8{ 2, 4, 8 };
    var line: [60]u8 = undefined;
    var zero_hits: usize = 0;
    var one_hits: usize = 0;
    var multi_hits: usize = 0;
    const trials = test_seed.scale(300);
    var trial: usize = 0;
    while (trial < trials) : (trial += 1) {
        const n = 2 + r.uintLessThan(usize, line.len - 2);
        for (line[0..n]) |*c| c.* = alphabet[r.uintLessThan(usize, alphabet.len)];
        var contents: [64]u8 = undefined;
        @memcpy(contents[0..n], line[0..n]);
        contents[n] = '\n';
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        ed.opts.tabstop = tabstops[r.uintLessThan(usize, tabstops.len)];
        ed.arrange();
        var v = engine.Vim{ .ed = ed };
        const start = r.uintLessThan(usize, n);
        const back = r.boolean();
        const del = r.boolean();
        const c1 = "abAB"[r.uintLessThan(usize, 4)];
        const c2 = "ab "[r.uintLessThan(usize, 3)];
        var ks: [16]u8 = undefined;
        // Count expected visible matches on the cursor's side.
        const max_col: u64 = ed.win().w -| ed.gutter(ed.curSlot());
        var match_count: usize = 0;
        var sole_target: usize = 0;
        var col: u64 = 0;
        for (0..n) |idx| {
            if (col < max_col and idx + 1 < n + 1 and std.ascii.toLower(contents[idx]) == std.ascii.toLower(c1) and std.ascii.toLower(contents[idx + 1]) == std.ascii.toLower(c2)) {
                if ((back and idx + 2 <= start) or (!back and idx >= start)) {
                    match_count += 1;
                    sole_target = idx;
                }
            }
            col += @import("../core/text.zig").drawCells(contents[idx], col, ed.opts.tabstop);
        }
        // Set up buffer, place cursor at start, then feed (d) s/S c1 c2 directly
        // (headless.run appends <Esc> when v.pending != .none, which would cancel .jump).
        const h = try ed.scratch("test.txt", contents[0 .. n + 1]);
        ed.show(h);
        ed.win().cursor = start;
        var kn: usize = 0;
        if (del) try v.feed('d', true, false);
        try v.feed(if (back) 'S' else 's', true, false);
        try v.feed(c1, true, false);
        try v.feed(c2, true, false);
        if (match_count == 0) {
            zero_hits += 1;
            try std.testing.expect(v.pending != .jump);
            try std.testing.expectEqual(@as(u64, start), ed.win().cursor);
            const b = ed.curBuf();
            const got = try @import("../core/text.zig").dupe(std.testing.allocator, b, 0, b.len());
            defer std.testing.allocator.free(got);
            try std.testing.expectEqualStrings(contents[0 .. n + 1], got);
            continue;
        }
        if (match_count == 1) {
            one_hits += 1;
            try std.testing.expect(v.pending != .jump);
            const b = ed.curBuf();
            if (!del) {
                try std.testing.expectEqual(@as(u64, sole_target), ed.win().cursor);
            } else {
                const a_pos = @min(start, sole_target);
                const z_pos = @max(start, sole_target) + 1;
                var want: std.ArrayList(u8) = .empty;
                defer want.deinit(std.testing.allocator);
                try want.appendSlice(std.testing.allocator, contents[0..a_pos]);
                try want.appendSlice(std.testing.allocator, contents[z_pos .. n + 1]);
                const got = try @import("../core/text.zig").dupe(std.testing.allocator, b, 0, b.len());
                defer std.testing.allocator.free(got);
                try std.testing.expectEqualStrings(want.items, got);
            }
            continue;
        }
        multi_hits += 1;
        try std.testing.expect(v.pending == .jump);
        const cands = v.jmp.cands.items;
        try std.testing.expectEqual(match_count, cands.len);
        const i = r.uintLessThan(usize, cands.len);
        const target = cands[i].pos;
        // The candidate is a real match on the cursor's side.
        try std.testing.expectEqual(std.ascii.toLower(c1), std.ascii.toLower(contents[target]));
        try std.testing.expectEqual(std.ascii.toLower(c2), std.ascii.toLower(contents[target + 1]));
        try std.testing.expect(if (back) target + 2 <= start else target >= start);
        const l = v.jmp.labels.items[i];
        for (l.k[0..l.n]) |x| {
            ks[kn] = jump.label_keys[x];
            kn += 1;
        }
        for (ks[0..kn]) |c| try v.feed(c, true, false);
        try std.testing.expect(v.pending != .jump);
        const b = ed.curBuf();
        if (!del) {
            try std.testing.expectEqual(target, ed.win().cursor);
            continue;
        }
        const a = @min(start, target);
        const z = @max(start, target) + 1;
        var want: std.ArrayList(u8) = .empty;
        defer want.deinit(std.testing.allocator);
        try want.appendSlice(std.testing.allocator, contents[0..a]);
        try want.appendSlice(std.testing.allocator, contents[z .. n + 1]);
        const got = try @import("../core/text.zig").dupe(std.testing.allocator, b, 0, b.len());
        defer std.testing.allocator.free(got);
        try std.testing.expectEqualStrings(want.items, got);
    }
    try std.testing.expect(zero_hits > 0 and one_hits > 0 and multi_hits > 0);
}

// The varv composer's box: split-below keeps the new window at the
// bottom, its height fixed as the screen resizes, and a close gives the
// rest back.
test "splitBelow: a fixed box under the window, through resizes and close" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const top = ed.cur;
    try ed.splitBelow(6);
    const box = ed.cur;
    try std.testing.expect(box != top);
    ed.arrange();
    // 24 rows, the last the command line: 17 above, 6 in the box.
    try std.testing.expectEqual(@as(u16, 0), ed.wins[top].y);
    try std.testing.expectEqual(@as(u16, 17), ed.wins[top].h);
    try std.testing.expectEqual(@as(u16, 17), ed.wins[box].y);
    try std.testing.expectEqual(@as(u16, 6), ed.wins[box].h);
    ed.rows = 60;
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 53), ed.wins[top].h);
    try std.testing.expectEqual(@as(u16, 6), ed.wins[box].h);
    try std.testing.expectEqual(@as(u16, 59), ed.wins[box].y + ed.wins[box].h);
    // A screen too small for both keeps two rows above.
    ed.rows = 7;
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 2), ed.wins[top].h);
    try std.testing.expectEqual(@as(u16, 4), ed.wins[box].h);
    // A plain split above the box halves only the window it splits.
    ed.rows = 24;
    ed.cur = top;
    try ed.split(.rows);
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 6), ed.wins[box].h);
    try std.testing.expectEqual(@as(u16, 17), ed.wins[ed.cur].h + ed.wins[top].h);
    try std.testing.expect(ed.closeWindow());
    ed.cur = box;
    try std.testing.expect(ed.closeWindow());
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 23), ed.wins[ed.cur].h);
}

// varv's thread list: split-above keeps the new window on top, its
// height fixed as the screen resizes, and the composer's box split from
// the window below leaves it alone.
test "splitAbove: a fixed list over the window, through resizes, a box and close" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const below = ed.cur;
    try ed.splitAbove(10);
    const list = ed.cur;
    try std.testing.expect(list != below);
    ed.arrange();
    // 24 rows, the last the command line: 10 for the list, 13 below.
    try std.testing.expectEqual(@as(u16, 0), ed.wins[list].y);
    try std.testing.expectEqual(@as(u16, 10), ed.wins[list].h);
    try std.testing.expectEqual(@as(u16, 10), ed.wins[below].y);
    try std.testing.expectEqual(@as(u16, 13), ed.wins[below].h);
    ed.rows = 60;
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 10), ed.wins[list].h);
    try std.testing.expectEqual(@as(u16, 49), ed.wins[below].h);
    // A screen too small for both keeps two rows below.
    ed.rows = 7;
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 4), ed.wins[list].h);
    try std.testing.expectEqual(@as(u16, 2), ed.wins[below].h);
    // The composer's box under the window below: the list keeps its rows.
    ed.rows = 24;
    ed.cur = below;
    try ed.splitBelow(6);
    const box = ed.cur;
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 10), ed.wins[list].h);
    try std.testing.expectEqual(@as(u16, 7), ed.wins[below].h);
    try std.testing.expectEqual(@as(u16, 6), ed.wins[box].h);
    try std.testing.expect(ed.closeWindow());
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 10), ed.wins[list].h);
    try std.testing.expectEqual(@as(u16, 13), ed.wins[below].h);
    ed.cur = list;
    try std.testing.expect(ed.closeWindow());
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 23), ed.wins[ed.cur].h);
}

// A file tree's sidebar: split-left-edge puts the new window at the
// screen's left edge, the full height and its width fixed as the screen
// resizes, beside the split there was; a close gives the columns back.
test "splitLeftEdge: a fixed sidebar beside every window, through resizes and close" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const main = ed.cur;
    try ed.split(.cols);
    const other = ed.cur;
    try ed.splitLeftEdge(30);
    const tree = ed.cur;
    try std.testing.expect(tree != main and tree != other);
    ed.arrange();
    // 80 columns: 30 for the tree, one for its separator, 49 for the pair.
    try std.testing.expectEqual(@as(u16, 0), ed.wins[tree].x);
    try std.testing.expectEqual(@as(u16, 30), ed.wins[tree].w);
    try std.testing.expectEqual(@as(u16, 23), ed.wins[tree].h);
    try std.testing.expectEqual(@as(u16, 31), ed.wins[other].x);
    try std.testing.expectEqual(@as(u16, 80), ed.wins[main].x + ed.wins[main].w);
    ed.cols = 120;
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 30), ed.wins[tree].w);
    try std.testing.expectEqual(@as(u16, 120), ed.wins[main].x + ed.wins[main].w);
    // h from the window beside it lands in the tree.
    ed.cur = other;
    try std.testing.expectEqual(@as(?u16, tree), ed.neighbour(.left));
    ed.cur = tree;
    try std.testing.expect(ed.closeWindow());
    ed.arrange();
    try std.testing.expectEqual(@as(u16, 0), ed.wins[other].x);
    try std.testing.expectEqual(@as(u16, 120), ed.wins[main].x + ed.wins[main].w);
    try std.testing.expectEqual(@as(usize, 2), ed.windowCount());
}

// A view drawn afresh drops its undo history: u has nowhere to go.
test "forgetHistory: the text now is the only version, and clean" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    const b = ed.curBuf();
    try b.insert(0, "one\n");
    try b.commit();
    try b.insert(0, "two\n");
    try b.commit();
    try std.testing.expect(b.dirty());
    try b.forgetHistory();
    try std.testing.expect(!b.dirty());
    try std.testing.expectEqual(@as(?@import("../core/buffer.zig").Buffer.Step, null), try b.undo());
    try std.testing.expectEqual(@as(u64, 8), b.len());
}

test "ex substitute and global" {
    try check("foo bar foo\nfoo\n", ":%s/foo/x/g<CR>", "{\"lines\":[\"x bar x\",\"x\"],\"line\":2,\"col\":0,\"mode\":\"normal\"}");
    try check("a1\nb\na2\n", ":g/a/d<CR>", "{\"lines\":[\"b\"],\"line\":1,\"col\":0,\"mode\":\"normal\"}");
}

// Visual p over a line's last word puts the text there, not on the next
// line (Neovim: "one one").
test "visual p at a line's end stays on the line" {
    try check("one two\nthree\n", "yiwwviwp", "{\"lines\":[\"one one\",\"three\"],\"line\":1,\"col\":6,\"mode\":\"normal\"}");
}

// A bracketed paste (Cmd+V) in Normal mode puts its text as p would put
// the same text from the clipboard: a trailing newline makes it lines.
test "a bracketed paste in Normal mode is p of its text" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.run(ed, &v, "ab\ncd\n", "");
    try v.pasteNormal("X");
    try v.pasteNormal("L\n");
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    try headless.json(ed, &v, &out);
    try std.testing.expectEqualStrings("{\"lines\":[\"aXb\",\"L\",\"cd\"],\"line\":2,\"col\":0,\"mode\":\"normal\"}", out.items);
    // Dropped while an operator waits.
    try feed(&v, "d");
    try v.pasteNormal("Y");
    try feed(&v, "<Esc>");
    out.clearRetainingCapacity();
    try headless.json(ed, &v, &out);
    try std.testing.expectEqualStrings("{\"lines\":[\"aXb\",\"L\",\"cd\"],\"line\":2,\"col\":0,\"mode\":\"normal\"}", out.items);
}

// A named command whose name starts with s, g or v and goes on with - reaches
// the config's commands as itself, not :s, :g or :v with a letter delimiter
// (T342: :varv-router ran as :v with the delimiter a).
test "ex: :varv-router and :segel-x are named commands, not :v or :s" {
    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    var v = engine.Vim{ .ed = ed };
    try headless.run(ed, &v, "varv\nkeep\n", "");
    for ([_][]const u8{ "varv-router", "segel-reload", "gone-x" }) |name| {
        ed.has_request = false;
        try ex.run(&v, name);
        try std.testing.expect(ed.has_request);
        var want: std.ArrayList(u8) = .empty;
        defer want.deinit(gpa);
        try want.appendSlice(gpa, "ex ");
        try want.appendSlice(gpa, name);
        try std.testing.expectEqualStrings(want.items, ed.request.items);
    }
    // :s/x/y/ still substitutes.
    try ex.run(&v, "s/varv/varv2/");
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    try headless.json(ed, &v, &out);
    try std.testing.expect(std.mem.indexOf(u8, out.items, "varv2") != null);
}
