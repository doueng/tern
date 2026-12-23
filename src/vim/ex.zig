//! Ex commands: ranges, :s, :g, :normal, :set, files, buffers and
//! windows. A command the core does not know goes to config as a
//! request (Editor.request), so modules add their own.
const std = @import("std");
const sys = @import("sys");
const keys = @import("../keys.zig");
const text = @import("../core/text.zig");
const Buffer = @import("../core/buffer.zig").Buffer;
const ed_mod = @import("../editor.zig");
const Editor = ed_mod.Editor;
const engine = @import("engine.zig");
const Vim = engine.Vim;
const search = @import("search.zig");
const lisp = @import("../lisp/lisp.zig");

const gpa = std.heap.page_allocator;

const Range = struct { l1: u64, l2: u64, given: bool, two: bool };

const P = struct {
    s: []const u8,
    i: usize = 0,
    fn peek(p: *P) u8 {
        return if (p.i < p.s.len) p.s[p.i] else 0;
    }
    fn skipWhite(p: *P) void {
        while (p.i < p.s.len and (p.s[p.i] == ' ' or p.s[p.i] == '\t')) p.i += 1;
    }
    fn number(p: *P) ?u64 {
        const st = p.i;
        while (p.i < p.s.len and std.ascii.isDigit(p.s[p.i])) p.i += 1;
        if (p.i == st) return null;
        return std.fmt.parseInt(u64, p.s[st..p.i], 10) catch null;
    }
    fn rest(p: *P) []const u8 {
        return std.mem.trim(u8, p.s[p.i..], " \t");
    }
};

/// One address, as a line number from 0; null when there is none.
fn address(v: *Vim, p: *P, cur_line: u64) !?u64 {
    const b = v.buf();
    const last = text.lastLine(b);
    p.skipWhite();
    var base: ?i64 = null;
    const c = p.peek();
    if (std.ascii.isDigit(c)) {
        const n = p.number().?;
        base = @as(i64, @intCast(n)) - 1;
    } else if (c == '.') {
        p.i += 1;
        base = @intCast(cur_line);
    } else if (c == '$') {
        p.i += 1;
        base = @intCast(last);
    } else if (c == '\'' and p.i + 1 < p.s.len) {
        const m = p.s[p.i + 1];
        p.i += 2;
        const pos: u64 = switch (m) {
            '<' => blk: {
                if (!v.last_vis.set) return error.MarkNotSet;
                break :blk @min(v.last_vis.anchor, v.last_vis.cursor);
            },
            '>' => blk: {
                if (!v.last_vis.set) return error.MarkNotSet;
                break :blk @max(v.last_vis.anchor, v.last_vis.cursor);
            },
            'a'...'z' => blk: {
                const mk = b.marks[m - 'a'];
                if (!mk.set) return error.MarkNotSet;
                break :blk mk.pos;
            },
            else => return error.MarkNotSet,
        };
        base = @intCast(text.lineOf(b, @min(pos, b.len())));
    } else if (c == '/' or c == '?') {
        const delim = c;
        p.i += 1;
        const st = p.i;
        while (p.i < p.s.len and p.s[p.i] != delim) : (p.i += 1) {
            if (p.s[p.i] == '\\') p.i += 1;
        }
        const pat = p.s[st..@min(p.i, p.s.len)];
        if (p.i < p.s.len) p.i += 1;
        if (pat.len > 0) v.setSearch(pat, delim == '?');
        const from = if (delim == '/') text.nul(b, cur_line) else text.start(b, cur_line);
        const m = (try v.searchFrom(v.ed.search[0..v.ed.search_len], from, delim == '?', 1)) orelse return error.PatternNotFound;
        base = @intCast(text.lineOf(b, m));
    }
    // Offsets: +N -N + -.
    while (true) {
        p.skipWhite();
        const o = p.peek();
        if (o != '+' and o != '-') break;
        p.i += 1;
        const n: i64 = @intCast(p.number() orelse 1);
        if (base == null) base = @intCast(cur_line);
        base = if (o == '+') base.? + n else base.? - n;
    }
    const bv = base orelse return null;
    if (bv < 0) return 0;
    return @intCast(bv);
}

fn range(v: *Vim, p: *P) !Range {
    const b = v.buf();
    const cur_line = text.lineOf(b, v.ed.win().cursor);
    p.skipWhite();
    if (p.peek() == '%') {
        p.i += 1;
        return .{ .l1 = 0, .l2 = text.lastLine(b), .given = true, .two = true };
    }
    const a = try address(v, p, cur_line);
    p.skipWhite();
    if (p.peek() == ',' or p.peek() == ';') {
        const sep = p.peek();
        p.i += 1;
        const base_line = if (sep == ';') (a orelse cur_line) else cur_line;
        const z = (try address(v, p, base_line)) orelse cur_line;
        const l1 = a orelse cur_line;
        return .{ .l1 = @min(l1, z), .l2 = @max(l1, z), .given = true, .two = true };
    }
    if (a) |l| return .{ .l1 = l, .l2 = l, .given = true, .two = false };
    return .{ .l1 = cur_line, .l2 = cur_line, .given = false, .two = false };
}

const Cmd = struct { name: []const u8, min: usize };
/// Commands and the shortest abbreviation Vim accepts.
const cmds = [_]Cmd{
    .{ .name = "write", .min = 1 },      .{ .name = "quit", .min = 1 },      .{ .name = "wq", .min = 2 },      .{ .name = "xit", .min = 1 },
    .{ .name = "exit", .min = 3 },       .{ .name = "qall", .min = 2 },      .{ .name = "wall", .min = 2 },    .{ .name = "wqall", .min = 3 },
    .{ .name = "xall", .min = 2 },       .{ .name = "edit", .min = 1 },      .{ .name = "enew", .min = 3 },    .{ .name = "buffer", .min = 1 },
    .{ .name = "bnext", .min = 2 },      .{ .name = "bprevious", .min = 2 }, .{ .name = "bdelete", .min = 2 }, .{ .name = "buffers", .min = 7 },
    .{ .name = "ls", .min = 2 },         .{ .name = "files", .min = 5 },     .{ .name = "split", .min = 2 },   .{ .name = "vsplit", .min = 2 },
    .{ .name = "new", .min = 3 },        .{ .name = "vnew", .min = 3 },      .{ .name = "only", .min = 2 },    .{ .name = "close", .min = 3 },
    .{ .name = "substitute", .min = 1 }, .{ .name = "global", .min = 1 },    .{ .name = "vglobal", .min = 1 }, .{ .name = "delete", .min = 1 },
    .{ .name = "yank", .min = 1 },       .{ .name = "move", .min = 1 },      .{ .name = "copy", .min = 2 },    .{ .name = "t", .min = 1 },
    .{ .name = "join", .min = 1 },       .{ .name = "normal", .min = 4 },    .{ .name = "set", .min = 2 },     .{ .name = "setlocal", .min = 4 },
    .{ .name = "nohlsearch", .min = 3 }, .{ .name = "sort", .min = 3 },      .{ .name = "read", .min = 1 },    .{ .name = "undo", .min = 1 },
    .{ .name = "redo", .min = 3 },       .{ .name = "cd", .min = 2 },        .{ .name = "pwd", .min = 2 },     .{ .name = "registers", .min = 3 },
    .{ .name = "display", .min = 2 },    .{ .name = "marks", .min = 5 },     .{ .name = "saveas", .min = 3 },  .{ .name = "update", .min = 2 },
    .{ .name = "put", .min = 2 },        .{ .name = ">", .min = 1 },         .{ .name = "<", .min = 1 },       .{ .name = "&", .min = 1 },
    .{ .name = "&&", .min = 2 },         .{ .name = "k", .min = 1 },         .{ .name = "mark", .min = 2 },    .{ .name = "retab", .min = 3 },
    .{ .name = "left", .min = 2 },
};

fn lookup(name: []const u8) ?[]const u8 {
    if (name.len == 0) return null;
    for (cmds) |c| {
        if (name.len >= c.min and name.len <= c.name.len and std.mem.startsWith(u8, c.name, name)) return c.name;
    }
    return null;
}

/// Runs one command line (several when separated by |).
pub fn run(v: *Vim, line_: []const u8) anyerror!void {
    var line = std.mem.trimStart(u8, line_, " \t:");
    if (line.len == 0) return;
    // A bar ends a command, except within :g, :normal and a pattern.
    if (!startsWithAny(line, &.{ "g/", "g!", "v/", "global", "norm", "s/" })) {
        if (std.mem.indexOf(u8, line, "|")) |bar| {
            if (bar > 0 and line[bar - 1] != '\\') {
                try run(v, line[0..bar]);
                return run(v, line[bar + 1 ..]);
            }
        }
    }
    runOne(v, line) catch |e| switch (e) {
        error.MarkNotSet => v.ed.errorMsg("E20: Mark not set", .{}),
        error.PatternNotFound => v.ed.errorMsg("E486: Pattern not found", .{}),
        error.FileNotFound => v.ed.errorMsg("E484: Can't open file", .{}),
        error.AccessDenied => v.ed.errorMsg("E212: Can't open file for writing", .{}),
        error.NoFileName => v.ed.errorMsg("E32: No file name", .{}),
        error.FileTooBig => v.ed.errorMsg("File too big (over 4 GB)", .{}),
        else => return e,
    };
    line = line;
}

fn leaveInsert(v: *Vim) void {
    if (v.mode == .insert or v.mode == .replace) v.feed(keys.esc, true, false) catch {};
}

fn startsWithAny(s: []const u8, ps: []const []const u8) bool {
    for (ps) |p| if (std.mem.startsWith(u8, s, p)) return true;
    return false;
}

fn runOne(v: *Vim, line: []const u8) !void {
    const ed = v.ed;
    var p = P{ .s = line };
    const r = try range(v, &p);
    p.skipWhite();
    const b = v.buf();
    // A bare range: go to its last line.
    if (p.i >= line.len) {
        if (!r.given) return;
        v.pushJump();
        const l = @min(r.l2, text.lastLine(b));
        ed.win().cursor = if (v.startofline) text.firstNonBlank(b, l) else text.atColumn(b, l, ed.win().curswant, ed.opts.tabstop, false);
        return;
    }
    const name_start = p.i;
    if (std.ascii.isAlphabetic(p.peek())) {
        while (p.i < line.len and std.ascii.isAlphabetic(line[p.i])) p.i += 1;
        // :s, :g and friends take a delimiter right after the name.
    } else {
        p.i += 1;
        if (p.i < line.len and line[p.i] == '&' and line[name_start] == '&') p.i += 1;
    }
    if (lisp.byName(std.mem.trim(u8, line[name_start..], " \t"))) |c| return lisp.run(v, c);
    var name = line[name_start..p.i];
    // :s/x/y/ and :g/x/ parse as s and g. A name that goes on with - is a
    // named command, such as :varv-router or :segel-reload, not :v
    // with the delimiter a.
    const named = p.i < line.len and line[p.i] == '-';
    if (!named and name.len > 1 and (name[0] == 's' or name[0] == 'g' or name[0] == 'v') and lookup(name) == null) {
        p.i = name_start + 1;
        name = name[0..1];
    }
    var bang = false;
    if (p.peek() == '!') {
        bang = true;
        p.i += 1;
    }
    const arg = p.rest();
    const full = lookup(name) orelse {
        // Unknown: config's (Editor.request "ex <line>").
        var rq: std.ArrayList(u8) = .empty;
        defer rq.deinit(gpa);
        try rq.appendSlice(gpa, "ex ");
        try rq.appendSlice(gpa, line);
        try v.request(rq.items);
        return;
    };
    const eql = std.mem.eql;
    if (eql(u8, full, "write") or eql(u8, full, "update")) {
        if (eql(u8, full, "update") and !b.dirty()) return;
        if (r.given and arg.len > 0) {
            const s = text.start(b, r.l1);
            const e = text.nul(b, r.l2);
            const t = try text.dupe(gpa, b, s, e);
            defer gpa.free(t);
            var abs_buf: [std.fs.max_path_bytes]u8 = undefined;
            try std.Io.Dir.cwd().writeFile(sys.io(), .{ .sub_path = ed.absolute(&abs_buf, arg), .data = t });
            return;
        }
        return save(v, if (arg.len > 0) arg else null);
    }
    if (eql(u8, full, "saveas")) return save(v, arg);
    if (eql(u8, full, "wq") or eql(u8, full, "xit") or eql(u8, full, "exit")) {
        if (eql(u8, full, "wq") or b.dirty()) {
            if (!ed.curSlot().scratch or b.path != null) try save(v, if (arg.len > 0) arg else null);
        }
        return quit(v, bang or true);
    }
    if (eql(u8, full, "quit")) return quit(v, bang);
    if (eql(u8, full, "qall")) {
        if (!bang) for (&ed.bufs) |*s| if (s.buf) |bb| if (bb.dirty() and !s.scratch) {
            ed.errorMsg("E37: No write since last change (add ! to override)", .{});
            return;
        };
        ed.quit = true;
        return;
    }
    if (eql(u8, full, "wall") or eql(u8, full, "wqall") or eql(u8, full, "xall")) {
        for (&ed.bufs) |*s| if (s.buf) |bb| if (bb.dirty() and bb.path != null) try bb.save(null);
        if (!eql(u8, full, "wall")) ed.quit = true;
        return;
    }
    if (eql(u8, full, "edit")) {
        if (arg.len == 0) {
            if (bang) return reload(v);
            return;
        }
        if (!bang and b.dirty() and ed.windowCount() == 1 and false) return;
        const h = try ed.visit(arg);
        v.pushJump();
        ed.show(h);
        return;
    }
    if (eql(u8, full, "enew")) {
        ed.show(try ed.scratch("[No Name]", ""));
        return;
    }
    if (eql(u8, full, "buffer")) {
        leaveInsert(v);
        return bufferCmd(v, arg, r);
    }
    if (eql(u8, full, "bnext") or eql(u8, full, "bprevious")) {
        leaveInsert(v);
        return cycle(v, eql(u8, full, "bnext"));
    }
    if (eql(u8, full, "bdelete")) {
        const h = ed.win().buf;
        if (!bang and b.dirty() and !ed.curSlot().scratch) {
            ed.errorMsg("E89: No write since last change for buffer (add ! to override)", .{});
            return;
        }
        leaveInsert(v);
        try ed.closeBuffer(h);
        return;
    }
    if (eql(u8, full, "buffers") or eql(u8, full, "ls") or eql(u8, full, "files")) return listBuffers(v);
    if (eql(u8, full, "split") or eql(u8, full, "new")) {
        try ed.split(.rows);
        if (eql(u8, full, "new")) ed.show(try ed.scratch("[No Name]", "")) else if (arg.len > 0) ed.show(try ed.visit(arg));
        return;
    }
    if (eql(u8, full, "vsplit") or eql(u8, full, "vnew")) {
        try ed.split(.cols);
        if (eql(u8, full, "vnew")) ed.show(try ed.scratch("[No Name]", "")) else if (arg.len > 0) ed.show(try ed.visit(arg));
        return;
    }
    if (eql(u8, full, "only")) {
        leaveInsert(v);
        return ed.onlyWindow();
    }
    if (eql(u8, full, "close")) {
        leaveInsert(v);
        if (!ed.closeWindow()) ed.errorMsg("E444: Cannot close last window", .{});
        return;
    }
    if (eql(u8, full, "substitute") or eql(u8, full, "&") or eql(u8, full, "&&")) return substitute(v, r, if (eql(u8, full, "substitute")) line[p.i..] else arg, eql(u8, full, "&&"));
    if (eql(u8, full, "global") or eql(u8, full, "vglobal")) return global(v, r, line[p.i..], bang or eql(u8, full, "vglobal"));
    if (eql(u8, full, "delete") or eql(u8, full, "yank")) {
        var a = arg;
        var reg: ?u21 = null;
        if (a.len > 0 and !std.ascii.isDigit(a[0])) {
            reg = a[0];
            a = std.mem.trim(u8, a[1..], " ");
        }
        var l1 = r.l1;
        var l2 = r.l2;
        if (a.len > 0) if (std.fmt.parseInt(u64, a, 10)) |n| {
            l1 = r.l2;
            l2 = @min(r.l2 + n - 1, text.lastLine(b));
        } else |_| {};
        v.reg = reg;
        v.op = if (eql(u8, full, "delete")) .delete else .yank;
        try exRegion(v, l1, l2);
        return;
    }
    if (eql(u8, full, "move") or eql(u8, full, "copy") or eql(u8, full, "t")) {
        var q = P{ .s = arg };
        const cur_line = text.lineOf(b, ed.win().cursor);
        const dest_ = (try address(v, &q, cur_line));
        const dest: i64 = if (arg.len > 0 and arg[0] == '0') -1 else @intCast(dest_ orelse cur_line);
        return moveCopy(v, r.l1, r.l2, dest, eql(u8, full, "move"));
    }
    if (eql(u8, full, "join")) {
        const l2 = if (r.two) r.l2 else r.l1 + 1;
        ed.win().cursor = text.start(b, r.l1);
        v.count = @max(l2 - r.l1 + 1, 2);
        try v.feed('J', false, true);
        v.count = 0;
        ed.win().cursor = text.firstNonBlank(b, text.lineOf(b, ed.win().cursor));
        return;
    }
    if (eql(u8, full, ">") or eql(u8, full, "<")) {
        var l = r.l1;
        const depth = std.mem.count(u8, line[name_start..], name[0..1]);
        while (l <= r.l2) : (l += 1) {
            if (text.empty(b, l)) continue;
            const w = text.indentWidth(b, l, ed.opts.tabstop);
            const sw = ed.opts.shiftwidth * depth;
            try v.setIndent(l, if (name[0] == '>') w + sw else w -| sw);
        }
        ed.win().cursor = text.firstNonBlank(b, r.l2);
        return;
    }
    if (eql(u8, full, "normal")) return normal(v, r, arg);
    if (eql(u8, full, "set")) return set(v, arg);
    if (eql(u8, full, "setlocal")) return setlocal(v, arg);
    if (eql(u8, full, "nohlsearch")) {
        ed.hl_off = true;
        return;
    }
    if (eql(u8, full, "sort")) return sort(v, r, arg, bang);
    if (eql(u8, full, "read")) return readCmd(v, r, arg);
    if (eql(u8, full, "undo")) return v.feed('u', false, true);
    if (eql(u8, full, "redo")) return v.feed(keys.ctrlKey('r'), false, true);
    if (eql(u8, full, "cd")) {
        var abs_buf: [std.fs.max_path_bytes]u8 = undefined;
        const target = if (arg.len == 0) (sys.getenv("HOME") orelse "/") else ed.absolute(&abs_buf, arg);
        sys.chdir(target) catch {
            ed.errorMsg("E344: Can't find directory", .{});
            return;
        };
        if (sys.getcwd(&ed.cwd)) |c| ed.cwd_len = c.len else |_| {}
        ed.message("{s}", .{ed.cwd[0..ed.cwd_len]});
        return;
    }
    if (eql(u8, full, "pwd")) {
        ed.message("{s}", .{ed.cwd[0..ed.cwd_len]});
        return;
    }
    if (eql(u8, full, "registers") or eql(u8, full, "display")) return showRegisters(v);
    if (eql(u8, full, "marks")) {
        ed.message("marks: use ` or ' and a letter", .{});
        return;
    }
    if (eql(u8, full, "k") or eql(u8, full, "mark")) {
        if (arg.len == 1 and arg[0] >= 'a' and arg[0] <= 'z') b.marks[arg[0] - 'a'] = .{ .pos = text.start(b, r.l2), .set = true };
        return;
    }
    if (eql(u8, full, "put")) {
        ed.win().cursor = text.start(b, r.l2);
        if (arg.len > 0) v.reg = arg[0];
        const ri = Editor.regIndex(v.reg orelse '"') orelse return;
        const reg = ed.reg(ri);
        const keep = reg.kind;
        reg.kind = .line;
        defer reg.kind = keep;
        return v.feed(if (bang) 'P' else 'p', false, true);
    }
    if (eql(u8, full, "retab")) return;
    if (eql(u8, full, "left")) {
        var l = r.l1;
        while (l <= r.l2) : (l += 1) try v.setIndent(l, std.fmt.parseInt(u64, arg, 10) catch 0);
        return;
    }
}

fn exRegion(v: *Vim, l1: u64, l2: u64) !void {
    const b = v.buf();
    v.ed.win().cursor = text.start(b, l1);
    const op = v.op;
    _ = op;
    // Through the operator machinery, so registers behave as dd and yy.
    v.count = l2 - l1 + 1;
    const k: keys.Key = if (v.op == .delete) 'd' else 'y';
    v.op = .none;
    try v.feed(k, false, true);
    try v.feed(k, false, true);
}

fn save(v: *Vim, path: ?[]const u8) !void {
    const ed = v.ed;
    const b = v.buf();
    var abs_buf: [std.fs.max_path_bytes]u8 = undefined;
    const abs = if (path) |p| ed.absolute(&abs_buf, p) else null;
    if (abs == null and b.path == null) {
        // A buffer with no file: config may save it, as a file tree applies
        // its edits (tern.main's "write" request); else E32.
        if (ed.curSlot().scratch) return v.request("write");
        return error.NoFileName;
    }
    try b.save(abs);
    if (abs) |a| {
        const s = ed.curSlot();
        const rel = ed.relative(a);
        const n = @min(rel.len, s.name.len);
        @memcpy(s.name[0..n], rel[0..n]);
        s.name_len = @intCast(n);
        s.scratch = false;
        s.lang = ed_mod.langOfBuffer(rel, b);
        s.sniff = ed_mod.sniffs(rel);
        s.sniff_edits = b.edits;
        s.lex_valid = 0;
        s.lex_edits = std.math.maxInt(u64);
    }
    ed.message("\"{s}\" {d}L, {d}B written", .{ ed.bufName(ed.win().buf), text.lines(b), b.len() });
}

fn quit(v: *Vim, force: bool) !void {
    const ed = v.ed;
    const b = v.buf();
    if (ed.windowCount() > 1) {
        _ = ed.closeWindow();
        return;
    }
    if (!force) {
        if (b.dirty() and !ed.curSlot().scratch) {
            ed.errorMsg("E37: No write since last change (add ! to override)", .{});
            return;
        }
        for (&ed.bufs) |*s| if (s.buf) |bb| if (bb.dirty() and !s.scratch) {
            ed.errorMsg("E162: No write since last change for buffer \"{s}\"", .{s.name[0..s.name_len]});
            return;
        };
    }
    ed.quit = true;
}

fn reload(v: *Vim) !void {
    const ed = v.ed;
    const b = v.buf();
    const path = b.path orelse return;
    const h = ed.win().buf;
    const s = ed.slot(h).?;
    const nb = try Buffer.open(&ed.pool, path);
    s.buf = nb;
    b.deinit();
    // The first line on disk may name another interpreter.
    s.sniff_edits = std.math.maxInt(u64);
    s.sniffAgain();
    ed.win().cursor = @min(ed.win().cursor, nb.len());
}

fn bufferCmd(v: *Vim, arg: []const u8, r: Range) !void {
    const ed = v.ed;
    var list: [ed_mod.bufs_max]ed_mod.Handle = undefined;
    const all = ed.bufferList(&list);
    if (arg.len == 0 and !r.given) return;
    if (std.fmt.parseInt(u16, arg, 10)) |n| {
        for (all) |h| if (h.slot == n) return ed.show(h);
        ed.errorMsg("E86: Buffer {d} does not exist", .{n});
        return;
    } else |_| {}
    if (r.given and arg.len == 0) {
        for (all) |h| if (h.slot == r.l1 + 1) return ed.show(h);
    }
    for (all) |h| if (std.mem.indexOf(u8, ed.bufName(h), arg) != null) return ed.show(h);
    ed.errorMsg("E94: No matching buffer for {s}", .{arg});
}

fn cycle(v: *Vim, fwd: bool) !void {
    const ed = v.ed;
    var list: [ed_mod.bufs_max]ed_mod.Handle = undefined;
    const all = ed.bufferList(&list);
    if (all.len < 2) return;
    const cur = ed.win().buf.int();
    var i: usize = 0;
    while (i < all.len and all[i].int() != cur) i += 1;
    const j = if (fwd) (i + 1) % all.len else (i + all.len - 1) % all.len;
    ed.show(all[j]);
}

fn listBuffers(v: *Vim) !void {
    const ed = v.ed;
    var list: [ed_mod.bufs_max]ed_mod.Handle = undefined;
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    for (ed.bufferList(&list)) |h| {
        const bb = ed.buffer(h).?;
        var nb: [256]u8 = undefined;
        const s = std.fmt.bufPrint(&nb, "{d}{s} {s}  ", .{ h.slot, if (bb.dirty()) "+" else "", ed.bufName(h) }) catch continue;
        try out.appendSlice(gpa, s);
    }
    ed.message("{s}", .{out.items[0..@min(out.items.len, 500)]});
}

fn showRegisters(v: *Vim) !void {
    const ed = v.ed;
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    const names = "\"0123456789abcdefghijklmnopqrstuvwxyz-";
    for (names) |c| {
        const r = ed.reg(Editor.regIndex(c).?);
        if (r.text.len == 0) continue;
        try out.append(gpa, '"');
        try out.append(gpa, c);
        try out.append(gpa, ' ');
        for (r.text[0..@min(r.text.len, 30)]) |ch| try out.append(gpa, if (ch == '\n') '|' else ch);
        try out.appendSlice(gpa, "  ");
    }
    ed.message("{s}", .{out.items[0..@min(out.items.len, 500)]});
}

fn moveCopy(v: *Vim, l1: u64, l2: u64, dest: i64, mv: bool) !void {
    const b = v.buf();
    if (mv and dest >= @as(i64, @intCast(l1)) and dest < @as(i64, @intCast(l2))) {
        v.ed.errorMsg("E134: Cannot move a range of lines into itself", .{});
        return;
    }
    var t: std.ArrayList(u8) = .empty;
    defer t.deinit(gpa);
    const s = text.start(b, l1);
    const e = text.nul(b, l2);
    try t.resize(gpa, @intCast(e - s));
    _ = b.read(s, t.items);
    try t.append(gpa, '\n');
    const n = l2 - l1 + 1;
    const last = text.lastLine(b);
    // Insert after dest (dest -1: before line 0).
    const insertAfter = struct {
        fn f(vv: *Vim, d: i64, txt: []const u8) !u64 {
            const bb = vv.buf();
            if (d < 0) {
                try bb.insert(0, txt);
                return 0;
            }
            const dl: u64 = @intCast(d);
            if (dl < text.lastLine(bb)) {
                try bb.insert(text.start(bb, dl + 1), txt);
                return dl + 1;
            }
            const len = bb.len();
            if (len > 0 and bb.byteAt(len - 1) == '\n') {
                try bb.insert(len, txt);
            } else {
                try bb.insert(len, "\n");
                try bb.insert(len + 1, txt[0 .. txt.len - 1]);
            }
            return dl + 1;
        }
    }.f;
    _ = last;
    if (!mv) {
        const first = try insertAfter(v, dest, t.items);
        v.ed.win().cursor = text.firstNonBlank(b, first + n - 1);
        return;
    }
    // Delete first when the destination is below, so it moves up.
    const below = dest > @as(i64, @intCast(l2));
    if (below) {
        try deleteLines(b, l1, l2);
        const first = try insertAfter(v, dest - @as(i64, @intCast(n)), t.items);
        v.ed.win().cursor = text.firstNonBlank(b, first + n - 1);
    } else {
        const first = try insertAfter(v, dest, t.items);
        try deleteLines(b, l1 + n, l2 + n);
        v.ed.win().cursor = text.firstNonBlank(b, first + n - 1);
    }
}

fn deleteLines(b: *Buffer, l1: u64, l2: u64) !void {
    const last = text.lastLine(b);
    if (l2 < last) {
        const s = text.start(b, l1);
        try b.delete(s, text.start(b, l2 + 1) - s);
    } else if (l1 > 0) {
        const s = text.nul(b, l1 - 1);
        try b.delete(s, text.nul(b, l2) - s);
    } else try b.delete(0, b.len());
}

var last_sub_pat: [256]u8 = undefined;
var last_sub_pat_len: usize = 0;
var last_sub_rep: [256]u8 = undefined;
var last_sub_rep_len: usize = 0;
var last_sub_flags: [8]u8 = undefined;
var last_sub_flags_len: usize = 0;

/// :s/pat/rep/flags with Vim's replacement syntax: & and \0 the match,
/// \1 to \9 groups, \r and \n a line break, \u \l \U \L \E case, ~ the
/// previous replacement. Flags g, i, I, n, e and & (c is not built).
fn substitute(v: *Vim, r: Range, args: []const u8, keep_flags: bool) !void {
    const ed = v.ed;
    const b = v.buf();
    var pat: []const u8 = last_sub_pat[0..last_sub_pat_len];
    var rep: []const u8 = last_sub_rep[0..last_sub_rep_len];
    var flags: []const u8 = if (keep_flags) last_sub_flags[0..last_sub_flags_len] else "";
    var a = std.mem.trimStart(u8, args, " ");
    if (a.len > 0 and !std.ascii.isAlphanumeric(a[0]) and a[0] != '\\' and a[0] != '"' and a[0] != '|' and a[0] != '&') {
        const d = a[0];
        var i: usize = 1;
        var parts: [3][]const u8 = .{ "", "", "" };
        var pi: usize = 0;
        var st: usize = 1;
        while (i < a.len and pi < 2) : (i += 1) {
            if (a[i] == '\\' and i + 1 < a.len) {
                i += 1;
                continue;
            }
            if (a[i] == d) {
                parts[pi] = a[st..i];
                pi += 1;
                st = i + 1;
            }
        }
        if (pi == 0) {
            parts[0] = a[1..];
            st = a.len;
        } else if (pi == 1) {
            parts[1] = a[st..];
            st = a.len;
        }
        parts[2] = if (st < a.len) a[st..] else "";
        pat = if (parts[0].len == 0) ed.search[0..ed.search_len] else parts[0];
        rep = parts[1];
        if (std.mem.eql(u8, rep, "~")) rep = last_sub_rep[0..last_sub_rep_len];
        flags = std.mem.trim(u8, parts[2], " ");
        a = "";
    } else {
        // :s with flags only repeats the last substitute.
        if (a.len > 0 and a[0] == '&') {
            flags = last_sub_flags[0..last_sub_flags_len];
            a = a[1..];
        }
        if (a.len > 0) flags = a;
    }
    if (pat.len == 0) {
        ed.errorMsg("E35: No previous regular expression", .{});
        return;
    }
    const pn = @min(pat.len, last_sub_pat.len);
    std.mem.copyForwards(u8, last_sub_pat[0..pn], pat[0..pn]);
    last_sub_pat_len = pn;
    pat = last_sub_pat[0..pn];
    const rn = @min(rep.len, last_sub_rep.len);
    std.mem.copyForwards(u8, last_sub_rep[0..rn], rep[0..rn]);
    last_sub_rep_len = rn;
    rep = last_sub_rep[0..rn];
    const fnn = @min(flags.len, last_sub_flags.len);
    std.mem.copyForwards(u8, last_sub_flags[0..fnn], flags[0..fnn]);
    last_sub_flags_len = fnn;
    flags = last_sub_flags[0..fnn];
    v.setSearch(pat, false);
    var global_ = false;
    var ic = ed.opts.ignorecase;
    var count_only = false;
    var no_err = false;
    var l2 = r.l2;
    for (flags, 0..) |f, fi| switch (f) {
        'g' => global_ = !global_,
        'i' => ic = true,
        'I' => ic = false,
        'n' => count_only = true,
        'e' => no_err = true,
        '0'...'9' => {
            const n = std.fmt.parseInt(u64, std.mem.trim(u8, flags[fi..], " "), 10) catch 1;
            l2 = @min(r.l2 + n - 1, text.lastLine(b));
            break;
        },
        else => {},
    };
    const l1 = if (l2 != r.l2) r.l2 else r.l1;
    var re = search.compile(pat, ic, ic and ed.opts.smartcase) catch {
        ed.errorMsg("E486: Bad pattern: {s}", .{pat});
        return;
    };
    defer re.deinit();
    var line_buf: std.ArrayList(u8) = .empty;
    defer line_buf.deinit(gpa);
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    var subs: u64 = 0;
    var last_line: ?u64 = null;
    var l = l1;
    var end = l2;
    while (l <= end and l <= text.lastLine(b)) : (l += 1) {
        const t = try search.lineText(b, l, &line_buf);
        var from: usize = 0;
        out.clearRetainingCapacity();
        var any = false;
        var copied: usize = 0;
        while (from <= t.len) {
            const m = re.find(t, from) orelse break;
            any = true;
            subs += 1;
            try out.appendSlice(gpa, t[copied..m[0]]);
            try expand(&out, rep, t, &re);
            copied = m[1];
            if (!global_) break;
            from = if (m[1] > m[0]) m[1] else m[1] + 1;
            if (m[1] == m[0] and m[0] < t.len) {
                // An empty match: keep the next character and go on.
                const n = text.seqLen(t[m[0]]);
                try out.appendSlice(gpa, t[m[0]..@min(t.len, m[0] + n)]);
                copied = @min(t.len, m[0] + n);
                from = copied;
            }
        }
        if (!any or count_only) continue;
        try out.appendSlice(gpa, t[@min(copied, t.len)..]);
        const s = text.start(b, l);
        const nl_before = std.mem.count(u8, out.items, "\n");
        try b.delete(s, t.len);
        try b.insert(s, out.items);
        l += nl_before;
        end += nl_before;
        last_line = l;
    }
    if (count_only) {
        ed.message("{d} matches", .{subs});
        return;
    }
    if (last_line) |ll| {
        ed.win().cursor = text.firstNonBlank(b, ll);
        if (subs > 2) ed.message("{d} substitutions", .{subs});
    } else if (!no_err) {
        ed.errorMsg("E486: Pattern not found: {s}", .{pat});
    }
}

fn expand(out: *std.ArrayList(u8), rep: []const u8, t: []const u8, re: *const search.Regex) !void {
    var case_one: u8 = 0; // 'u' or 'l' for the next character
    var case_all: u8 = 0; // 'U' or 'L' until \E
    var i: usize = 0;
    const put = struct {
        fn f(o: *std.ArrayList(u8), s: []const u8, one: *u8, all: u8) !void {
            for (s) |ch| {
                var c = ch;
                if (all == 'U') c = std.ascii.toUpper(c);
                if (all == 'L') c = std.ascii.toLower(c);
                if (one.* == 'u') {
                    c = std.ascii.toUpper(c);
                    one.* = 0;
                } else if (one.* == 'l') {
                    c = std.ascii.toLower(c);
                    one.* = 0;
                }
                try o.append(gpa, c);
            }
        }
    }.f;
    while (i < rep.len) : (i += 1) {
        const ch = rep[i];
        if (ch == '&') {
            const g = re.group(0).?;
            try put(out, t[g[0]..g[1]], &case_one, case_all);
            continue;
        }
        if (ch == '\\' and i + 1 < rep.len) {
            i += 1;
            const n = rep[i];
            switch (n) {
                '0'...'9' => {
                    if (re.group(n - '0')) |g| try put(out, t[g[0]..g[1]], &case_one, case_all);
                },
                'n', 'r' => try out.append(gpa, '\n'),
                't' => try out.append(gpa, '\t'),
                'u', 'l' => case_one = n,
                'U', 'L' => case_all = n,
                'E', 'e' => case_all = 0,
                '&' => try out.append(gpa, '&'),
                else => try out.append(gpa, n),
            }
            continue;
        }
        try put(out, rep[i .. i + 1], &case_one, case_all);
    }
}

/// :g/pat/cmd (and :g! and :v): marks the matching lines first, then runs
/// cmd on each line still there, as Vim does.
fn global(v: *Vim, r_: Range, args: []const u8, invert: bool) !void {
    const ed = v.ed;
    const b = v.buf();
    var a = std.mem.trimStart(u8, args, " ");
    if (a.len == 0) return;
    const d = a[0];
    var i: usize = 1;
    while (i < a.len and a[i] != d) : (i += 1) {
        if (a[i] == '\\') i += 1;
    }
    var pat = a[1..@min(i, a.len)];
    const cmd = if (i < a.len) a[i + 1 ..] else "p";
    if (pat.len == 0) pat = ed.search[0..ed.search_len];
    v.setSearch(pat, false);
    const r = if (r_.given) r_ else Range{ .l1 = 0, .l2 = text.lastLine(b), .given = true, .two = true };
    var re = search.compile(pat, ed.opts.ignorecase, ed.opts.smartcase) catch return;
    defer re.deinit();
    var line_buf: std.ArrayList(u8) = .empty;
    defer line_buf.deinit(gpa);
    b.anchors.clearRetainingCapacity();
    var l = r.l1;
    while (l <= r.l2) : (l += 1) {
        const t = try search.lineText(b, l, &line_buf);
        const hit = re.find(t, 0) != null;
        if (hit != invert) try b.anchors.append(gpa, text.start(b, l));
    }
    const marks = try gpa.dupe(u64, b.anchors.items);
    defer gpa.free(marks);
    var k: usize = 0;
    while (k < b.anchors.items.len) : (k += 1) {
        const pos = b.anchors.items[k];
        if (pos == Buffer.gone or pos > b.len()) continue;
        const ln = text.lineOf(b, pos);
        ed.win().cursor = text.start(b, ln);
        const c = std.mem.trim(u8, cmd, " ");
        if (c.len == 0 or std.mem.eql(u8, c, "p")) continue;
        try run(v, c);
        if (ed.quit) break;
    }
    b.anchors.clearRetainingCapacity();
}

fn normal(v: *Vim, r: Range, arg: []const u8) !void {
    var ks: std.ArrayList(keys.Key) = .empty;
    defer ks.deinit(gpa);
    // :normal takes keys literally; <Esc> notation is a tern addition for
    // tests and scripts.
    try keys.parseVim(arg, &ks, gpa);
    const b = v.buf();
    var l = r.l1;
    const one = !r.given;
    b.anchors.clearRetainingCapacity();
    var x = r.l1;
    while (x <= r.l2) : (x += 1) try b.anchors.append(gpa, text.start(b, x));
    var k: usize = 0;
    while (k < b.anchors.items.len) : (k += 1) {
        const pos = b.anchors.items[k];
        if (pos == Buffer.gone) continue;
        if (!one) v.ed.win().cursor = text.start(b, text.lineOf(b, pos));
        for (ks.items) |key| try v.feed(key, false, false);
        if (v.mode == .insert or v.mode == .replace) try v.feed(keys.esc, false, false);
        if (v.mode == .cmdline) try v.feed(keys.esc, false, false);
        if (v.isVisual()) try v.feed(keys.esc, false, false);
        l += 1;
    }
    b.anchors.clearRetainingCapacity();
}

fn set(v: *Vim, arg: []const u8) !void {
    const o = &v.ed.opts;
    var it = std.mem.tokenizeScalar(u8, arg, ' ');
    while (it.next()) |tok| {
        var name = tok;
        var val: ?[]const u8 = null;
        if (std.mem.indexOfScalar(u8, tok, '=')) |eq| {
            name = tok[0..eq];
            val = tok[eq + 1 ..];
        }
        var on = true;
        var toggle = false;
        var query = false;
        if (std.mem.endsWith(u8, name, "!")) {
            toggle = true;
            name = name[0 .. name.len - 1];
        }
        if (std.mem.endsWith(u8, name, "?")) {
            query = true;
            name = name[0 .. name.len - 1];
        }
        if (std.mem.startsWith(u8, name, "no") and boolOpt(o, name[2..]) != null) {
            on = false;
            name = name[2..];
        }
        if (std.mem.startsWith(u8, name, "inv") and boolOpt(o, name[3..]) != null) {
            toggle = true;
            name = name[3..];
        }
        if (boolOpt(o, name)) |ptr| {
            if (query) {
                v.ed.message("{s}{s}", .{ if (ptr.*) "" else "no", name });
            } else ptr.* = if (toggle) !ptr.* else on;
            continue;
        }
        if (std.mem.eql(u8, name, "startofline") or std.mem.eql(u8, name, "sol")) {
            v.startofline = if (toggle) !v.startofline else on;
            continue;
        }
        const num: ?*u8 = if (eqAny(name, &.{ "shiftwidth", "sw" })) &o.shiftwidth else if (eqAny(name, &.{ "tabstop", "ts" })) &o.tabstop else if (eqAny(name, &.{ "scrolloff", "so" })) &o.scrolloff else null;
        if (num) |ptr| {
            if (val) |s| {
                const n = std.fmt.parseInt(u8, s, 10) catch {
                    v.ed.errorMsg("E521: Number required after =: {s}", .{tok});
                    continue;
                };
                ptr.* = if (n == 0 and ptr == &o.shiftwidth) o.tabstop else @max(n, 1);
            } else v.ed.message("{s}={d}", .{ name, ptr.* });
            continue;
        }
        if (eqAny(name, &.{ "textwidth", "tw" })) {
            if (val) |s| v.textwidth = std.fmt.parseInt(u64, s, 10) catch v.textwidth;
            continue;
        }
        v.ed.errorMsg("E518: Unknown option: {s}", .{name});
    }
}

/// :setlocal: number, relativenumber, wrap, status, eob, glass, cursor and echo for this buffer only (name<
/// returns it to the global value); other options are global, as :set.
fn setlocal(v: *Vim, arg: []const u8) !void {
    const s = v.ed.curSlot();
    var it = std.mem.tokenizeScalar(u8, arg, ' ');
    while (it.next()) |tok| {
        var name = tok;
        var mode: enum { on, off, toggle, query, global } = .on;
        if (std.mem.endsWith(u8, name, "!")) {
            mode = .toggle;
            name = name[0 .. name.len - 1];
        } else if (std.mem.endsWith(u8, name, "?")) {
            mode = .query;
            name = name[0 .. name.len - 1];
        } else if (std.mem.endsWith(u8, name, "<")) {
            mode = .global;
            name = name[0 .. name.len - 1];
        }
        if (mode == .on and std.mem.startsWith(u8, name, "no")) {
            mode = .off;
            name = name[2..];
        } else if (mode == .on and std.mem.startsWith(u8, name, "inv")) {
            mode = .toggle;
            name = name[3..];
        }
        const ptr: *?bool = if (eqAny(name, &.{ "number", "nu" })) &s.number else if (eqAny(name, &.{ "relativenumber", "rnu" })) &s.relativenumber else if (eqAny(name, &.{"wrap"})) &s.wrap else if (eqAny(name, &.{"status"})) &s.status else if (eqAny(name, &.{"eob"})) &s.eob else if (eqAny(name, &.{"glass"})) &s.glass else if (eqAny(name, &.{"cursor"})) &s.cursor else if (eqAny(name, &.{"echo"})) &s.echo else if (eqAny(name, &.{ "cursorline", "cul" })) &s.cursorline else {
            try set(v, tok);
            continue;
        };
        const now = if (ptr == &s.number) v.ed.numbers(s).number else if (ptr == &s.wrap) v.ed.wraps(s) else if (ptr == &s.status) v.ed.local(s, "status") else if (ptr == &s.eob) v.ed.local(s, "eob") else if (ptr == &s.glass) v.ed.local(s, "glass") else if (ptr == &s.cursor) v.ed.local(s, "cursor") else if (ptr == &s.echo) v.ed.local(s, "echo") else if (ptr == &s.cursorline) v.ed.local(s, "cursorline") else v.ed.numbers(s).relative;
        switch (mode) {
            .on => ptr.* = true,
            .off => ptr.* = false,
            .toggle => ptr.* = !now,
            .global => ptr.* = null,
            .query => v.ed.message("{s}{s}", .{ if (now) "" else "no", name }),
        }
    }
}

fn eqAny(s: []const u8, xs: []const []const u8) bool {
    for (xs) |x| if (std.mem.eql(u8, s, x)) return true;
    return false;
}

fn boolOpt(o: *ed_mod.Options, name: []const u8) ?*bool {
    const map = .{
        .{ "number", "nu", "number" },        .{ "relativenumber", "rnu", "relativenumber" }, .{ "ignorecase", "ic", "ignorecase" },
        .{ "smartcase", "scs", "smartcase" }, .{ "hlsearch", "hls", "hlsearch" },             .{ "incsearch", "is", "incsearch" },
        .{ "expandtab", "et", "expandtab" },  .{ "autoindent", "ai", "autoindent" },          .{ "cursorline", "cul", "cursorline" },
        .{ "list", "list", "list" },          .{ "parinfer", "pi", "parinfer" },              .{ "clipboard", "cb", "clipboard" },
        .{ "wrapscan", "ws", "wrapscan" },    .{ "signcolumn", "scl", "signcolumn" },         .{ "wrap", "wrap", "wrap" },
        .{ "status", "status", "status" },      .{ "eob", "eob", "eob" },                         .{ "glass", "glass", "glass" },
        .{ "cursor", "cursor", "cursor" },  .{ "echo", "echo", "echo" },
    };
    inline for (map) |m| {
        if (std.mem.eql(u8, name, m[0]) or std.mem.eql(u8, name, m[1])) return &@field(o, m[2]);
    }
    return null;
}

fn sort(v: *Vim, r_: Range, arg: []const u8, reverse: bool) !void {
    const b = v.buf();
    const r = if (r_.given) r_ else Range{ .l1 = 0, .l2 = text.lastLine(b), .given = true, .two = true };
    const numeric = std.mem.indexOfScalar(u8, arg, 'n') != null;
    const uniq = std.mem.indexOfScalar(u8, arg, 'u') != null;
    const icase = std.mem.indexOfScalar(u8, arg, 'i') != null;
    var lines: std.ArrayList([]u8) = .empty;
    defer {
        for (lines.items) |x| gpa.free(x);
        lines.deinit(gpa);
    }
    var l = r.l1;
    while (l <= r.l2) : (l += 1) try lines.append(gpa, try text.dupe(gpa, b, text.start(b, l), text.nul(b, l)));
    const Ctx = struct {
        numeric: bool,
        icase: bool,
        fn num(s: []const u8) i64 {
            var i: usize = 0;
            while (i < s.len and !std.ascii.isDigit(s[i])) i += 1;
            const neg = i > 0 and s[i - 1] == '-';
            var j = i;
            while (j < s.len and std.ascii.isDigit(s[j])) j += 1;
            if (i == j) return std.math.minInt(i64);
            const n = std.fmt.parseInt(i64, s[i..j], 10) catch 0;
            return if (neg) -n else n;
        }
        fn less(c: @This(), a: []u8, z: []u8) bool {
            if (c.numeric) return num(a) < num(z);
            if (c.icase) return std.ascii.lessThanIgnoreCase(a, z);
            return std.mem.lessThan(u8, a, z);
        }
    };
    std.mem.sort([]u8, lines.items, Ctx{ .numeric = numeric, .icase = icase }, Ctx.less);
    if (reverse) std.mem.reverse([]u8, lines.items);
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    var prev: ?[]u8 = null;
    for (lines.items, 0..) |x, i| {
        if (uniq and prev != null and std.mem.eql(u8, prev.?, x)) continue;
        if (i > 0 and out.items.len > 0) try out.append(gpa, '\n');
        try out.appendSlice(gpa, x);
        prev = x;
    }
    const s = text.start(b, r.l1);
    try b.delete(s, text.nul(b, r.l2) - s);
    try b.insert(s, out.items);
    v.ed.win().cursor = s;
}

fn readCmd(v: *Vim, r: Range, arg: []const u8) !void {
    const b = v.buf();
    var data: []u8 = undefined;
    if (arg.len > 0 and arg[0] == '!') {
        const res = try std.process.run(gpa, sys.threadedIo(), .{ .argv = &.{ "sh", "-c", arg[1..] } });
        gpa.free(res.stderr);
        data = res.stdout;
    } else {
        var abs_buf: [std.fs.max_path_bytes]u8 = undefined;
        data = try std.Io.Dir.cwd().readFileAlloc(sys.io(), v.ed.absolute(&abs_buf, arg), gpa, .limited(1 << 30));
    }
    defer gpa.free(data);
    if (data.len == 0) return;
    var t = data;
    if (t[t.len - 1] == '\n') t = t[0 .. t.len - 1];
    const at = text.nul(b, r.l2);
    try b.insert(at, "\n");
    try b.insert(at + 1, t);
    v.ed.win().cursor = text.firstNonBlank(b, r.l2 + 1);
}

/// Tab on the command line: a command name, or a path after a space.
pub fn complete(v: *Vim) !void {
    const line = v.cmd.items;
    if (std.mem.lastIndexOfScalar(u8, line, ' ')) |sp| {
        const word = line[sp + 1 ..];
        const dir_part = if (std.mem.lastIndexOfScalar(u8, word, '/')) |sl| word[0 .. sl + 1] else "";
        const base = word[dir_part.len..];
        var abs_buf: [std.fs.max_path_bytes]u8 = undefined;
        const dpath = if (dir_part.len == 0) "." else v.ed.absolute(&abs_buf, dir_part);
        var d = std.Io.Dir.cwd().openDir(sys.io(), dpath, .{ .iterate = true }) catch return;
        defer d.close(sys.io());
        var it = d.iterate();
        var best: ?[]u8 = null;
        defer if (best) |x| gpa.free(x);
        var is_dir = false;
        while (try it.next(sys.io())) |e| {
            if (!std.mem.startsWith(u8, e.name, base)) continue;
            if (base.len == 0 and e.name[0] == '.') continue;
            if (best == null or std.mem.lessThan(u8, e.name, best.?)) {
                if (best) |x| gpa.free(x);
                best = try gpa.dupe(u8, e.name);
                is_dir = e.kind == .directory;
            }
        }
        const pick = best orelse return;
        v.cmd.shrinkRetainingCapacity(sp + 1 + dir_part.len);
        try v.cmd.appendSlice(gpa, pick);
        if (is_dir) try v.cmd.append(gpa, '/');
        v.cmd_at = v.cmd.items.len;
        return;
    }
    for (cmds) |c| {
        if (c.name.len > line.len and std.mem.startsWith(u8, c.name, line)) {
            v.cmd.clearRetainingCapacity();
            try v.cmd.appendSlice(gpa, c.name);
            v.cmd_at = v.cmd.items.len;
            return;
        }
    }
}
