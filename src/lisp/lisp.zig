//! Lisp buffers: parinfer after every edit, the = operator's indentation,
//! and structural editing (slurp, barf, raise, splice, wrap, drag,
//! convolute's smaller cousins). Everything works on the top-level form
//! around the cursor, so nothing scans more than one form.
//!
//! The paren tree comes from scan(), a small reader that knows strings,
//! comments, character literals (\( is not a paren) and reader prefixes
//! ('  `  ~  @  #  ^), so an element's start includes them.
const std = @import("std");
const test_seed = @import("../core/test_seed.zig");
const engine = @import("../vim/engine.zig");
const Vim = engine.Vim;
const text = @import("../core/text.zig");
const Buffer = @import("../core/buffer.zig").Buffer;
const parinfer = @import("parinfer.zig");

const gpa = std.heap.page_allocator;

/// The most lines parinfer and the structural commands look at; a form
/// longer than this is left alone (a limit on everything: TIGER_STYLE).
pub const region_lines_max: u64 = 5000;

pub fn install(v: *Vim) void {
    v.after_edit = afterEdit;
    v.indent_fn = indentLines;
    v.newline_indent_fn = newlineIndent;
}

// The region: the top-level forms around the cursor.

pub const Region = struct { l1: u64, l2: u64, from: u64, to: u64 };

/// A top-level form starts at column 0 with something other than a
/// closer, a blank or a comment.
fn isTopStart(b: *const Buffer, l: u64) bool {
    if (text.empty(b, l)) return false;
    const c = b.byteAt(text.start(b, l));
    return !(c == ' ' or c == '\t' or c == ')' or c == ']' or c == '}' or c == ';');
}

pub fn regionAround(b: *const Buffer, line: u64) ?Region {
    const last = text.lastLine(b);
    var l1 = @min(line, last);
    var n: u64 = 0;
    while (l1 > 0 and !isTopStart(b, l1)) : (n += 1) {
        if (n > region_lines_max) return null;
        l1 -= 1;
    }
    var l2 = @min(line, last) + 1;
    n = 0;
    while (l2 <= last and !isTopStart(b, l2)) : (n += 1) {
        if (n > region_lines_max) return null;
        l2 += 1;
    }
    // l2 is the first line after the region.
    const from = text.start(b, l1);
    const to = if (l2 <= last) text.start(b, l2) else b.len();
    return .{ .l1 = l1, .l2 = l2, .from = from, .to = to };
}

/// The forms that hold lines l1..l2 by their parens, not their
/// indentation: from the nearest line at or above l1 that opens a form at
/// column 0, to the line where the depth returns to zero at or after l2.
/// For = and the structural commands, where indentation may be wrong.
pub fn regionFor(b: *const Buffer, l1_: u64, l2_: u64) ?Region {
    const last = text.lastLine(b);
    var l1 = @min(l1_, last);
    const l2 = @min(l2_, last);
    var n: u64 = 0;
    while (l1 > 0) : (n += 1) {
        if (n > region_lines_max) return null;
        if (!text.empty(b, l1) and isOpen(b.byteAt(text.start(b, l1)))) break;
        l1 -= 1;
    }
    const from = text.start(b, l1);
    const after_l2 = text.nul(b, l2);
    var depth: i64 = 0;
    var i = from;
    var in_str = false;
    var lines: u64 = 0;
    while (i < b.len()) : (i += 1) {
        const c = b.byteAt(i);
        if (in_str) {
            if (c == '\\') i += 1 else if (c == '"') in_str = false;
            continue;
        }
        switch (c) {
            '"' => in_str = true,
            '\\' => i += 1,
            ';' => {
                while (i < b.len() and b.byteAt(i) != '\n') i += 1;
                i -|= 1;
            },
            '(', '[', '{' => depth += 1,
            ')', ']', '}' => depth -= 1,
            '\n' => {
                lines += 1;
                if (lines > region_lines_max) return null;
                if (i >= after_l2 and depth <= 0) {
                    return .{ .l1 = l1, .l2 = text.lineOf(b, i) + 1, .from = from, .to = i + 1 };
                }
            },
            else => {},
        }
    }
    return .{ .l1 = l1, .l2 = last + 1, .from = from, .to = b.len() };
}

/// (line, code point) of a byte position inside s.
fn lineX(s: []const u8, pos: usize) struct { line: i32, x: i32 } {
    var line: i32 = 0;
    var x: i32 = 0;
    var i: usize = 0;
    while (i < pos and i < s.len) : (i += 1) {
        if (s[i] == '\n') {
            line += 1;
            x = 0;
        } else if (s[i] & 0xC0 != 0x80) {
            x += 1;
        }
    }
    return .{ .line = line, .x = x };
}

fn byteOf(s: []const u8, line: i32, x: i32) usize {
    var l: i32 = 0;
    var i: usize = 0;
    while (l < line and i < s.len) : (i += 1) {
        if (s[i] == '\n') l += 1;
    }
    var n: i32 = 0;
    while (i < s.len and s[i] != '\n' and n < x) {
        i += text.seqLen(s[i]);
        n += 1;
    }
    return @min(i, s.len);
}

/// Replaces b's bytes from..to (holding old) with new, touching only the
/// part that differs, so marks and undo see the smallest edit.
fn replace(b: *Buffer, from: u64, old: []const u8, new: []const u8) !void {
    var p: usize = 0;
    while (p < old.len and p < new.len and old[p] == new[p]) p += 1;
    var s: usize = 0;
    while (s < old.len - p and s < new.len - p and old[old.len - 1 - s] == new[new.len - 1 - s]) s += 1;
    if (old.len - p - s > 0) try b.delete(from + p, old.len - p - s);
    if (new.len - p - s > 0) try b.insert(from + p, new[p .. new.len - s]);
}

/// Runs parinfer over the cursor's top-level form and writes back what
/// it changed. Smart mode while typing; paren mode after a structural
/// command or =, which moves indentation to follow the parens.
pub fn infer(v: *Vim, mode: parinfer.Mode) !void {
    const b = v.buf();
    if (b.len() == 0) return;
    const r = regionAround(b, text.lineOf(b, v.ed.win().cursor)) orelse return;
    try inferIn(v, mode, r);
}

pub fn inferIn(v: *Vim, mode: parinfer.Mode, r: Region) !void {
    const b = v.buf();
    if (b.len() == 0) return;
    const cur = std.math.clamp(v.ed.win().cursor, r.from, r.to);
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    const a = arena.allocator();
    const old = try text.dupe(a, b, r.from, r.to);
    const c = lineX(old, cur - r.from);
    var opts: parinfer.Options = .{ .cursor_line = c.line, .cursor_x = c.x };
    if (v.cursor_before >= r.from and v.cursor_before <= r.to) {
        const pc = lineX(old, v.cursor_before - r.from);
        opts.prev_cursor_line = pc.line;
        opts.prev_cursor_x = pc.x;
    }
    if (v.ed.curSlot().lang == .scheme or v.ed.curSlot().lang == .elisp) opts.comment_chars = &.{';'};
    const ans = try parinfer.process(a, old, mode, opts);
    if (!ans.success or std.mem.eql(u8, ans.text, old)) return;
    try replace(b, r.from, old, ans.text);
    if (ans.cursor_line != parinfer.NULL and ans.cursor_x != parinfer.NULL) {
        v.ed.win().cursor = r.from + byteOf(ans.text, ans.cursor_line, ans.cursor_x);
    }
}

fn afterEdit(v: *Vim) anyerror!void {
    if (!v.ed.opts.parinfer) return;
    try infer(v, .smart);
}

// The reader.

pub const Kind = enum { list, atom, string, comment };
pub const Node = struct {
    kind: Kind,
    /// First byte, with reader prefixes.
    start: u32,
    /// The opener's byte for a list; start otherwise.
    open: u32,
    /// One past the last byte (after the closer of a list).
    end: u32,
    parent: u32,
    closed: bool = true,
};
pub const none: u32 = std.math.maxInt(u32);
pub const nodes_max = 1 << 16;

fn isOpen(c: u8) bool {
    return c == '(' or c == '[' or c == '{';
}
fn isClose(c: u8) bool {
    return c == ')' or c == ']' or c == '}';
}
fn isPrefix(c: u8) bool {
    return c == '\'' or c == '`' or c == '~' or c == '@' or c == '#' or c == '^';
}
fn isSpace(c: u8) bool {
    return c == ' ' or c == '\t' or c == '\n' or c == '\r' or c == ',';
}

/// Reads s into nodes, in order of their starts. Comments are nodes too,
/// so commands can step over them.
pub fn scan(a: std.mem.Allocator, s: []const u8) ![]Node {
    var out: std.ArrayList(Node) = .empty;
    var stack: std.ArrayList(u32) = .empty;
    var i: usize = 0;
    while (i < s.len) {
        if (out.items.len >= nodes_max) break;
        const c = s[i];
        const parent = if (stack.items.len > 0) stack.items[stack.items.len - 1] else none;
        if (isSpace(c)) {
            i += 1;
        } else if (c == ';') {
            const st = i;
            while (i < s.len and s[i] != '\n') i += 1;
            try out.append(a, .{ .kind = .comment, .start = @intCast(st), .open = @intCast(st), .end = @intCast(i), .parent = parent });
        } else if (isClose(c)) {
            if (stack.pop()) |top| {
                out.items[top].end = @intCast(i + 1);
                out.items[top].closed = true;
            }
            i += 1;
        } else {
            const st = i;
            while (i < s.len and isPrefix(s[i])) i += 1;
            // #_ and #? stay prefixes; #"..." is a regex string.
            if (i < s.len and s[i] == '_' and i > st and s[i - 1] == '#') i += 1;
            if (i < s.len and s[i] == '?' and i > st and s[i - 1] == '#') i += 1;
            if (i >= s.len) break;
            if (isOpen(s[i])) {
                try out.append(a, .{ .kind = .list, .start = @intCast(st), .open = @intCast(i), .end = @intCast(s.len), .parent = parent, .closed = false });
                try stack.append(a, @intCast(out.items.len - 1));
                i += 1;
            } else if (s[i] == '"') {
                i += 1;
                while (i < s.len and s[i] != '"') : (i += 1) {
                    if (s[i] == '\\') i += 1;
                }
                i = @min(i + 1, s.len);
                try out.append(a, .{ .kind = .string, .start = @intCast(st), .open = @intCast(st), .end = @intCast(i), .parent = parent });
            } else if (isClose(s[i])) {
                // Prefixes before a closer: skip them.
                continue;
            } else {
                while (i < s.len) {
                    if (s[i] == '\\') {
                        i = @min(i + 2, s.len);
                        continue;
                    }
                    if (isSpace(s[i]) or isOpen(s[i]) or isClose(s[i]) or s[i] == '"' or s[i] == ';') break;
                    i += 1;
                }
                if (i == st) i += 1;
                try out.append(a, .{ .kind = .atom, .start = @intCast(st), .open = @intCast(st), .end = @intCast(i), .parent = parent });
            }
        }
    }
    for (stack.items) |id| out.items[id].closed = false;
    return out.items;
}

/// The innermost list whose inside holds pos.
fn enclosing(ns: []const Node, pos: usize) u32 {
    var best: u32 = none;
    for (ns, 0..) |n, i| {
        if (n.kind == .list and n.open < pos and (pos < n.end - 1 or (!n.closed and pos <= n.end))) best = @intCast(i);
        if (n.start > pos) break;
    }
    return best;
}

/// The element at pos: the innermost node that covers it, else the next
/// one in the same list.
fn elementAt(ns: []const Node, pos: usize) u32 {
    var best: u32 = none;
    for (ns, 0..) |n, i| {
        if (n.kind == .comment) continue;
        if (n.start <= pos and pos < n.end) best = @intCast(i);
        if (n.start > pos) break;
    }
    if (best != none) {
        // On a list's own paren: the list, not a child.
        return best;
    }
    const p = enclosing(ns, pos);
    for (ns, 0..) |n, i| if (n.parent == p and n.kind != .comment and n.start >= pos) return @intCast(i);
    return none;
}

fn children(a: std.mem.Allocator, ns: []const Node, p: u32) ![]u32 {
    var out: std.ArrayList(u32) = .empty;
    for (ns, 0..) |n, i| if (n.parent == p and n.kind != .comment) try out.append(a, @intCast(i));
    return out.items;
}

fn indexIn(xs: []const u32, x: u32) ?usize {
    return std.mem.indexOfScalar(u32, xs, x);
}

// Indentation: Clojure's community style, with a table of forms that
// take a body. Config extends it with (tern.lisp/indent! sym n).

const body_forms = [_][]const u8{
    "def",       "defn",      "defn-",       "defmacro",  "defmethod", "defmulti",   "defonce",  "defprotocol",
    "defrecord", "deftype",   "deftest",     "defspec",   "fn",        "let",        "letfn",    "loop",
    "binding",   "when",      "when-not",    "when-let",  "when-some", "when-first", "if-let",   "if-some",
    "if",        "if-not",    "do",          "doseq",     "dotimes",   "doto",       "for",      "case",
    "cond",      "condp",     "cond->",      "cond->>",   "try",       "catch",      "finally",  "ns",
    "with-open", "with-redefs", "testing",   "comment",   "future",    "locking",    "reify",    "proxy",
    "extend-type", "extend-protocol", "go",  "go-loop",   "thread",    "define",     "lambda",   "let*",
    "letrec",    "define-record-type", "defun", "defvar", "defcustom", "use-package", "match",   "with-out-str",
    "while",     "defstruct", "defsystem",   "module",    "syntax-rules", "define-syntax", "unless", "when-let*",
    "if-let*",   "define-public", "define-module", "package", "operating-system", "service", "home-environment",
};

var extra_body: [64][32]u8 = undefined;
var extra_body_len: [64]u8 = undefined;
var extra_n: usize = 0;

pub fn addBodyForm(name: []const u8) void {
    if (extra_n >= extra_body.len or name.len > 32) return;
    @memcpy(extra_body[extra_n][0..name.len], name);
    extra_body_len[extra_n] = @intCast(name.len);
    extra_n += 1;
}

fn isBodyForm(sym: []const u8) bool {
    const bare = if (std.mem.lastIndexOfScalar(u8, sym, '/')) |i| sym[i + 1 ..] else sym;
    for (body_forms) |f| if (std.mem.eql(u8, f, bare)) return true;
    for (0..extra_n) |i| if (std.mem.eql(u8, extra_body[i][0..extra_body_len[i]], bare)) return true;
    if (std.mem.startsWith(u8, bare, "def") or std.mem.startsWith(u8, bare, "with-")) return true;
    return false;
}

fn colOf(s: []const u8, pos: usize) usize {
    var i = pos;
    while (i > 0 and s[i - 1] != '\n') i -= 1;
    var col: usize = 0;
    var j = i;
    while (j < pos) : (j += text.seqLen(s[j])) col += 1;
    return col;
}

fn lineStartOf(s: []const u8, pos: usize) usize {
    var i = pos;
    while (i > 0 and s[i - 1] != '\n') i -= 1;
    return i;
}

/// The indent a line starting at byte ls should have, from the nodes
/// that end before it.
fn wantIndent(a: std.mem.Allocator, s: []const u8, ns: []const Node, ls: usize) !usize {
    const p = enclosing(ns, ls);
    if (p == none) return 0;
    const o = ns[p];
    const ocol = colOf(s, o.open);
    if (s[o.open] != '(') return ocol + 1;
    const kids = try children(a, ns, p);
    if (kids.len == 0) return ocol + 1;
    const head = ns[kids[0]];
    if (head.start >= ls) return ocol + 1;
    if (head.kind != .atom) return ocol + 1;
    const sym = s[head.start..head.end];
    if (isBodyForm(sym)) return ocol + 2;
    if (sym.len > 0 and sym[0] == ':') return ocol + 1;
    // A second element on the head's line: align with it.
    if (kids.len > 1) {
        const second = ns[kids[1]];
        if (second.start < ls and lineStartOf(s, second.start) == lineStartOf(s, head.start)) return colOf(s, second.start);
    }
    return ocol + 1;
}

/// The indent of a new line whose text follows byte pos (o, O and Enter),
/// from the forms before it; null in a string or with parinfer off.
pub fn newlineIndent(v: *Vim, pos: u64) anyerror!?u64 {
    if (!v.ed.opts.parinfer) return null;
    const b = v.buf();
    if (pos == 0 or b.len() == 0) return 0;
    const line = text.lineOf(b, @min(pos, b.len() - 1));
    const r = regionFor(b, line, line) orelse return null;
    if (pos <= r.from) return 0;
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    const a = arena.allocator();
    const before = try text.dupe(a, b, r.from, @min(pos, r.to));
    const s = try std.mem.concat(a, u8, &.{ before, "\n" });
    const ns = try scan(a, s);
    for (ns) |n| if (n.kind == .string and n.start < s.len and (s.len < n.end or !n.closed)) return null;
    return try wantIndent(a, s, ns, s.len);
}

/// = on lines l1..l2: re-indent, then let paren mode put the parens back.
pub fn indentLines(v: *Vim, l1: u64, l2: u64) anyerror!void {
    const b = v.buf();
    var l = l1;
    while (l <= l2 and l <= text.lastLine(b)) : (l += 1) {
        const r = regionFor(b, l, l) orelse continue;
        var arena = std.heap.ArenaAllocator.init(gpa);
        defer arena.deinit();
        const a = arena.allocator();
        const s = try text.dupe(a, b, r.from, r.to);
        const ns = try scan(a, s);
        const ls = text.start(b, l) - r.from;
        // Inside a string: leave the line alone.
        var in_str = false;
        for (ns) |n| if (n.kind == .string and n.start < ls and ls < n.end) {
            in_str = true;
        };
        if (in_str or text.empty(b, l)) continue;
        const want = try wantIndent(a, s, ns, ls);
        try v.setIndent(l, want);
    }
    if (regionFor(b, l1, l2)) |r| try inferIn(v, .paren, r);
}

// Structural commands. Each reads the top-level form, edits the buffer,
// and runs paren mode so indentation follows.

pub const Command = enum {
    slurp_forward,
    slurp_backward,
    barf_forward,
    barf_backward,
    raise,
    splice,
    wrap_round,
    wrap_square,
    wrap_curly,
    drag_forward,
    drag_backward,
    forward,
    backward,
    up,
    down,
    split,
    join,
};

pub const commands = [_]struct { name: []const u8, cmd: Command, doc: []const u8 }{
    .{ .name = "sexp-slurp-forward", .cmd = .slurp_forward, .doc = "Pull the element after the enclosing list into it." },
    .{ .name = "sexp-slurp-backward", .cmd = .slurp_backward, .doc = "Pull the element before the enclosing list into it." },
    .{ .name = "sexp-barf-forward", .cmd = .barf_forward, .doc = "Push the enclosing list's last element out after it." },
    .{ .name = "sexp-barf-backward", .cmd = .barf_backward, .doc = "Push the enclosing list's first element out before it." },
    .{ .name = "sexp-raise", .cmd = .raise, .doc = "Replace the enclosing list with the element at point." },
    .{ .name = "sexp-splice", .cmd = .splice, .doc = "Remove the enclosing list's parens, keeping its elements." },
    .{ .name = "sexp-wrap-round", .cmd = .wrap_round, .doc = "Wrap the element at point in ( ) and insert after the opener." },
    .{ .name = "sexp-wrap-square", .cmd = .wrap_square, .doc = "Wrap the element at point in [ ]." },
    .{ .name = "sexp-wrap-curly", .cmd = .wrap_curly, .doc = "Wrap the element at point in { }." },
    .{ .name = "sexp-drag-forward", .cmd = .drag_forward, .doc = "Swap the element at point with the next one." },
    .{ .name = "sexp-drag-backward", .cmd = .drag_backward, .doc = "Swap the element at point with the previous one." },
    .{ .name = "sexp-forward", .cmd = .forward, .doc = "Move to the start of the next element." },
    .{ .name = "sexp-backward", .cmd = .backward, .doc = "Move to the start of the previous element." },
    .{ .name = "sexp-up", .cmd = .up, .doc = "Move to the opener of the enclosing list." },
    .{ .name = "sexp-down", .cmd = .down, .doc = "Move into the first list after point." },
    .{ .name = "sexp-split", .cmd = .split, .doc = "Split the enclosing list in two at point." },
    .{ .name = "sexp-join", .cmd = .join, .doc = "Join the lists before and after point into one." },
};

pub fn byName(name: []const u8) ?Command {
    for (commands) |c| if (std.mem.eql(u8, c.name, name)) return c.cmd;
    return null;
}

/// Applies edits (from, to, replacement) in s's coordinates, last first.
const Edit = struct { from: usize, to: usize, with: []const u8 };

fn apply(v: *Vim, r: Region, s: []const u8, edits: []Edit, a: std.mem.Allocator) !void {
    std.mem.sort(Edit, edits, {}, struct {
        fn lt(_: void, x: Edit, y: Edit) bool {
            return x.from < y.from;
        }
    }.lt);
    var out: std.ArrayList(u8) = .empty;
    var at: usize = 0;
    for (edits) |e| {
        try out.appendSlice(a, s[at..e.from]);
        try out.appendSlice(a, e.with);
        at = e.to;
    }
    try out.appendSlice(a, s[at..]);
    try replace(v.buf(), r.from, s, out.items);
}

/// Where a position in s lands after edits that start before it.
fn shifted(pos: usize, edits: []const Edit) usize {
    var p: isize = @intCast(pos);
    for (edits) |e| {
        if (e.to <= pos) p += @as(isize, @intCast(e.with.len)) - @as(isize, @intCast(e.to - e.from));
    }
    return @intCast(@max(p, 0));
}

fn trimEnd(s: []const u8, end: usize, floor: usize) usize {
    var i = end;
    while (i > floor and isSpace(s[i - 1])) i -= 1;
    return i;
}

pub fn run(v: *Vim, cmd: Command) !void {
    const b = v.buf();
    if (b.len() == 0) return;
    const cur = v.ed.win().cursor;
    const cl = text.lineOf(b, cur);
    const r = regionFor(b, cl, cl) orelse return;
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    const a = arena.allocator();
    const s = try text.dupe(a, b, r.from, r.to);
    const ns = try scan(a, s);
    const pos: usize = cur - r.from;
    const win = v.ed.win();
    var edits: std.ArrayList(Edit) = .empty;
    var new_cur: ?usize = null;
    const p = enclosing(ns, pos);
    switch (cmd) {
        .forward, .backward, .up, .down => {
            const target: ?usize = switch (cmd) {
                .up => if (p != none) ns[p].open else null,
                .down => blk: {
                    for (ns) |n| if (n.kind == .list and n.open > pos) break :blk n.open + 1;
                    break :blk null;
                },
                .forward => blk: {
                    const kids = try children(a, ns, p);
                    for (kids) |k| if (ns[k].start > pos) break :blk ns[k].start;
                    break :blk if (p != none) ns[p].end - 1 else null;
                },
                else => blk: {
                    const kids = try children(a, ns, p);
                    var i = kids.len;
                    while (i > 0) {
                        i -= 1;
                        if (ns[kids[i]].start < pos) break :blk ns[kids[i]].start;
                    }
                    break :blk if (p != none) ns[p].open else null;
                },
            };
            if (target) |t| win.cursor = r.from + t;
            return;
        },
        .slurp_forward => {
            if (p == none or !ns[p].closed) return;
            const close = ns[p].end - 1;
            const sibs = try children(a, ns, ns[p].parent);
            const i = indexIn(sibs, p) orelse return;
            if (i + 1 >= sibs.len) return;
            const nxt = ns[sibs[i + 1]];
            try edits.append(a, .{ .from = close, .to = close + 1, .with = "" });
            try edits.append(a, .{ .from = nxt.end, .to = nxt.end, .with = s[close .. close + 1] });
        },
        .barf_forward => {
            if (p == none or !ns[p].closed) return;
            const close = ns[p].end - 1;
            const kids = try children(a, ns, p);
            if (kids.len == 0) return;
            const last = ns[kids[kids.len - 1]];
            const cut = trimEnd(s, last.start, ns[p].open + 1);
            try edits.append(a, .{ .from = cut, .to = cut, .with = s[close .. close + 1] });
            try edits.append(a, .{ .from = close, .to = close + 1, .with = "" });
            if (pos >= cut) new_cur = cut;
        },
        .slurp_backward => {
            if (p == none) return;
            const sibs = try children(a, ns, ns[p].parent);
            const i = indexIn(sibs, p) orelse return;
            if (i == 0) return;
            const prv = ns[sibs[i - 1]];
            const opener = s[ns[p].start .. ns[p].open + 1];
            try edits.append(a, .{ .from = prv.start, .to = prv.start, .with = opener });
            try edits.append(a, .{ .from = ns[p].start, .to = ns[p].open + 1, .with = "" });
        },
        .barf_backward => {
            if (p == none) return;
            const kids = try children(a, ns, p);
            if (kids.len == 0) return;
            const first = ns[kids[0]];
            var after = first.end;
            while (after < s.len and (s[after] == ' ' or s[after] == ',')) after += 1;
            const opener = s[ns[p].start .. ns[p].open + 1];
            try edits.append(a, .{ .from = ns[p].start, .to = ns[p].open + 1, .with = "" });
            try edits.append(a, .{ .from = after, .to = after, .with = opener });
            if (pos < after) new_cur = ns[p].start;
        },
        .raise => {
            const e = elementAt(ns, pos);
            if (e == none) return;
            const q = ns[e].parent;
            if (q == none) return;
            try edits.append(a, .{ .from = ns[q].start, .to = ns[q].end, .with = s[ns[e].start..ns[e].end] });
            new_cur = ns[q].start + (pos -| ns[e].start);
        },
        .splice => {
            if (p == none) return;
            try edits.append(a, .{ .from = ns[p].start, .to = ns[p].open + 1, .with = "" });
            if (ns[p].closed) try edits.append(a, .{ .from = ns[p].end - 1, .to = ns[p].end, .with = "" });
        },
        .wrap_round, .wrap_square, .wrap_curly => {
            const e = elementAt(ns, pos);
            const pair: [2][]const u8 = switch (cmd) {
                .wrap_round => .{ "(", ")" },
                .wrap_square => .{ "[", "]" },
                else => .{ "{", "}" },
            };
            if (e == none) {
                try edits.append(a, .{ .from = pos, .to = pos, .with = try std.mem.concat(a, u8, &.{ pair[0], pair[1] }) });
                new_cur = pos + 1;
            } else {
                try edits.append(a, .{ .from = ns[e].start, .to = ns[e].start, .with = try std.mem.concat(a, u8, &.{ pair[0], " " }) });
                try edits.append(a, .{ .from = ns[e].end, .to = ns[e].end, .with = pair[1] });
                new_cur = ns[e].start + 1;
            }
        },
        .drag_forward, .drag_backward => {
            const e = elementAt(ns, pos);
            if (e == none) return;
            const sibs = try children(a, ns, ns[e].parent);
            const i = indexIn(sibs, e) orelse return;
            const j = if (cmd == .drag_forward) i + 1 else if (i == 0) return else i - 1;
            if (j >= sibs.len) return;
            const x = ns[sibs[@min(i, j)]];
            const y = ns[sibs[@max(i, j)]];
            try edits.append(a, .{ .from = x.start, .to = x.end, .with = s[y.start..y.end] });
            try edits.append(a, .{ .from = y.start, .to = y.end, .with = s[x.start..x.end] });
            // The cursor follows the dragged element.
            new_cur = if (cmd == .drag_forward)
                y.start + (y.end - y.start) - (x.end - x.start) + (pos -| x.start)
            else
                x.start + (pos -| y.start);
        },
        .split => {
            if (p == none or !ns[p].closed) return;
            const o = s[ns[p].open];
            const c = s[ns[p].end - 1];
            try edits.append(a, .{ .from = pos, .to = pos, .with = try std.mem.concat(a, u8, &.{ &.{c}, " ", &.{o} }) });
            new_cur = pos + 1;
        },
        .join => {
            // The lists that end just before and start just after point.
            var left: u32 = none;
            var right: u32 = none;
            const kids = try children(a, ns, p);
            for (kids) |k| {
                if (ns[k].end <= pos and ns[k].kind == .list) left = k;
                if (ns[k].start >= pos and right == none and ns[k].kind == .list) right = k;
            }
            if (left == none or right == none) return;
            try edits.append(a, .{ .from = ns[left].end - 1, .to = ns[left].end, .with = "" });
            try edits.append(a, .{ .from = ns[right].start, .to = ns[right].open + 1, .with = "" });
            new_cur = ns[left].end - 1;
        },
    }
    if (edits.items.len == 0) return;
    try apply(v, r, s, edits.items, a);
    win.cursor = @min(r.from + (new_cur orelse shifted(pos, edits.items)), b.len());
    if (regionFor(b, text.lineOf(b, win.cursor), text.lineOf(b, win.cursor))) |r2| try inferIn(v, .paren, r2);
    v.cursor_before = win.cursor;
}

test "scan and slurp" {
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    const ns = try scan(arena.allocator(), "(a (b c) d) ; x\n\\( \"s)\"");
    try std.testing.expectEqual(@as(usize, 9), ns.len);
    try std.testing.expectEqual(Kind.list, ns[0].kind);
    try std.testing.expectEqual(@as(u32, 11), ns[0].end);
    try std.testing.expectEqual(Kind.comment, ns[6].kind);
    try std.testing.expectEqual(Kind.atom, ns[7].kind);
    try std.testing.expectEqual(Kind.string, ns[8].kind);
}

test "lisp structural commands: wrap empty brackets and drag on leading whitespace" {
    const Editor = @import("../editor.zig").Editor;
    const cases = [_]struct { init: []const u8, cur: u64, cmd: Command, want: []const u8 }{
        .{ .init = "   ", .cur = 1, .cmd = .wrap_round, .want = " ()  " },
        .{ .init = "   ", .cur = 1, .cmd = .wrap_square, .want = " []  " },
        .{ .init = "   ", .cur = 1, .cmd = .wrap_curly, .want = " {}  " },
        .{ .init = " a b\n", .cur = 0, .cmd = .drag_forward, .want = " b a\n" },
        .{ .init = "a  b\n", .cur = 2, .cmd = .drag_backward, .want = "b  a\n" },
    };
    for (cases) |tc| {
        const ed = try gpa.create(Editor);
        defer gpa.destroy(ed);
        ed.* = .{};
        try ed.init();
        ed.arrange();
        const h = try ed.scratch("t.clj", tc.init);
        ed.show(h);
        ed.win().cursor = tc.cur;
        var v = Vim{ .ed = ed };
        install(&v);
        try run(&v, tc.cmd);
        const got = try text.dupe(std.testing.allocator, v.buf(), 0, v.buf().len());
        defer std.testing.allocator.free(got);
        try std.testing.expectEqualStrings(tc.want, got);
        try std.testing.expect(ed.win().cursor <= v.buf().len());
    }
}

test "property: every Lisp Command is crash-free at every cursor position on random and adversarial forms" {
    const Editor = @import("../editor.zig").Editor;
    const a = std.testing.allocator;
    const seed = test_seed.get(808);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();
    const toks = [_][]const u8{
        "(", ")", "[", "]", "{", "}", " ", "  ", "\n", ",",
        "a", "foo", "123", "'", "`", "~", "@", "#", "#_", "#?",
        "\"str\"", "\"a\\\"b\"", "; cmt\n", "\\(", "\xc3\xa9",
    };
    const all_cmds = std.meta.tags(Command);
    const trials = test_seed.scale(40);
    var src: std.ArrayList(u8) = .empty;
    defer src.deinit(a);

    const ed = try gpa.create(Editor);
    defer gpa.destroy(ed);
    ed.* = .{};
    try ed.init();
    ed.arrange();
    const h = try ed.scratch("t.clj", "");
    ed.show(h);
    var v = Vim{ .ed = ed };
    install(&v);

    for (0..trials) |_| {
        src.clearRetainingCapacity();
        const nt = r.uintLessThan(usize, 24);
        for (0..nt) |_| try src.appendSlice(a, toks[r.uintLessThan(usize, toks.len)]);
        // Test every Command at every cursor position 0..src.len (sampled when long).
        const step: usize = if (src.items.len > 20) 3 else 1;
        var pos: usize = 0;
        while (pos <= src.items.len) : (pos += step) {
            for (all_cmds) |cmd| {
                const b = v.buf();
                if (b.len() > 0) try b.delete(0, b.len());
                try b.insert(0, src.items);
                try b.forgetHistory();
                ed.win().cursor = pos;
                v.cursor_before = pos;
                try run(&v, cmd);
                try std.testing.expect(ed.win().cursor <= v.buf().len());
            }
        }
    }
}
