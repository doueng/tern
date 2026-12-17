//! Search: Vim patterns translated to snabb's pure-Zig regex engine,
//! matched a line at a time, so a match never spans lines. 'ignorecase'
//! and 'smartcase' as Vim, and \c or \C in the pattern override them.
const std = @import("std");
const text = @import("../core/text.zig");
const Buffer = @import("../core/buffer.zig").Buffer;
const engine = @import("regex_engine");

const gpa = std.heap.page_allocator;
const reg_alloc = std.heap.smp_allocator;

/// Vim's magic syntax to PCRE2's: \( \) \| \+ \= \? \{ group and
/// repeat, \< \> are word edges, ~ is literal, and ( ) | + ? { are
/// literal unless very magic (\v).
pub fn translate(src: []const u8, out: *std.ArrayList(u8), icase: *?bool) !void {
    var very = false;
    var i: usize = 0;
    while (i < src.len) : (i += 1) {
        const ch = src[i];
        if (ch == '\\' and i + 1 < src.len) {
            i += 1;
            const n = src[i];
            switch (n) {
                'v' => very = true,
                'm', 'M' => very = false,
                'c' => icase.* = true,
                'C' => icase.* = false,
                '<' => try out.appendSlice(gpa, kw_start),
                '>' => try out.appendSlice(gpa, kw_end),
                'w' => try out.appendSlice(gpa, "[0-9A-Za-z_]"),
                'W' => try out.appendSlice(gpa, "[^0-9A-Za-z_]"),
                's' => try out.appendSlice(gpa, "[ \\t]"),
                'S' => try out.appendSlice(gpa, "[^ \\t]"),
                'd' => try out.appendSlice(gpa, "[0-9]"),
                'D' => try out.appendSlice(gpa, "[^0-9]"),
                '(', ')', '|', '+', '?', '{', '}' => if (very) {
                    try out.append(gpa, '\\');
                    try out.append(gpa, n);
                } else try out.append(gpa, n),
                '=' => try out.append(gpa, if (very) '=' else '?'),
                'n' => try out.appendSlice(gpa, "\\n"),
                't' => try out.appendSlice(gpa, "\\t"),
                'e' => try out.appendSlice(gpa, "\\x1b"),
                '_' => {
                    if (i + 1 < src.len and src[i + 1] == 's') {
                        i += 1;
                        try out.appendSlice(gpa, "\\s");
                    }
                },
                'a' => try out.appendSlice(gpa, "[A-Za-z]"),
                'l' => try out.appendSlice(gpa, "[a-z]"),
                'u' => try out.appendSlice(gpa, "[A-Z]"),
                'x' => try out.appendSlice(gpa, "[0-9A-Fa-f]"),
                'o' => try out.appendSlice(gpa, "[0-7]"),
                'h' => try out.appendSlice(gpa, "[A-Za-z_]"),
                'k', 'i', 'f', 'p' => try out.appendSlice(gpa, "\\S"),
                else => {
                    try out.append(gpa, '\\');
                    try out.append(gpa, n);
                },
            }
            continue;
        }
        if (very) {
            switch (ch) {
                '<' => try out.appendSlice(gpa, kw_start),
                '>' => try out.appendSlice(gpa, kw_end),
                '=' => try out.append(gpa, '?'),
                else => try out.append(gpa, ch),
            }
            continue;
        }
        switch (ch) {
            '(', ')', '|', '+', '?', '{', '}' => {
                try out.append(gpa, '\\');
                try out.append(gpa, ch);
            },
            '~' => try out.append(gpa, '~'),
            else => try out.append(gpa, ch),
        }
    }
}

/// Vim's word edges follow 'iskeyword' (letters, digits, _ and every
/// letter past ASCII), not PCRE's \b.
const kw = "[\\p{L}\\p{N}_]";
const kw_start = "(?<!" ++ kw ++ ")(?=" ++ kw ++ ")";
const kw_end = "(?<=" ++ kw ++ ")(?!" ++ kw ++ ")";

pub const Regex = struct {
    prog: engine.Compiled,
    ov: []usize,

    pub fn deinit(r: *Regex) void {
        reg_alloc.free(r.ov);
        r.prog.deinit(reg_alloc);
    }

    /// The first match in s at or after from: start and end.
    pub fn find(r: *const Regex, s: []const u8, from: usize) ?[2]usize {
        if (from > s.len) return null;
        const ok = r.prog.match(s, from, .find, r.ov, 2_000_000) catch return null;
        if (!ok) return null;
        return .{ r.ov[0], r.ov[1] };
    }

    pub fn group(r: *const Regex, g: usize) ?[2]usize {
        if (g > r.prog.groupCount()) return null;
        if (r.ov[2 * g] == engine.unset) return null;
        return .{ r.ov[2 * g], r.ov[2 * g + 1] };
    }
};

pub fn compile(pattern: []const u8, ignorecase: bool, smartcase: bool) !Regex {
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    var forced: ?bool = null;
    try translate(pattern, &out, &forced);
    var icase = ignorecase;
    if (icase and smartcase) {
        for (pattern) |ch| if (ch >= 'A' and ch <= 'Z') {
            icase = false;
            break;
        };
    }
    if (forced) |f| icase = f;
    var prog = engine.Compiled.compile(reg_alloc, out.items, .{ .case_insensitive = icase }, 64, null) catch |e| switch (e) {
        error.PatternSyntax => return error.BadPattern,
        error.OutOfMemory => return error.OutOfMemory,
    };
    errdefer prog.deinit(reg_alloc);
    const ov = try reg_alloc.alloc(usize, 2 * (@as(usize, prog.groupCount()) + 1));
    @memset(ov, engine.unset);
    return .{ .prog = prog, .ov = ov };
}

/// Reads line into buf (grown as needed): the line's text without its
/// newline.
pub fn lineText(b: *const Buffer, line: u64, buf: *std.ArrayList(u8)) ![]const u8 {
    const s = text.start(b, line);
    const n = text.nul(b, line);
    try buf.resize(gpa, @intCast(n - s));
    return b.read(s, buf.items);
}

pub const Match = struct { from: u64, to: u64 };

/// The next match after pos (before it when back), wrapping around the
/// text when wrap. Reads one line at a time.
pub fn next(b: *const Buffer, r: *const Regex, pos: u64, back: bool, wrap: bool, buf: *std.ArrayList(u8)) !?Match {
    const lines = text.lines(b);
    const l0 = text.lineOf(b, pos);
    // Going forward, line k+1 starts one past line k's newline: reuse it
    // instead of finding the start again from the root.
    var prev: ?struct { line: u64, nul: u64 } = null;
    var k: u64 = 0;
    while (k <= lines) : (k += 1) {
        const line = if (back) (l0 + lines * 2 - k) % lines else (l0 + k) % lines;
        if (!wrap) {
            if (!back and line < l0) return null;
            if (back and line > l0) return null;
        }
        const s = if (prev) |p| (if (p.line + 1 == line) p.nul + 1 else text.start(b, line)) else text.start(b, line);
        const e = text.nul(b, line);
        prev = .{ .line = line, .nul = e };
        try buf.resize(gpa, @intCast(e - s));
        const t = b.read(s, buf.items);
        if (!back) {
            var from: usize = 0;
            if (k == 0) from = @intCast(pos - s + 1);
            if (k == lines) {
                // Wrapped back to the start line: matches before pos.
                if (r.find(t, 0)) |m| if (s + m[0] <= pos) return .{ .from = s + m[0], .to = s + m[1] };
                return null;
            }
            if (from <= t.len) if (r.find(t, from)) |m| return .{ .from = s + m[0], .to = s + m[1] };
        } else {
            // The last match starting before pos on this line.
            const limit: u64 = if (k == 0) pos - s else if (k == lines) std.math.maxInt(u64) else std.math.maxInt(u64);
            var best: ?[2]usize = null;
            var from: usize = 0;
            while (from <= t.len) {
                const m = r.find(t, from) orelse break;
                if (m[0] >= limit) break;
                if (k == lines and s + m[0] < pos) {
                    from = m[0] + 1;
                    continue;
                }
                best = m;
                from = if (m[1] > m[0]) m[0] + 1 else m[0] + 1;
            }
            if (best) |m| return .{ .from = s + m[0], .to = s + m[1] };
        }
    }
    return null;
}

test "translate vim magic" {
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    var ic: ?bool = null;
    try translate("\\<foo\\(a\\|b\\)\\+(x)", &out, &ic);
    try std.testing.expectEqualStrings(kw_start ++ "foo(a|b)+\\(x\\)", out.items);
}
