//! Keys: a code point or a special key, with modifier bits. Named as
//! Doom names them ("C-h", "M-x", "SPC", "RET", "<left>"), so a
//! keymap written in config reads like a Doom one. Kept in a macro
//! register as bytes: UTF-8 for text, control bytes for C-a..C-z, ESC,
//! RET, TAB and DEL, and 0xFF plus four bytes for anything else.
const std = @import("std");

pub const Key = u32;
pub const ctrl: u32 = 1 << 24;
pub const alt: u32 = 1 << 25;
pub const shift: u32 = 1 << 26;
pub const mods: u32 = ctrl | alt | shift;
const special: u32 = 0x110000;

pub const esc: Key = special + 1;
pub const enter: Key = special + 2;
pub const tab: Key = special + 3;
pub const backspace: Key = special + 4;
pub const delete: Key = special + 5;
pub const left: Key = special + 6;
pub const right: Key = special + 7;
pub const up: Key = special + 8;
pub const down: Key = special + 9;
pub const home: Key = special + 10;
pub const end: Key = special + 11;
pub const page_up: Key = special + 12;
pub const page_down: Key = special + 13;
pub const insert: Key = special + 14;
pub const f1: Key = special + 20; // to f12 = special + 31
/// No key: a read that timed out.
pub const none: Key = 0;
/// The terminal was resized.
pub const resize: Key = special + 40;
/// Bracketed paste text follows in the paste buffer.
pub const paste: Key = special + 41;
/// Something outside the input woke the loop (a process, a timer).
pub const wake: Key = special + 42;

pub fn cp(k: Key) u32 {
    return k & ~mods;
}

pub fn isChar(k: Key) bool {
    return k & mods == 0 and cp(k) < special and cp(k) >= 0x20 and cp(k) != 0x7F;
}

pub fn ctrlKey(c: u8) Key {
    return @as(Key, c) | ctrl;
}

const names = [_]struct { k: Key, n: []const u8 }{
    .{ .k = esc, .n = "ESC" },         .{ .k = enter, .n = "RET" },         .{ .k = tab, .n = "TAB" },
    .{ .k = backspace, .n = "DEL" },   .{ .k = delete, .n = "<delete>" },  .{ .k = left, .n = "<left>" },
    .{ .k = right, .n = "<right>" },   .{ .k = up, .n = "<up>" },          .{ .k = down, .n = "<down>" },
    .{ .k = home, .n = "<home>" },     .{ .k = end, .n = "<end>" },        .{ .k = page_up, .n = "<prior>" },
    .{ .k = page_down, .n = "<next>" }, .{ .k = insert, .n = "<insert>" }, .{ .k = ' ', .n = "SPC" },
    .{ .k = paste, .n = "<paste>" },
};

/// The key's Doom name into out.
pub fn name(k: Key, out: []u8) []const u8 {
    var n: usize = 0;
    const add = struct {
        fn f(o: []u8, at: *usize, s: []const u8) void {
            const m = @min(s.len, o.len - at.*);
            @memcpy(o[at.*..][0..m], s[0..m]);
            at.* += m;
        }
    }.f;
    if (k & ctrl != 0) add(out, &n, "C-");
    if (k & alt != 0) add(out, &n, "M-");
    if (k & shift != 0) add(out, &n, "S-");
    const c = cp(k);
    for (names) |e| if (e.k == c) {
        add(out, &n, e.n);
        return out[0..n];
    };
    if (c >= f1 and c < f1 + 12) {
        const s = std.fmt.bufPrint(out[n..], "<f{d}>", .{c - f1 + 1}) catch return out[0..n];
        return out[0 .. n + s.len];
    }
    if (c < special) {
        var buf: [4]u8 = undefined;
        const len = std.unicode.utf8Encode(@intCast(c), &buf) catch 0;
        add(out, &n, buf[0..len]);
    }
    return out[0..n];
}

/// Parses one Doom key name ("C-x", "SPC", "a"); null when unknown.
pub fn parse(s: []const u8) ?Key {
    var m: Key = 0;
    var rest = s;
    while (rest.len > 2 and rest[1] == '-') {
        switch (rest[0]) {
            'C' => m |= ctrl,
            'M' => m |= alt,
            'S' => m |= shift,
            else => break,
        }
        rest = rest[2..];
    }
    for (names) |e| if (std.mem.eql(u8, e.n, rest)) return e.k | m;
    if (std.mem.eql(u8, rest, "<escape>")) return esc | m;
    if (std.mem.eql(u8, rest, "<return>")) return enter | m;
    if (std.mem.eql(u8, rest, "<tab>")) return tab | m;
    if (std.mem.eql(u8, rest, "<backspace>")) return backspace | m;
    if (rest.len > 3 and rest[0] == '<' and rest[1] == 'f' and rest[rest.len - 1] == '>') {
        const num = std.fmt.parseInt(u32, rest[2 .. rest.len - 1], 10) catch return null;
        if (num >= 1 and num <= 12) return (f1 + num - 1) | m;
    }
    const v = std.unicode.Utf8View.init(rest) catch return null;
    var it = v.iterator();
    const c = it.nextCodepoint() orelse return null;
    if (it.nextCodepoint() != null) return null;
    return @as(Key, c) | m;
}

/// Parses a sequence of names separated by spaces ("SPC w j").
pub fn parseSeq(s: []const u8, out: []Key) ?[]Key {
    var n: usize = 0;
    var it = std.mem.tokenizeScalar(u8, s, ' ');
    while (it.next()) |tok| {
        if (n >= out.len) return null;
        out[n] = parse(tok) orelse return null;
        n += 1;
    }
    return out[0..n];
}

/// Appends k to a macro register's bytes.
pub fn encode(k: Key, out: *std.ArrayList(u8), a: std.mem.Allocator) !void {
    const c = cp(k);
    if (k & mods == ctrl and c >= 'a' and c <= 'z' and c != 'h' and c != 'i' and c != 'j' and c != 'm') {
        return out.append(a, @intCast(c - 'a' + 1));
    }
    if (k == esc) return out.append(a, 0x1b);
    if (k == enter) return out.append(a, '\r');
    if (k == tab) return out.append(a, '\t');
    if (k == backspace) return out.append(a, 0x7f);
    if (k & mods == 0 and c < special and c >= 0x20 and c != 0x7f) {
        var buf: [4]u8 = undefined;
        const len = std.unicode.utf8Encode(@intCast(c), &buf) catch return;
        return out.appendSlice(a, buf[0..len]);
    }
    try out.append(a, 0xFF);
    try out.appendSlice(a, &std.mem.toBytes(k));
}

/// The keys of a register's bytes.
pub fn decode(bytes: []const u8, out: *std.ArrayList(Key), a: std.mem.Allocator) !void {
    var i: usize = 0;
    while (i < bytes.len) {
        const c = bytes[i];
        if (c == 0xFF and i + 5 <= bytes.len) {
            try out.append(a, std.mem.bytesToValue(u32, bytes[i + 1 .. i + 5]));
            i += 5;
            continue;
        }
        if (c == 0x1b) {
            try out.append(a, esc);
        } else if (c == '\r' or c == '\n') {
            try out.append(a, enter);
        } else if (c == '\t') {
            try out.append(a, tab);
        } else if (c == 0x7f or c == 0x08) {
            try out.append(a, backspace);
        } else if (c < 0x20) {
            try out.append(a, ctrlKey(c + 'a' - 1));
        } else {
            const n = std.unicode.utf8ByteSequenceLength(c) catch 1;
            if (i + n <= bytes.len) {
                const v = std.unicode.utf8Decode(bytes[i .. i + n]) catch c;
                try out.append(a, v);
                i += n;
                continue;
            }
            try out.append(a, c);
        }
        i += 1;
    }
}

/// Parses Vim notation ("ihello<Esc>", "<C-r>", "<CR>") into keys,
/// for tests, :normal and the headless driver.
pub fn parseVim(s: []const u8, out: *std.ArrayList(Key), a: std.mem.Allocator) !void {
    var i: usize = 0;
    while (i < s.len) {
        if (s[i] == '<') {
            if (std.mem.indexOfScalarPos(u8, s, i, '>')) |j| {
                const inner = s[i + 1 .. j];
                if (vimName(inner)) |k| {
                    try out.append(a, k);
                    i = j + 1;
                    continue;
                }
            }
        }
        // A sequence cut by the end is its lead byte: utf8Decode asserts on a short one.
        const n: usize = if (std.unicode.utf8ByteSequenceLength(s[i])) |m| (if (i + m <= s.len) m else 1) else |_| 1;
        const v = if (n == 1) s[i] else std.unicode.utf8Decode(s[i .. i + n]) catch s[i];
        try out.append(a, v);
        i += n;
    }
}

fn vimName(n: []const u8) ?Key {
    const eqi = std.ascii.eqlIgnoreCase;
    if (eqi(n, "esc")) return esc;
    if (eqi(n, "cr") or eqi(n, "enter") or eqi(n, "return")) return enter;
    if (eqi(n, "tab")) return tab;
    if (eqi(n, "bs")) return backspace;
    if (eqi(n, "del")) return delete;
    if (eqi(n, "space")) return ' ';
    if (eqi(n, "lt")) return '<';
    if (eqi(n, "left")) return left;
    if (eqi(n, "right")) return right;
    if (eqi(n, "up")) return up;
    if (eqi(n, "down")) return down;
    if (eqi(n, "home")) return home;
    if (eqi(n, "end")) return end;
    if (n.len == 3 and (n[0] == 'C' or n[0] == 'c') and n[1] == '-') return ctrlKey(std.ascii.toLower(n[2]));
    if (n.len == 3 and (n[0] == 'M' or n[0] == 'm' or n[0] == 'A') and n[1] == '-') return @as(Key, n[2]) | alt;
    return null;
}

const test_seed = @import("core/test_seed.zig");

test "names round trip" {
    var buf: [32]u8 = undefined;
    for ([_][]const u8{ "C-h", "M-x", "SPC", "RET", "a", "<left>", "C-M-k", "<f5>" }) |s| {
        const k = parse(s).?;
        try std.testing.expectEqualStrings(s, name(k, &buf));
    }
}

test "macro bytes round trip" {
    const a = std.testing.allocator;
    var bytes: std.ArrayList(u8) = .empty;
    defer bytes.deinit(a);
    const ks = [_]Key{ 'i', 0xE9, esc, ctrlKey('r'), left | ctrl, enter, ' ' };
    for (ks) |k| try encode(k, &bytes, a);
    var back: std.ArrayList(Key) = .empty;
    defer back.deinit(a);
    try decode(bytes.items, &back, a);
    try std.testing.expectEqualSlices(Key, &ks, back.items);
}

test "property: keys parse/name and encode/decode roundtrip + malformed parse rejection" {
    const a = std.testing.allocator;
    const seed = test_seed.get(601);
    errdefer test_seed.report(seed);
    var prng = std.Random.DefaultPrng.init(seed);
    const r = prng.random();

    // Base keys that have canonical Doom names: printable ASCII, UTF-8, specials, F1..F12.
    var pool_keys: std.ArrayList(Key) = .empty;
    defer pool_keys.deinit(a);
    for (names) |e| try pool_keys.append(a, e.k);
    for (0..12) |fi| try pool_keys.append(a, f1 + @as(Key, @intCast(fi)));
    for ([_]Key{ 'a', 'z', 'A', 'Z', '0', '9', '/', ':', '!', 0xE9, 0x3BB, 0x20AC, 0x65E5, 0x1F600 }) |c| try pool_keys.append(a, c);

    const mod_combos = [_]u32{ 0, ctrl, alt, shift, ctrl | alt, ctrl | shift, alt | shift, ctrl | alt | shift };
    var name_buf: [32]u8 = undefined;

    // 1. Exhaustive parse(name(k)) == k across every key x modifier combination.
    for (pool_keys.items) |base| {
        for (mod_combos) |m| {
            const k = base | m;
            const nm = name(k, &name_buf);
            try std.testing.expect(nm.len > 0);
            try std.testing.expectEqual(@as(?Key, k), parse(nm));
        }
    }

    // 2. Random encode/decode stream roundtrip (including C-h, C-i, C-j, C-m, 0x7f).
    var enc_pool: std.ArrayList(Key) = .empty;
    defer enc_pool.deinit(a);
    try enc_pool.appendSlice(a, pool_keys.items);
    for ([_]Key{ 'h', 'i', 'j', 'm', 'a', 'r', 'z' }) |c| try enc_pool.append(a, ctrlKey(@intCast(c)));
    try enc_pool.append(a, 0x7f);

    const trials = test_seed.scale(200);
    var bytes: std.ArrayList(u8) = .empty;
    defer bytes.deinit(a);
    var seq: std.ArrayList(Key) = .empty;
    defer seq.deinit(a);
    var decoded: std.ArrayList(Key) = .empty;
    defer decoded.deinit(a);
    for (0..trials) |_| {
        bytes.clearRetainingCapacity();
        seq.clearRetainingCapacity();
        decoded.clearRetainingCapacity();
        const n = 1 + r.uintLessThan(usize, 30);
        for (0..n) |_| {
            const base = enc_pool.items[r.uintLessThan(usize, enc_pool.items.len)];
            const m = mod_combos[r.uintLessThan(usize, mod_combos.len)];
            const k = base | m;
            try seq.append(a, k);
            try encode(k, &bytes, a);
        }
        try decode(bytes.items, &decoded, a);
        try std.testing.expectEqualSlices(Key, seq.items, decoded.items);
    }

    // 3. Reject direction: malformed key names must return null.
    for ([_][]const u8{
        "",         "C-",       "M-",       "S-",       "C-M-",
        "<f0>",     "<f13>",    "<f1X",     "<f12X",    "<f>",
        "<f-1>",    "ab",       "C-ab",     "<unknown>", "\xff",
        "C-\xff",   "SPC ",     " SPC",
    }) |bad| {
        try std.testing.expectEqual(@as(?Key, null), parse(bad));
    }
}
