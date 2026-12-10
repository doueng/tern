//! The terminal: raw mode, the alternate screen, size, and input bytes
//! decoded into keys (CSI and SS3 sequences, Alt as an ESC prefix,
//! bracketed paste). Output goes through one buffer written once a frame.
const std = @import("std");
const sys = @import("sys");
const posix = std.posix;
const keys = @import("../keys.zig");
const Key = keys.Key;

pub const out_max = 1 << 20;
pub var out: [out_max]u8 = undefined;
pub var out_len: usize = 0;
/// Bytes written to the terminal since start, for the perf gates.
pub var written: u64 = 0;

var orig: ?posix.termios = null;
pub var resized = std.atomic.Value(bool).init(false);

/// Bytes read and not yet decoded.
var in_buf: [64 * 1024]u8 = undefined;
var in_len: usize = 0;
/// The text of the last bracketed paste.
pub var paste: std.ArrayList(u8) = .empty;

const gpa = std.heap.page_allocator;

fn onWinch(_: posix.SIG) callconv(.c) void {
    resized.store(true, .release);
}

pub fn enter() !void {
    const t = try posix.tcgetattr(posix.STDIN_FILENO);
    orig = t;
    var raw = t;
    raw.iflag.BRKINT = false;
    raw.iflag.ICRNL = false;
    raw.iflag.INPCK = false;
    raw.iflag.ISTRIP = false;
    raw.iflag.IXON = false;
    raw.oflag.OPOST = false;
    raw.cflag.CSIZE = .CS8;
    raw.lflag.ECHO = false;
    raw.lflag.ICANON = false;
    raw.lflag.IEXTEN = false;
    raw.lflag.ISIG = false;
    raw.cc[@backingInt(posix.V.MIN)] = 0;
    raw.cc[@backingInt(posix.V.TIME)] = 0;
    try posix.tcsetattr(posix.STDIN_FILENO, .FLUSH, raw);
    const act = posix.Sigaction{ .handler = .{ .handler = onWinch }, .mask = posix.sigemptyset(), .flags = 0 };
    posix.sigaction(posix.SIG.WINCH, &act, null);
    // Alternate screen, bracketed paste, keypad off, clear.
    write("\x1b[?1049h\x1b[?2004h\x1b[H\x1b[2J");
    flush();
}

pub fn leave() void {
    write("\x1b[0m\x1b[?2004l\x1b[?25h\x1b[2 q\x1b[?1049l");
    flush();
    if (orig) |t| posix.tcsetattr(posix.STDIN_FILENO, .FLUSH, t) catch {};
    orig = null;
}

pub fn size() struct { rows: u16, cols: u16 } {
    var ws: posix.winsize = undefined;
    const rc = posix.system.ioctl(posix.STDOUT_FILENO, posix.T.IOCGWINSZ, @intFromPtr(&ws));
    if (rc != 0 or ws.row == 0 or ws.col == 0) return .{ .rows = 24, .cols = 80 };
    return .{ .rows = ws.row, .cols = ws.col };
}

pub fn write(s: []const u8) void {
    if (out_len + s.len > out.len) flush();
    const n = @min(s.len, out.len);
    @memcpy(out[out_len..][0..n], s[0..n]);
    out_len += n;
}

pub fn print(comptime fmt: []const u8, args: anytype) void {
    var b: [256]u8 = undefined;
    write(std.fmt.bufPrint(&b, fmt, args) catch return);
}

pub fn flush() void {
    var at: usize = 0;
    while (at < out_len) {
        const n = sys.write(posix.STDOUT_FILENO, out[at..out_len]) catch break;
        at += n;
    }
    written += at;
    out_len = 0;
}

/// Reads what stdin has without waiting; true when bytes came.
pub fn fill() bool {
    if (in_len >= in_buf.len) return true;
    const n = posix.read(posix.STDIN_FILENO, in_buf[in_len..]) catch return false;
    in_len += n;
    return n > 0;
}

pub fn pending() bool {
    return in_len > 0;
}

fn consume(n: usize) void {
    std.mem.copyForwards(u8, in_buf[0 .. in_len - n], in_buf[n..in_len]);
    in_len -= n;
}

fn csiMods(param: u32) u32 {
    // xterm: 1 + (shift 1, alt 2, ctrl 4).
    if (param < 2) return 0;
    const m = param - 1;
    var r: u32 = 0;
    if (m & 1 != 0) r |= keys.shift;
    if (m & 2 != 0) r |= keys.alt;
    if (m & 4 != 0) r |= keys.ctrl;
    return r;
}

fn tildeKey(n: u32) ?Key {
    return switch (n) {
        1, 7 => keys.home,
        2 => keys.insert,
        3 => keys.delete,
        4, 8 => keys.end,
        5 => keys.page_up,
        6 => keys.page_down,
        11...15 => keys.f1 + (n - 11),
        17...21 => keys.f1 + 5 + (n - 17),
        23, 24 => keys.f1 + 10 + (n - 23),
        else => null,
    };
}

/// The next key from the bytes read so far, or none. A lone ESC is the
/// Escape key only when nothing follows it in the same read (fill reads
/// what the terminal sent together).
pub fn next() Key {
    if (in_len == 0) return keys.none;
    const b = in_buf[0..in_len];
    if (b[0] != 0x1b) {
        var list: std.ArrayList(Key) = .empty;
        defer list.deinit(gpa);
        const n = if (b[0] < 0x80) 1 else @min(std.unicode.utf8ByteSequenceLength(b[0]) catch 1, b.len);
        keys.decode(b[0..n], &list, gpa) catch {};
        // Read before consume, which shifts the next bytes into b[0].
        const first = b[0];
        consume(n);
        if (list.items.len == 0) return keys.none;
        // C-SPC arrives as NUL.
        if (first == 0) return keys.ctrlKey(' ');
        // Ctrl+j arrives as LF; Enter is CR (ICRNL is off), so LF is the
        // key C-j, not RET: C-j moves focus down as C-k moves it up.
        if (first == '\n') return keys.ctrlKey('j');
        return list.items[0];
    }
    if (b.len == 1) {
        consume(1);
        return keys.esc;
    }
    if (b[1] == '[') return csi(b);
    if (b[1] == 'O' and b.len >= 3) {
        // Read before consume, which shifts the following bytes into b[0..].
        const code = b[2];
        consume(3);
        return switch (code) {
            'A' => keys.up,
            'B' => keys.down,
            'C' => keys.right,
            'D' => keys.left,
            'H' => keys.home,
            'F' => keys.end,
            'P'...'S' => keys.f1 + (code - 'P'),
            else => keys.none,
        };
    }
    // Alt: ESC then the key.
    consume(1);
    const k = next();
    if (k == keys.none or k == keys.esc) return keys.esc;
    return k | keys.alt;
}

fn csi(b: []const u8) Key {
    var i: usize = 2;
    var params: [4]u32 = .{ 0, 0, 0, 0 };
    var np: usize = 0;
    while (i < b.len and ((b[i] >= '0' and b[i] <= '9') or b[i] == ';')) : (i += 1) {
        if (b[i] == ';') {
            np = @min(np + 1, 3);
        } else {
            params[np] = params[np] *| 10 +| (b[i] - '0');
        }
    }
    if (i >= b.len) {
        consume(b.len);
        return keys.esc;
    }
    const fin = b[i];
    consume(i + 1);
    const m = csiMods(params[1]);
    const base: ?Key = switch (fin) {
        'A' => keys.up,
        'B' => keys.down,
        'C' => keys.right,
        'D' => keys.left,
        'H' => keys.home,
        'F' => keys.end,
        'Z' => keys.tab | keys.shift,
        '~' => blk: {
            if (params[0] == 200) {
                readPaste();
                break :blk keys.paste;
            }
            break :blk tildeKey(params[0]);
        },
        'u' => blk: {
            // CSI code ; mods u (fixterms).
            break :blk @as(Key, params[0]);
        },
        else => null,
    };
    const k = base orelse return keys.none;
    if (k == keys.paste) return k;
    return k | m;
}

/// The keys BYTES decode to, as next reads them from the terminal.
fn decodeAll(bytes: []const u8, a: std.mem.Allocator) ![]Key {
    @memcpy(in_buf[0..bytes.len], bytes);
    in_len = bytes.len;
    var ks: std.ArrayList(Key) = .empty;
    while (in_len > 0) try ks.append(a, next());
    return ks.toOwnedSlice(a);
}

test "Ctrl+j (LF) is C-j and Enter (CR) is RET; Ctrl+k and C-SPC as sent, also with bytes after them" {
    const a = std.testing.allocator;
    const ks = try decodeAll("\n\r\x0b\x00\x00x", a);
    defer a.free(ks);
    try std.testing.expectEqualSlices(Key, &.{ keys.ctrlKey('j'), keys.enter, keys.ctrlKey('k'), keys.ctrlKey(' '), keys.ctrlKey(' '), 'x' }, ks);
}

test "property: random streams of control, UTF-8, CSI, SS3 and Alt sequences decode identically regardless of following bytes" {
    const a = std.testing.allocator;
    const Token = struct { bytes: []const u8, key: Key };
    const tokens = [_]Token{
        .{ .bytes = "\n", .key = keys.ctrlKey('j') },
        .{ .bytes = "\r", .key = keys.enter },
        .{ .bytes = "\x00", .key = keys.ctrlKey(' ') },
        .{ .bytes = "\x0b", .key = keys.ctrlKey('k') },
        .{ .bytes = "\x09", .key = keys.tab },
        .{ .bytes = "a", .key = 'a' },
        .{ .bytes = "Z", .key = 'Z' },
        .{ .bytes = " ", .key = ' ' },
        .{ .bytes = "\xc3\xa9", .key = 0xe9 }, // é
        .{ .bytes = "\xce\xbb", .key = 0x3bb }, // λ
        .{ .bytes = "\xe2\x82\xac", .key = 0x20ac }, // €
        .{ .bytes = "\x1b[A", .key = keys.up },
        .{ .bytes = "\x1b[B", .key = keys.down },
        .{ .bytes = "\x1b[1;5C", .key = keys.right | keys.ctrl },
        .{ .bytes = "\x1b[1;3D", .key = keys.left | keys.alt },
        .{ .bytes = "\x1b[Z", .key = keys.tab | keys.shift },
        .{ .bytes = "\x1b[3~", .key = keys.delete },
        .{ .bytes = "\x1b[5~", .key = keys.page_up },
        .{ .bytes = "\x1b[106;5u", .key = 'j' | keys.ctrl },
        .{ .bytes = "\x1bOA", .key = keys.up },
        .{ .bytes = "\x1bOB", .key = keys.down },
        .{ .bytes = "\x1bOC", .key = keys.right },
        .{ .bytes = "\x1bOD", .key = keys.left },
        .{ .bytes = "\x1bOH", .key = keys.home },
        .{ .bytes = "\x1bOF", .key = keys.end },
        .{ .bytes = "\x1bOP", .key = keys.f1 },
        .{ .bytes = "\x1bOS", .key = keys.f1 + 3 },
        .{ .bytes = "\x1bj", .key = 'j' | keys.alt },
        .{ .bytes = "\x1bk", .key = 'k' | keys.alt },
    };
    var prng = std.Random.DefaultPrng.init(0x5eed1234);
    const rnd = prng.random();
    for (0..200) |_| {
        const count = rnd.intRangeAtMost(usize, 1, 35);
        var stream: std.ArrayList(u8) = .empty;
        defer stream.deinit(a);
        var expected: std.ArrayList(Key) = .empty;
        defer expected.deinit(a);
        for (0..count) |_| {
            const tok = tokens[rnd.uintLessThan(usize, tokens.len)];
            try stream.appendSlice(a, tok.bytes);
            try expected.append(a, tok.key);
        }
        const got = try decodeAll(stream.items, a);
        defer a.free(got);
        try std.testing.expectEqual(@as(usize, 0), in_len);
        try std.testing.expectEqualSlices(Key, expected.items, got);
    }
    // Arbitrary byte streams (excluding bracketed-paste start \x1b[200~ which polls stdin)
    // must always terminate and consume the entire buffer.
    for (0..200) |_| {
        const len = rnd.intRangeAtMost(usize, 1, 96);
        var buf: [96]u8 = undefined;
        rnd.bytes(buf[0..len]);
        if (std.mem.indexOf(u8, buf[0..len], "\x1b[200~") != null) continue;
        const got = try decodeAll(buf[0..len], a);
        defer a.free(got);
        try std.testing.expectEqual(@as(usize, 0), in_len);
    }
}

fn readPaste() void {
    paste.clearRetainingCapacity();
    const end_seq = "\x1b[201~";
    var guard: usize = 0;
    while (guard < 1 << 20) : (guard += 1) {
        if (std.mem.indexOf(u8, in_buf[0..in_len], end_seq)) |e| {
            paste.appendSlice(gpa, in_buf[0..e]) catch {};
            consume(e + end_seq.len);
            return;
        }
        // Keep all but a possible partial end marker, then read more.
        const keep = @min(in_len, end_seq.len - 1);
        paste.appendSlice(gpa, in_buf[0 .. in_len - keep]) catch {};
        consume(in_len - keep);
        var fds = [_]posix.pollfd{.{ .fd = posix.STDIN_FILENO, .events = posix.POLL.IN, .revents = 0 }};
        _ = posix.poll(&fds, 100) catch return;
        if (!fill()) return;
    }
}
