//! Folds: ranges of lines a window skips.
//! A buffer keeps each fold as the position of the line it hangs on,
//! moved by edits (buffer.zig); which lines it hides is worked out from the
//! text when the text changes (org.foldRange), so a fold never holds a stale
//! range. These are pure helpers over the sorted, disjoint hidden ranges.
const std = @import("std");

/// Lines a..z, both hidden.
pub const Range = struct { a: u64, z: u64 };

/// The hidden range holding line l, if any.
pub fn at(hidden: []const Range, l: u64) ?Range {
    var lo: usize = 0;
    var hi: usize = hidden.len;
    while (lo < hi) {
        const m = (lo + hi) / 2;
        if (hidden[m].z < l) lo = m + 1 else hi = m;
    }
    if (lo < hidden.len and hidden[lo].a <= l) return hidden[lo];
    return null;
}

/// The first visible line after l (l + 1 when nothing is hidden).
pub fn next(hidden: []const Range, l: u64) u64 {
    const n = l +| 1;
    return if (at(hidden, n)) |r| r.z +| 1 else n;
}

/// The last visible line before l, or l if no visible line precedes it.
pub fn prev(hidden: []const Range, l: u64) u64 {
    if (l == 0) return 0;
    const p = l - 1;
    if (at(hidden, p)) |r| {
        if (r.a == 0) return l;
        return r.a - 1;
    }
    return p;
}

/// The visible line n visible lines above l (stopping at the topmost visible line).
pub fn back(hidden: []const Range, l: u64, n: u64) u64 {
    var x = l;
    var k: u64 = 0;
    while (k < n and x > 0) : (k += 1) {
        const y = prev(hidden, x);
        if (y == x) break;
        x = y;
    }
    return x;
}

/// The visible line n visible lines below l, at most last.
pub fn forward(hidden: []const Range, l: u64, n: u64, last: u64) u64 {
    var x = l;
    var k: u64 = 0;
    while (k < n) : (k += 1) {
        const y = next(hidden, x);
        if (y <= x or y > last) break;
        x = y;
    }
    return x;
}

/// How many visible lines lie in [a, b).
pub fn count(hidden: []const Range, a: u64, b: u64) u64 {
    if (b <= a) return 0;
    var n = b - a;
    for (hidden) |r| {
        if (r.a > r.z or r.z < a or r.a >= b) continue;
        n -|= @min(r.z, b - 1) - @max(r.a, a) + 1;
    }
    return n;
}

/// Sorts ranges and merges the ones that overlap or nest, in place.
pub fn normalize(rs: *std.ArrayList(Range)) void {
    std.mem.sort(Range, rs.items, {}, struct {
        fn lt(_: void, x: Range, y: Range) bool {
            return x.a < y.a;
        }
    }.lt);
    var w: usize = 0;
    for (rs.items) |r| {
        if (r.a > r.z) continue;
        if (w > 0 and r.a <= rs.items[w - 1].z +| 1) {
            rs.items[w - 1].z = @max(rs.items[w - 1].z, r.z);
        } else {
            rs.items[w] = r;
            w += 1;
        }
    }
    rs.shrinkRetainingCapacity(w);
}

test "fold walks visible lines" {
    const h = [_]Range{ .{ .a = 2, .z = 4 }, .{ .a = 8, .z = 8 } };
    try std.testing.expectEqual(@as(u64, 5), next(&h, 1));
    try std.testing.expectEqual(@as(u64, 1), prev(&h, 5));
    try std.testing.expectEqual(@as(u64, 9), next(&h, 7));
    try std.testing.expectEqual(@as(u64, 0), back(&h, 5, 3));
    try std.testing.expectEqual(@as(u64, 9), forward(&h, 1, 4, 20));
    try std.testing.expectEqual(@as(u64, 6), count(&h, 0, 10));
    try std.testing.expect(at(&h, 3) != null);
    try std.testing.expect(at(&h, 5) == null);
    var rs: std.ArrayList(Range) = .empty;
    defer rs.deinit(std.testing.allocator);
    try rs.appendSlice(std.testing.allocator, &.{ .{ .a = 5, .z = 9 }, .{ .a = 1, .z = 2 }, .{ .a = 6, .z = 7 }, .{ .a = 3, .z = 3 } });
    normalize(&rs);
    try std.testing.expectEqualSlices(Range, &.{ .{ .a = 1, .z = 3 }, .{ .a = 5, .z = 9 } }, rs.items);
}

test "fold helpers agree with a walk over a bitmap" {
    var prng = std.Random.DefaultPrng.init(7);
    const r = prng.random();
    const a = std.testing.allocator;
    var t: usize = 0;
    while (t < 500) : (t += 1) {
        var bits: [40]bool = undefined;
        for (&bits) |*b| b.* = r.uintLessThan(u8, 3) == 0;
        bits[0] = false;
        var rs: std.ArrayList(Range) = .empty;
        defer rs.deinit(a);
        var i: u64 = 0;
        while (i < bits.len) : (i += 1) if (bits[i]) {
            var j = i;
            while (j + 1 < bits.len and bits[j + 1]) j += 1;
            try rs.append(a, .{ .a = i, .z = j });
            i = j;
        };
        for (0..bits.len) |l| {
            try std.testing.expectEqual(bits[l], at(rs.items, l) != null);
            var n: u64 = l + 1;
            while (n < bits.len and bits[n]) n += 1;
            try std.testing.expectEqual(n, next(rs.items, l));
            var c: u64 = 0;
            for (bits[0..l]) |b| {
                if (!b) c += 1;
            }
            try std.testing.expectEqual(c, count(rs.items, 0, l));
        }
    }
}
