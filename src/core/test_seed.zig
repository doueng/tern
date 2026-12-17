//! Seeds and scale factor for Tern's randomized Zig tests.
//! Sits in core/ because piece.zig (which uses it) is also the bench's module root.
//! Each test keeps its own fixed default seed so `zig build test` is deterministic;
//! ZIG_SEED or TERN_TEST_SEED overrides them all to replay a failure or soak:
//!
//!   ZIG_SEED=42 zig build test
//!   TERN_TEST_SEED=42 TERN_PBT_SCALE=4 zig build test
//!
//! Tests call `const seed = test_seed.get(N); errdefer test_seed.report(seed);`
//! so any failing expectation prints the exact command that replays it.
const std = @import("std");

/// ZIG_SEED (preferred) or TERN_TEST_SEED when set (decimal or 0x hex), else default.
pub fn get(default: u64) u64 {
    const s = std.testing.environ.getPosix("ZIG_SEED") orelse
        std.testing.environ.getPosix("TERN_TEST_SEED") orelse
        return default;
    return std.fmt.parseInt(u64, s, 0) catch default;
}

/// Scales a base trial count by TERN_PBT_SCALE (default 1, clamped to 1..1000).
pub fn scale(base: usize) usize {
    const s = std.testing.environ.getPosix("TERN_PBT_SCALE") orelse return base;
    const mult = std.fmt.parseInt(usize, s, 10) catch return base;
    return base *| std.math.clamp(mult, 1, 1000);
}

/// Print how to replay the failing test's cases.
pub fn report(seed: u64) void {
    std.debug.print("\nreplay: ZIG_SEED={d} zig build test\n", .{seed});
}

/// Print replay info plus failing trial index and context.
pub fn reportCase(seed: u64, trial: usize, detail: []const u8) void {
    std.debug.print("\nreplay: ZIG_SEED={d} zig build test  (trial {d}: {s})\n", .{ seed, trial, detail });
}

test "get and scale fall back to defaults when unset" {
    if (std.testing.environ.getPosix("ZIG_SEED") == null and
        std.testing.environ.getPosix("TERN_TEST_SEED") == null)
    {
        try std.testing.expectEqual(@as(u64, 7), get(7));
    }
    if (std.testing.environ.getPosix("TERN_PBT_SCALE") == null) {
        try std.testing.expectEqual(@as(usize, 50), scale(50));
    }
}
