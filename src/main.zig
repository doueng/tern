//! tern: the editor. fastbb boots in this process (its embed hook), the
//! core's natives and Tern's Clojure go into the image, and the main
//! loop runs in Clojure (clj/tern/main.clj) on fastbb's evaluator thread.
//!
//!   tern [FILE...]                 edit
//!   tern --batch [EX]              headless: cases on stdin (headless.zig)
const std = @import("std");
const fastbb = @import("fastbb");
const headless = @import("headless.zig");

pub const tern_init = init;

fn init() anyerror!void {}

fn entry(args: []const [:0]const u8) anyerror!void {
    if (args.len >= 1 and std.mem.eql(u8, args[0], "--batch")) {
        return headless.batch(if (args.len >= 2) args[1] else "");
    }
    std.debug.print("tern: the terminal front end is stage 2\n", .{});
}

pub fn main() !void {
    fastbb.embed = .{ .init = init, .main = entry };
    return fastbb.main();
}
