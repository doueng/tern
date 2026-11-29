const std = @import("std");

// Tern: one static binary, the editor core in Zig with fastbb (T249)
// linked in as a module, so config code and the core share one heap and
// one thread (docs/design.html, step 11).
//
//   zig build -p build --release      build/tern, ReleaseSafe (assertions on)
//   zig build test                    unit, model and property tests (Zig)
//
// deps/fastbb is fastbb's source (a link to a checkout; check.sh makes
// it). -Dpcre2=DIR, -Dsqlite=DIR and -Dzlib=DIR as fastbb's own build.
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{ .default_target = .{ .abi = .musl, .cpu_model = .native } });
    const optimize = b.standardOptimizeOption(.{ .preferred_optimize_mode = .ReleaseSafe });
    const home = b.graph.env_map.get("HOME") orelse "/";
    const pcre2_dir = b.option([]const u8, "pcre2", "unpacked pcre2 source directory") orelse
        b.pathJoin(&.{ home, ".cache/fastbb/src/pcre2-10.47" });
    const sqlite_dir = b.option([]const u8, "sqlite", "unpacked sqlite-autoconf source directory") orelse
        b.pathJoin(&.{ home, ".cache/fastbb/src/sqlite-autoconf-3530400" });
    const zlib_dir = b.option([]const u8, "zlib", "unpacked zlib source directory") orelse
        b.pathJoin(&.{ home, ".cache/fastbb/src/zlib-1.3.1" });
    const fastbb_dep = b.dependency("fastbb", .{ .target = target, .release = optimize != .Debug, .pcre2 = pcre2_dir, .sqlite = sqlite_dir, .zlib = zlib_dir });
    const fastbb = fastbb_dep.module("fastbb");

    // search.zig calls PCRE2 directly: the header as fastbb's build makes it.
    const gen = b.addWriteFiles();
    _ = gen.addCopyFile(.{ .cwd_relative = b.pathJoin(&.{ pcre2_dir, "src/pcre2.h.generic" }) }, "pcre2.h");

    const mod = b.createModule(.{
        .root_source_file = b.path("src/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        .stack_protector = false,
        .strip = b.option(bool, "strip", "strip debug info (default false)"),
    });
    mod.addImport("fastbb", fastbb);
    mod.addIncludePath(gen.getDirectory());
    const exe = b.addExecutable(.{ .name = "tern", .root_module = mod, .linkage = .static });

    // As fastbb: the raw binary boots from source, saves its image, and the
    // image goes on the end of a copy, so a start maps it (docs/decisions).
    const dump = b.addRunArtifact(exe);
    dump.addArg("--dump-image");
    const img = dump.addOutputFileArg("tern.img");
    const join = b.addSystemCommand(&.{ "sh", "-c", "cp \"$1\" \"$3\" && chmod u+w \"$3\" && truncate -s %65536 \"$3\" && cat \"$2\" >> \"$3\"", "_" });
    join.addArtifactArg(exe);
    join.addFileArg(img);
    const out = join.addOutputFileArg("tern");
    b.getInstallStep().dependOn(&b.addInstallFileWithDir(out, .prefix, "tern").step);

    const tmod = b.createModule(.{
        .root_source_file = b.path("src/tests.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
    });
    tmod.addImport("fastbb", fastbb);
    tmod.addIncludePath(gen.getDirectory());
    const tests = b.addTest(.{ .root_module = tmod });
    const run_tests = b.addRunArtifact(tests);
    b.step("test", "unit, model and property tests").dependOn(&run_tests.step);
}
