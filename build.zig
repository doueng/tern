const std = @import("std");

// Tern: one static binary, the editor core in Zig with snabb
// linked in as a module, so config code and the core share one heap and
// one thread.
//
//   zig build -p build --release      build/tern, ReleaseSafe (assertions on)
//   zig build test                    unit, model and property tests (Zig)
//
// deps/snabb is snabb's source (a link to a checkout; check.sh makes
// it). -Dpcre2=DIR, -Dsqlite=DIR, -Dzlib=DIR and -Dcdeps=FILE as snabb's own build.
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{ .default_target = .{ .abi = .musl, .cpu_model = .native } });
    const optimize = b.standardOptimizeOption(.{ .preferred_optimize_mode = .safe });
    const home = b.graph.environ_map.get("HOME") orelse "/";
    const pcre2_dir = b.option([]const u8, "pcre2", "unpacked pcre2 source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/pcre2-10.47" });
    const sqlite_dir = b.option([]const u8, "sqlite", "unpacked sqlite-autoconf source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/sqlite-autoconf-3530400" });
    const zlib_dir = b.option([]const u8, "zlib", "unpacked zlib source directory") orelse
        b.pathJoin(&.{ home, ".cache/snabb/src/zlib-1.3.1" });
    const tracy = b.option(bool, "tracy", "Tracy zones (virke's trace module)") orelse false;
    const cdeps = b.option([]const u8, "cdeps", "prebuilt libsnabbc.a (snabb's zig build cdeps)");
    // .tracy too, so snabb's virke is Tern's and sys exists once.
    const snabb_dep = b.dependency("snabb", .{ .target = target, .release = optimize != .debug, .pcre2 = pcre2_dir, .sqlite = sqlite_dir, .zlib = zlib_dir, .tracy = tracy, .cdeps = cdeps });
    const snabb = snabb_dep.module("snabb");

    // search.zig calls PCRE2 directly: pcre2.h as snabb's build translates it.
    const pcre2_c = snabb_dep.module("pcre2_c");

    // sys, the posix wrappers, is virke's (github.com/doueng/virke), shared
    // with snabb, segel and skal; build.zig.zon pins it.
    // -Dprofile keeps symbols and frame pointers (perf, samply); -Dtracy
    // turns on the Tracy zones (frame, layout, flush) of virke's trace
    // module. docs/zig-perf-tooling.html in ~/guix.
    const prof = @import("virke").profileOption(b);
    const virke = b.dependency("virke", .{ .target = target, .optimize = optimize, .tracy = tracy });
    const virke_sgtg2 = b.dependency("virke_sgtg2", .{ .target = target, .optimize = optimize });
    const sys = virke.module("sys");
    const trace = virke.module("trace");
    const sgtg2 = virke_sgtg2.module("sgtg2");

    const mod = b.createModule(.{
        .root_source_file = b.path("src/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        .stack_protector = false,
        .strip = if (prof) |p| p.strip else b.option(bool, "strip", "strip debug info (default false)"),
        .omit_frame_pointer = if (prof) |p| p.omit_frame_pointer else null,
    });
    mod.addImport("trace", trace);
    mod.addImport("snabb", snabb);
    mod.addImport("pcre2_c", pcre2_c);
    mod.addImport("sys", sys);
    mod.addImport("sgtg2", sgtg2);
    mod.addCSourceFile(.{ .file = b.path("src/hotswap_guard.c"), .flags = &.{"-std=c11"} });
    const exe = b.addExecutable(.{ .name = "tern", .root_module = mod, .linkage = .static });

    // As snabb: the raw binary boots from source, saves its image, and the
    // image goes on the end of a copy, so a start maps it.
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
    tmod.addImport("snabb", snabb);
    tmod.addImport("pcre2_c", pcre2_c);
    tmod.addImport("sys", sys);
    tmod.addImport("trace", trace);
    tmod.addImport("sgtg2", sgtg2);
    tmod.addCSourceFile(.{ .file = b.path("src/hotswap_guard.c"), .flags = &.{"-std=c11"} });
    const tests = b.addTest(.{ .root_module = tmod });
    const run_tests = b.addRunArtifact(tests);
    // ZIG_SEED / TERN_TEST_SEED / TERN_PBT_SCALE (src/core/test_seed.zig) change the cases
    // without changing the build cache key, so a seeded or scaled run always executes.
    if (b.graph.environ_map.get("ZIG_SEED") != null or
        b.graph.environ_map.get("TERN_TEST_SEED") != null or
        b.graph.environ_map.get("TERN_PBT_SCALE") != null)
    {
        run_tests.has_side_effects = true;
    }
    const test_step = b.step("test", "unit, model and property tests, and that Tern reaches into no other project");
    test_step.dependOn(&run_tests.step);
    // deps/snabb and deps/virke until pinned packages are pushed.
    test_step.dependOn(@import("virke").guard(b, virke, &.{ "deps/snabb", "deps/virke" }));

    // The benchmarks (bench/main.zig) on the piece table as Tern ships it,
    // ReleaseSafe: zig build bench, perf, check-allocations and profile
    // (virke's benchSteps); bench/baseline.json is the gate's baseline.
    @import("virke").benchSteps(b, virke, .{
        .project = "tern",
        .root_source_file = b.path("bench/main.zig"),
        .target = target,
        .optimize = .ReleaseSafe,
        .imports = &.{.{ .name = "piece", .module = b.createModule(.{
            .root_source_file = b.path("src/core/piece.zig"),
            .target = target,
            .optimize = .ReleaseSafe,
            .strip = false,
            .omit_frame_pointer = false,
        }) }},
        .sizes = &.{.{ .name = "tern", .artifact = exe }},
    });
}
