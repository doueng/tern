const std = @import("std");

// Tern: one static libc-free binary, the editor core in Zig with snabb
// linked in as a module, so config code and the core share one heap and
// one thread.
//
//   zig build -p build --release      build/tern, ReleaseSafe (assertions on)
//   zig build test                    unit, model and property tests (Zig)
//
// deps/snabb is snabb's source (a link to a checkout; check.sh makes it).
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{ .default_target = .{ .abi = .musl, .cpu_model = .native } });
    const optimize = b.standardOptimizeOption(.{ .preferred_optimize_mode = .safe });
    const tracy = b.option(bool, "tracy", "Tracy zones (virke's trace module)") orelse false;
    // .tracy too, so snabb's virke is Tern's and sys exists once.
    const snabb_dep = b.dependency("snabb", .{ .target = target, .release = optimize != .debug, .sqlite_enabled = false, .tracy = tracy });
    const snabb = snabb_dep.module("snabb");

    // search.zig uses snabb's pure-Zig regex engine directly.
    const regex_engine = snabb_dep.module("regex_engine");

    // sys, the posix wrappers, is virke's (github.com/doueng/virke), shared
    // with snabb, segel and skal; build.zig.zon pins it.
    // -Dprofile keeps symbols and frame pointers (perf, samply); -Dtracy
    // turns on the Tracy zones (frame, layout, flush) of virke's trace
    // module. docs/zig-perf-tooling.html in ~/guix.
    const prof = @import("virke").profileOption(b);
    const virke = b.dependency("virke", .{ .target = target, .optimize = optimize, .tracy = tracy });
    const virke_sgtg2 = b.dependency("virke_sgtg2", .{ .target = target, .optimize = optimize });
    const sys = snabb.import_table.get("sys").?;
    const trace = snabb.import_table.get("trace").?;
    const sgtg2 = virke_sgtg2.module("sgtg2");

    const mod = b.createModule(.{
        .root_source_file = b.path("src/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = false,
        .stack_protector = false,
        .strip = if (prof) |p| p.strip else b.option(bool, "strip", "strip debug info (default false)"),
        .omit_frame_pointer = if (prof) |p| p.omit_frame_pointer else null,
    });
    mod.addImport("trace", trace);
    mod.addImport("snabb", snabb);
    mod.addImport("regex_engine", regex_engine);
    mod.addImport("sys", sys);
    mod.addImport("sgtg2", sgtg2);
    mod.addImport("malm_rt", virke.module("malm_rt"));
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
        .link_libc = false,
    });
    tmod.addImport("snabb", snabb);
    tmod.addImport("regex_engine", regex_engine);
    tmod.addImport("sys", sys);
    tmod.addImport("trace", trace);
    tmod.addImport("sgtg2", sgtg2);
    tmod.addImport("malm_rt", virke.module("malm_rt"));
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

    // Malm modules: malm emit-module compiles each .malm to the Zig module
    // beside it, which stays checked in so a build (Guix's too) needs no malm.
    // `zig build malm` regenerates them; `zig build malm-verify` runs Z3.
    const malm_bin = b.option([]const u8, "malm", "the malm command (default: malm on PATH)") orelse "malm";
    const proved_elide = b.option(bool, "proved-elide", "elide ReleaseSafe runtime checks inside unconditionally Z3-proved Malm functions") orelse false;
    const malm_step = b.step("malm", "Regenerate the Zig modules of tern's Malm sources");
    for (malm_modules) |m| {
        const gen = if (proved_elide)
            b.addSystemCommand(&.{ malm_bin, "emit-module", m[0], "-o", m[1], "--rt", "malm_rt", "--proved-elide" })
        else
            b.addSystemCommand(&.{ malm_bin, "emit-module", m[0], "-o", m[1], "--rt", "malm_rt" });
        gen.setCwd(b.path("."));
        gen.has_side_effects = true;
        malm_step.dependOn(&gen.step);
    }

    const malm_verify_step = b.step("malm-verify", "Run Z3 formal verification + verdict manifests across tern's verified Malm modules");
    for (verified_malm_modules) |src| {
        const v = b.addSystemCommand(&.{ malm_bin, "verify", src, "-I", "src", "--manifest" });
        v.setCwd(b.path("."));
        v.has_side_effects = true;
        malm_verify_step.dependOn(&v.step);
    }
}

/// Core pure/verified Malm modules gated by `zig build malm-verify`.
pub const verified_malm_modules = [_][]const u8{
    "src/core/fold_core.malm",
    "src/vim/motion_kernel.malm",
};

/// Each Malm source and the Zig module malm emit-module makes of it.
pub const malm_modules = [_][2][]const u8{
    .{ "src/core/fold_core.malm", "src/core/fold_core_malm.zig" },
    .{ "src/vim/motion_kernel.malm", "src/vim/motion_kernel_malm.zig" },
};
