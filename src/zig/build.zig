const std = @import("std");
// Although this function looks imperative, it does not perform the build
// directly and instead it mutates the build graph (`b`) that will be then
// executed by an external runner. The functions in `std.Build` implement a DSL
// for defining build steps and express dependencies between them, allowing the
// build runner to parallelize the build automatically (and the cache system to
// know when a step doesn't need to be re-run).
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{});
    const optimize = b.standardOptimizeOption(.{});

    var mod = b.createModule(.{
        // The root source file is the "entry point" of this module. Users of
        // this module will only be able to access public declarations contained
        // in this file, which means that if you have declarations that you
        // intend to expose to consumers that were defined in other files part
        // of this module, you will have to make sure to re-export them from
        // the root file.
        .root_source_file = b.path("src/root.zig"),
        // Later on we'll use this module as the root module of a test executable
        // which requires us to specify a target.
        .target = target,
        .optimize = optimize,
    });

    const dep = b.dependency("rigzig_api", .{ .target = target, .optimize = optimize });
    // const dep2 = b.dependency("rbindings", .{ .target = target, .optimize = optimize });
    mod.addImport("rigzig", dep.module("rigzig_api"));
    mod.addImport("rbindings", dep.module("rbindings"));
    const lib = b.addLibrary(.{ .name = "plyxp", .root_module = mod, .linkage = .static });
    // b.step("build-dependencies", "Build dependencies");
    b.installArtifact(lib);
}
