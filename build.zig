const std = @import("std");

pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{});
    const optimize = b.standardOptimizeOption(.{});

    const exe = b.addExecutable(.{
        .name = "jvm8",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/main.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    b.installArtifact(exe);

    // libjvm.so for `java -XXaltjvm=<dir>` (OpenJDK 8 launcher).
    const lib = b.addLibrary(.{
        .linkage = .dynamic,
        .name = "jvm",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/libjvm.zig"),
            .target = target,
            .optimize = optimize,
            .pic = true,
            // The launcher process is a libc program: Java threads must be
            // pthreads so that they get libc's thread-local storage.
            .link_libc = true,
        }),
    });
    b.installArtifact(lib);

    const run_cmd = b.addRunArtifact(exe);
    run_cmd.step.dependOn(b.getInstallStep());
    run_cmd.addPassthruArgs();
    const run_step = b.step("run", "Run the JVM");
    run_step.dependOn(&run_cmd.step);

    const tests = b.addTest(.{ .root_module = exe.root_module });
    const test_step = b.step("test", "Run unit tests");
    test_step.dependOn(&b.addRunArtifact(tests).step);
}
