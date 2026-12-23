//! Refuses to build a VM without frame pointers, which crashes at its first
//! stack walk (see src/stack.rs). Cargo drops the flag in .cargo/config.toml
//! without a word if RUSTFLAGS is set or if it isn't run in this directory,
//! and a build script can't add it.
fn main() {
    println!("cargo::rerun-if-changed=build.rs");
    println!("cargo::rerun-if-env-changed=RUSTFLAGS");
    let flags = std::env::var("CARGO_ENCODED_RUSTFLAGS").unwrap_or_default();
    // "-C", "name=value" or "-Cname=value"; the last one counts.
    let last = flags.split('\x1f').filter_map(|f| f.strip_prefix("-C").unwrap_or(f).trim().strip_prefix("force-frame-pointers")).last();
    if !matches!(last, Some("" | "=yes" | "=y" | "=on" | "=true")) {
        println!("cargo::error=jvm8 needs frame pointers: without them it crashes as soon as it runs.");
        println!("cargo::error=Run cargo inside the jvm8 directory, whose .cargo/config.toml turns them on, and without RUSTFLAGS,");
        println!("cargo::error=or add them to your own flags: RUSTFLAGS=\"$RUSTFLAGS -C force-frame-pointers=yes\"");
    }
}
