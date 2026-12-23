//! The specializing-tier tests with every body lowered to machine code on its
//! first run (`MUTSU_SPEC_NATIVE=1`, ADR-22989). By default only a body that
//! ran some thousand times is lowered, so the plain test run mostly checks
//! the Rust executor.
#![cfg(feature = "jit")]

use std::path::PathBuf;
use std::process::Command;

fn spec_tier_tests() -> Vec<PathBuf> {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut files: Vec<PathBuf> = [
        "t/oo/method",
        "t/oo/attribute",
        "t/routines",
        "t/routines/closure",
    ]
    .iter()
    .flat_map(|dir| std::fs::read_dir(root.join(dir)).expect("test directory"))
    .map(|entry| entry.expect("directory entry").path())
    .filter(|p| {
        p.file_name()
            .and_then(|n| n.to_str())
            .is_some_and(|n| n.contains("spec-tier") && n.ends_with(".t"))
    })
    .collect();
    files.sort();
    files
}

#[test]
fn spec_tier_tests_pass_with_every_body_lowered() {
    let files = spec_tier_tests();
    assert!(files.len() > 20, "found only {} files", files.len());
    let failed: Vec<String> = files
        .iter()
        .filter_map(|file| {
            let out = Command::new(env!("CARGO_BIN_EXE_mutsu"))
                .arg(file)
                .env("MUTSU_SPEC_NATIVE", "1")
                .output()
                .expect("run mutsu");
            let stdout = String::from_utf8_lossy(&out.stdout);
            let bad: Vec<&str> = stdout.lines().filter(|l| l.starts_with("not ok")).collect();
            (!out.status.success() || !bad.is_empty())
                .then(|| format!("{}: {} {bad:?}", file.display(), out.status))
        })
        .collect();
    assert!(failed.is_empty(), "{failed:#?}");
}
