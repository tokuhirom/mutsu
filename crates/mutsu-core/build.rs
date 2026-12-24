//! Build script: a hash of the sources whose code decides what a
//! precompilation cache file holds, as `MUTSU_CORE_SOURCES`
//! (`precomp_codec::cache_version`).
//!
//! It replaces the format number that every pull request changing an AST node
//! or an opcode had to bump by hand, on the same line as every other one.

use std::collections::hash_map::DefaultHasher;
use std::hash::Hasher;
use std::path::{Path, PathBuf};

/// This crate's sources, the core modules it embeds, and the parser's (the AST).
/// A package from crates.io has only its own: there the crate version, which
/// pins the others exactly, names the rest.
const ROOTS: &[&str] = &["src", "bundled", "../mutsu-syntax/src"];

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    let mut hasher = DefaultHasher::new();
    for root in ROOTS {
        let root = Path::new(root);
        if !root.is_dir() {
            continue;
        }
        println!("cargo:rerun-if-changed={}", root.display());
        let mut files = Vec::new();
        collect(root, &mut files);
        files.sort();
        for file in files {
            let text = std::fs::read(&file)
                .unwrap_or_else(|e| panic!("cannot read {}: {e}", file.display()));
            hasher.write(file.to_string_lossy().as_bytes());
            hasher.write_usize(text.len());
            hasher.write(&text);
        }
    }
    println!(
        "cargo:rustc-env=MUTSU_CORE_SOURCES={:016x}",
        hasher.finish()
    );
}

/// Every file under `dir`.
// Cost: O(f), f = files and directories below `dir`.
fn collect(dir: &Path, files: &mut Vec<PathBuf>) {
    let entries =
        std::fs::read_dir(dir).unwrap_or_else(|e| panic!("cannot list {}: {e}", dir.display()));
    for entry in entries {
        let path = entry
            .unwrap_or_else(|e| panic!("cannot list {}: {e}", dir.display()))
            .path();
        if path.is_dir() {
            collect(&path, files);
        } else {
            files.push(path);
        }
    }
}
