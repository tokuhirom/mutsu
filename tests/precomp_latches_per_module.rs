//! A module's compiled-bytecode entry records the latches the module's own
//! compile set, not the ones the program that loaded it had set (#23104).
//!
//! The latches are process-wide and turn slower paths on. An entry that took
//! them from its first importer replayed them in every later program that
//! loaded the module, so what one program did changed how others ran.

use std::path::{Path, PathBuf};
use std::process::Command;

/// The bytes of the one `.code` entry `source` leaves in a new cache under
/// `dir` when it is the first to load a module from `lib`.
fn entry_written_by(dir: &Path, lib: &Path, name: &str, source: &str) -> Vec<u8> {
    let cache = dir.join(name);
    let out = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .arg("-I")
        .arg(lib)
        .arg("-e")
        .arg(source)
        .env("XDG_CACHE_HOME", &cache)
        .env_remove("MUTSU_PRECOMP")
        .env_remove("MUTSU_PRECOMP_BYTECODE")
        .output()
        .expect("failed to spawn mutsu");
    assert!(
        out.status.success(),
        "{name}: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let entries: Vec<PathBuf> = std::fs::read_dir(cache.join("mutsu/precomp"))
        .expect("the load wrote a cache")
        .map(|e| e.expect("cache entry").path())
        .filter(|p| p.extension().is_some_and(|e| e == "code"))
        .collect();
    assert_eq!(entries.len(), 1, "{name}: {entries:?}");
    std::fs::read(&entries[0]).expect("the entry is readable")
}

#[test]
fn a_module_entry_does_not_record_its_importers_latches() {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join(format!("precomp-latches-{}", std::process::id()));
    let lib = dir.join("lib");
    std::fs::create_dir_all(&lib).expect("create the module directory");
    std::fs::write(
        lib.join("Latchless.rakumod"),
        "unit module Latchless;\nsub plain($x) is export { $x + 1 }\n",
    )
    .expect("write the module");

    let plain = entry_written_by(&dir, &lib, "plain", "use Latchless; plain(1);");
    for (name, setter) in [
        ("eval", "BEGIN { EVAL '1' }"),
        ("callframe", "BEGIN { my $f = callframe(0).my }"),
        ("caller", "BEGIN { sub c { CALLER::.keys }; c() }"),
        (
            "dispatcher",
            "class A { method m { 1 } }; class B is A { method m { callsame } }",
        ),
    ] {
        let source = format!("{setter}; use Latchless; plain(1);");
        let entry = entry_written_by(&dir, &lib, name, &source);
        assert!(
            entry == plain,
            "the entry written by the `{name}` program differs from the plain one"
        );
    }
    let _ = std::fs::remove_dir_all(&dir);
}
