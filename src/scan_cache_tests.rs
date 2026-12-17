//! Tests of the parser's on-disk module scan cache (`scan_cache`), which
//! needs the runtime's version stamp.

use crate::cache_files as precomp;
use mutsu_syntax::scan_cache::*;
use std::path::{Path, PathBuf};

#[derive(PartialEq, Debug, serde::Serialize, serde::Deserialize)]
struct Payload {
    names: Vec<String>,
}

fn tempdir(tag: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "mutsu-scan-cache-{}-{}-{:?}",
        std::process::id(),
        tag,
        std::thread::current().id()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// Point both caches at a scratch directory so the test never touches the
/// developer's real `~/.cache/mutsu`.
fn with_scratch_cache<R>(tag: &str, f: impl FnOnce(&Path) -> R) -> R {
    // The cache is keyed by the runtime's version stamp, a parse hook.
    crate::value::install_host_value_codec();
    let dir = tempdir(tag);
    precomp::set_test_cache_dir(Some(dir.join("precomp")));
    let out = f(&dir);
    precomp::set_test_cache_dir(None);
    let _ = std::fs::remove_dir_all(&dir);
    out
}

fn write(path: &Path, content: &str) {
    std::fs::write(path, content).unwrap();
}

#[test]
fn round_trips_a_payload() {
    with_scratch_cache("roundtrip", |dir| {
        let module = dir.join("Mod.rakumod");
        write(&module, "sub a is export {}\n");
        let stamp = FileStamp::of_source(&module, "sub a is export {}\n").unwrap();
        let payload = Payload {
            names: vec!["a".to_string()],
        };
        save(&module, &payload, &[], &stamp);
        let loaded: LoadedScan<Payload> = load(&module, &|_| None).expect("cache hit");
        assert_eq!(loaded.payload, payload);
    });
}

#[test]
fn edited_source_misses() {
    with_scratch_cache("edited", |dir| {
        let module = dir.join("Mod.rakumod");
        write(&module, "sub a is export {}\n");
        let stamp = FileStamp::of_source(&module, "sub a is export {}\n").unwrap();
        save(
            &module,
            &Payload {
                names: vec!["a".to_string()],
            },
            &[],
            &stamp,
        );
        write(&module, "sub b is export {}\n");
        let loaded: Option<LoadedScan<Payload>> = load(&module, &|_| None);
        assert!(loaded.is_none(), "an edited module must not hit");
    });
}

/// The invalidation obligation this cache has and the precompilation cache
/// does not: a scan carries names that came from its dependencies, so
/// editing a dependency must invalidate the importer's entry.
#[test]
fn edited_dependency_misses() {
    with_scratch_cache("dep", |dir| {
        let module = dir.join("Mod.rakumod");
        let dep = dir.join("Dep.rakumod");
        write(&module, "use Dep;\n");
        write(&dep, "class Dep::Thing {}\n");
        let stamp = FileStamp::of_source(&module, "use Dep;\n").unwrap();
        let deps = vec![ScanDep {
            module: "Dep".to_string(),
            path: Some(dep.to_string_lossy().into_owned()),
            stamp: FileStamp::of_path(&dep),
        }];
        let payload = Payload {
            names: vec!["Dep::Thing".to_string()],
        };
        save(&module, &payload, &deps, &stamp);
        let resolve = |name: &str| (name == "Dep").then(|| dep.to_string_lossy().into_owned());
        let hit: Option<LoadedScan<Payload>> = load(&module, &resolve);
        assert!(hit.is_some(), "an untouched dependency must still hit");

        write(&dep, "class Dep::Other {}\n");
        let miss: Option<LoadedScan<Payload>> = load(&module, &resolve);
        assert!(miss.is_none(), "an edited dependency must invalidate");
    });
}

/// A dependency that now resolves to a different file (a changed `-I`)
/// invalidates too, even when neither file was edited.
#[test]
fn re_resolved_dependency_misses() {
    with_scratch_cache("resolve", |dir| {
        let module = dir.join("Mod.rakumod");
        let dep = dir.join("Dep.rakumod");
        let other = dir.join("Other.rakumod");
        write(&module, "use Dep;\n");
        write(&dep, "class Dep::Thing {}\n");
        write(&other, "class Other::Thing {}\n");
        let stamp = FileStamp::of_source(&module, "use Dep;\n").unwrap();
        let deps = vec![ScanDep {
            module: "Dep".to_string(),
            path: Some(dep.to_string_lossy().into_owned()),
            stamp: FileStamp::of_path(&dep),
        }];
        save(
            &module,
            &Payload {
                names: vec!["Dep::Thing".to_string()],
            },
            &deps,
            &stamp,
        );
        let miss: Option<LoadedScan<Payload>> =
            load(&module, &|_| Some(other.to_string_lossy().into_owned()));
        assert!(miss.is_none(), "a re-resolved dependency must invalidate");
    });
}

/// A dependency that resolved to nothing is recorded too: it becoming
/// resolvable changes the scan's answer.
#[test]
fn newly_resolvable_dependency_misses() {
    with_scratch_cache("unresolved", |dir| {
        let module = dir.join("Mod.rakumod");
        write(&module, "use Absent;\n");
        let stamp = FileStamp::of_source(&module, "use Absent;\n").unwrap();
        let deps = vec![ScanDep {
            module: "Absent".to_string(),
            path: None,
            stamp: None,
        }];
        save(&module, &Payload { names: vec![] }, &deps, &stamp);
        let hit: Option<LoadedScan<Payload>> = load(&module, &|_| None);
        assert!(hit.is_some(), "still-absent dependency must hit");
        let miss: Option<LoadedScan<Payload>> =
            load(&module, &|_| Some("/nowhere/Absent.rakumod".to_string()));
        assert!(
            miss.is_none(),
            "a now-resolvable dependency must invalidate"
        );
    });
}
