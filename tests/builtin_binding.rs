//! How the built-in routines take their arguments, compared with rakudo
//! (ADR-23782, D5).
//!
//! `tests/fixtures/builtin-binding/expected.tsv` holds one cell per routine
//! and argument shape with what rakudo prints. A cell where mutsu prints
//! something else is listed in one of two files next to it:
//!
//! - `accepted.tsv`, for good, with its entry of `docs/rakudo-divergences.md`;
//! - `open.tsv`, for now, with an issue.
//!
//! Only a difference that no list names fails the test. A cell that is listed
//! and agrees with rakudo is reported on stderr: a fix elsewhere need not touch
//! the lists, and ADR-23782's own pull requests take such cells off. `MUTSU_BUILTIN_BINDING_REPORT=<file>`
//! writes the cells that differ to a file, with both outputs.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::io::Write as _;
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::{Duration, Instant};

/// How long one group may run. A group is about sixty short expressions; only
/// one that never ends gets near this.
const GROUP_LIMIT: Duration = Duration::from_secs(60);

const NO_OUTPUT: &str = "does not end";

struct Cell {
    expression: String,
    rakudo: String,
}

fn fixture(name: &str) -> String {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/fixtures/builtin-binding")
        .join(name);
    std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))
}

/// The lines of a fixture without its comments, split at tabs.
fn rows(text: &str) -> impl Iterator<Item = Vec<&str>> {
    text.lines()
        .filter(|line| !line.is_empty() && !line.starts_with("# "))
        .map(|line| line.split('\t').collect())
}

fn groups(expected: &str) -> BTreeMap<String, Vec<Cell>> {
    let mut groups: BTreeMap<String, Vec<Cell>> = BTreeMap::new();
    for row in rows(expected) {
        let [group, expression, rakudo] = row[..] else {
            panic!("not a cell: {row:?}");
        };
        groups.entry(group.to_string()).or_default().push(Cell {
            expression: expression.to_string(),
            rakudo: rakudo.to_string(),
        });
    }
    groups
}

/// The listed expressions of `accepted.tsv` or `open.tsv`, each with its
/// reference.
fn listed(name: &str) -> BTreeMap<String, String> {
    rows(&fixture(name))
        .map(|row| {
            let [expression, reference] = row[..] else {
                panic!("{name}: want expression<TAB>reference, got {row:?}");
            };
            let valid = match name {
                "open.tsv" => reference
                    .strip_prefix('#')
                    .is_some_and(|n| n.parse::<u32>().is_ok()),
                _ => fixture("../../../docs/rakudo-divergences.md")
                    .contains(&format!("\n### {reference}. ")),
            };
            assert!(valid, "{name}: no such reference: {row:?}");
            (expression.to_string(), reference.to_string())
        })
        .collect()
}

/// Run one group's cells as one program and return the output of each cell
/// that printed one.
fn run_group(name: &str, prelude: &str, cells: &[Cell]) -> BTreeMap<usize, String> {
    let mut source = prelude.to_string();
    for (number, cell) in cells.iter().enumerate() {
        writeln!(source, "cell {number}, {{; {} }};", cell.expression).expect("write to a String");
    }
    let stem = format!("mutsu-builtin-binding-{}-{name}", std::process::id());
    let program = std::env::temp_dir().join(format!("{stem}.raku"));
    let output = std::env::temp_dir().join(format!("{stem}.out"));
    std::fs::write(&program, source).expect("write the program");
    let mut child = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .arg(&program)
        .stdout(std::fs::File::create(&output).expect("create the output file"))
        .stderr(Stdio::inherit())
        .spawn()
        .expect("run mutsu");
    let start = Instant::now();
    while child.try_wait().expect("wait for mutsu").is_none() {
        if start.elapsed() > GROUP_LIMIT {
            let _ = child.kill();
            let _ = child.wait();
            break;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    let text = std::fs::read(&output).expect("read the output");
    let _ = std::fs::remove_file(&program);
    let _ = std::fs::remove_file(&output);
    String::from_utf8_lossy(&text)
        .lines()
        .filter_map(|line| {
            let (number, value) = line.split_once('\t')?;
            Some((number.parse().ok()?, value.to_string()))
        })
        .collect()
}

#[test]
fn builtins_take_their_arguments_as_rakudo_does() {
    let prelude = fixture("prelude.raku");
    let groups: Vec<(String, Vec<Cell>)> = groups(&fixture("expected.tsv")).into_iter().collect();
    let accepted = listed("accepted.tsv");
    let open = listed("open.tsv");

    // expression -> (rakudo's output, mutsu's output)
    let differing: Mutex<BTreeMap<&str, (&str, String)>> = Mutex::default();
    let next = AtomicUsize::new(0);
    let workers = std::thread::available_parallelism().map_or(1, usize::from);
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| {
                while let Some((name, cells)) = groups.get(next.fetch_add(1, Ordering::Relaxed)) {
                    let mut printed = run_group(name, &prelude, cells);
                    for (number, cell) in cells.iter().enumerate() {
                        let mutsu = printed.remove(&number).unwrap_or(NO_OUTPUT.to_string());
                        if mutsu != cell.rakudo {
                            differing
                                .lock()
                                .expect("no worker panicked")
                                .insert(&cell.expression, (&cell.rakudo, mutsu));
                        }
                    }
                }
            });
        }
    });
    let differing = differing.into_inner().expect("no worker panicked");

    if let Some(path) = std::env::var_os("MUTSU_BUILTIN_BINDING_REPORT") {
        let report: String = differing
            .iter()
            .map(|(expression, (rakudo, mutsu))| format!("{expression}\t{rakudo}\t{mutsu}\n"))
            .collect();
        std::fs::write(path, report).expect("write the report");
    }

    let mut problems = String::new();
    let mut settled = String::new();
    for (expression, (rakudo, mutsu)) in &differing {
        if !accepted.contains_key(*expression) && !open.contains_key(*expression) {
            writeln!(
                problems,
                "differs from rakudo: {expression}\n  rakudo: {rakudo}\n  mutsu:  {mutsu}"
            )
            .expect("write to a String");
        }
    }
    let known: BTreeSet<&str> = groups
        .iter()
        .flat_map(|(_, cells)| cells.iter().map(|cell| cell.expression.as_str()))
        .collect();
    for (list, entries) in [("accepted.tsv", &accepted), ("open.tsv", &open)] {
        for expression in entries.keys() {
            if !known.contains(expression.as_str()) {
                writeln!(problems, "{list} names no cell: {expression}")
                    .expect("write to a String");
            } else if !differing.contains_key(expression.as_str()) {
                writeln!(settled, "  {list}: {expression}").expect("write to a String");
            }
        }
    }
    if !settled.is_empty() {
        // Not `eprintln!`, whose output a passing test keeps to itself.
        let note = format!("note: these cells agree with rakudo now:\n{settled}");
        let _ = std::io::stderr().write_all(note.as_bytes());
    }
    assert!(problems.is_empty(), "\n{problems}");
}
