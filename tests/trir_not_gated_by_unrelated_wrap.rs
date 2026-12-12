//! A wrap on one routine must not take every other routine out of TRIR
//! (ADR-0110 §3.3 guards the wrapped callee, not the program).
//!
//! The routine-entry doors used to decline whenever any routine anywhere had
//! been wrapped. NativeCall's `is native` trait rebinds the routine's `$!do`,
//! which mutsu models as the innermost entry of its wrap chain, so declaring a
//! single native sub sent JSON::Fast's whole decoder back to bytecode: a
//! `from-json` became ~23x slower once `use NativeCall` code had run
//! (#21074's Geographic-names benchmark).

use std::process::Command;

fn run(code: &str) -> (String, u64) {
    let output = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", code])
        .env("MUTSU_VM_STATS", "1")
        .output()
        .expect("failed to spawn mutsu");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "program failed: {stderr}");
    let completed = stderr
        .lines()
        .find(|line| line.contains("[mutsu vm-stats] trir:"))
        .and_then(|line| {
            line.split_whitespace()
                .find_map(|word| word.strip_prefix("completed="))
        })
        .and_then(|value| value.parse().ok())
        .unwrap_or_else(|| panic!("no trir counter in stderr: {stderr}"));
    (
        String::from_utf8_lossy(&output.stdout).into_owned(),
        completed,
    )
}

const DECODE: &str = r#"use JSON::Fast; say from-json('[1,2,{"a":3}]').raku;"#;

#[test]
fn unrelated_wrap_keeps_trir() {
    let (plain_out, plain) = run(DECODE);
    assert!(
        plain > 0,
        "JSON::Fast's decoder no longer reaches TRIR at all"
    );
    let (out, completed) = run(&format!(
        "sub f($x) {{ $x * 2 }}; &f.wrap(-> $x {{ callsame() + 1 }}); \
         die 'wrapper skipped' unless f(5) == 11; {DECODE}"
    ));
    assert_eq!(out, plain_out);
    assert_eq!(completed, plain, "a wrap on f changed how often TRIR ran");
}

#[test]
fn wrapped_routine_still_reaches_its_wrapper() {
    // A TRIR-eligible routine that is itself wrapped must keep running its
    // wrapper on every call, including calls served by the name-keyed caches
    // after the wrap.
    let code = r#"
sub g(int $n --> int) { my int $s = 0; my int $i = 0; while $i < $n { $s = $s + $i; $i = $i + 1 }; $s }
my $before = 0; $before += g(4) for ^5;
&g.wrap(-> $n { callsame() + 100 });
my $after = 0; $after += g(4) for ^5;
say "$before $after";
"#;
    let (out, _) = run(code);
    assert_eq!(out.trim(), "30 530");
}
