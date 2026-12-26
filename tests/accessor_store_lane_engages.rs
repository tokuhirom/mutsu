//! `$obj.attr = $x` takes the short store of a plain `is rw` accessor
//! (`vm_accessor_write_lane.rs`). Only the counter tells: until 2026-12 a
//! variable on the right side silently took the general call.

use std::process::Command;

#[test]
fn a_variable_on_the_right_side_takes_the_store_lane() {
    let code = r#"
class P { has $.any is rw; has P $.next is rw }
my $p = P.new;
my $q = P.new;
for ^50 { $p.any = $_; $p.any = 1; $p.any = $q; $p.next = $q; $p.any = P }
"#;
    let output = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", code])
        .env("MUTSU_VM_STATS", "1")
        .output()
        .expect("failed to spawn mutsu");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "program failed: {stderr}");
    let stores: u64 = stderr
        .split_whitespace()
        .find_map(|word| word.strip_prefix("accessor-store:lane="))
        .and_then(|value| value.parse().ok())
        .unwrap_or(0);
    assert!(stores >= 240, "only {stores} of 250 stores took the lane");
}
