//! A `TWEAK` that only reads attributes, computes and stores runs as a kernel
//! (ADR-22710). Nothing in the program's output tells whether it did: an op
//! the compiler adds between the ones the kernel knows turns the kernel off in
//! silence, as the argument markers in front of `max($!left.depth, ...)` did.

use std::process::Command;

fn kernel_steps(code: &str) -> u64 {
    let output = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", code])
        .env("MUTSU_VM_STATS", "1")
        .output()
        .expect("failed to spawn mutsu");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "program failed: {stderr}");
    stderr
        .split_whitespace()
        .find_map(|word| word.strip_prefix("phase-step:kernel="))
        .and_then(|value| value.parse().ok())
        .unwrap_or(0)
}

#[test]
fn a_heap_node_tweak_runs_as_a_kernel() {
    let code = r#"
class Node {
    has Node $.left; has Node $.right;
    has Int $.rank; has Int $.elems; has Int $.depth;
    submethod TWEAK() {
        $!rank  = 1 + ($!right ?? $!right.rank !! 0);
        $!elems = 1 + ($!left ?? $!left.elems !! 0) + ($!right ?? $!right.elems !! 0);
        $!depth = 1 + max($!left ?? $!left.depth !! 0, $!right ?? $!right.depth !! 0);
    }
}
my $leaf = Node.new;
my Node $node;
$node = Node.new(:left($node), :right($leaf)) for ^200;
die "wrong depth $node.depth()" unless $node.depth == 201;
"#;
    let steps = kernel_steps(code);
    assert!(steps > 150, "only {steps} of 201 steps ran as a kernel");
}
