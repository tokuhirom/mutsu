//! #25777: a method call on a capture built the capture's whole attribute map.
//!
//! A `Match` is lazy (ADR-0016): its attributes stay in the capture node until
//! something reads them. The front of the method-call sites that answers for
//! enum members asked `receiver.view()` whether the receiver is one, and
//! `view()` on a lazy `Match` builds the map: 5 more allocations for each
//! `$0[0].Str`. #24443 was the same mistake in another place.
//!
//! The pin counts allocations, as `tests/grammar_parse_alloc_budget.rs` does:
//! the slope over the iteration count leaves program startup out.

#![cfg(not(feature = "alloc-stats"))]

use crate::allocs_now;

/// Allocations made running `src` as a program, after a warm-up run.
fn allocs_for(src: String) -> u64 {
    std::thread::Builder::new()
        .stack_size(64 * 1024 * 1024)
        .spawn(move || {
            mutsu::Interpreter::new().run(&src).expect("program runs");
            let before = allocs_now();
            mutsu::Interpreter::new().run(&src).expect("program runs");
            allocs_now() - before
        })
        .expect("spawn measurement thread")
        .join()
        .expect("measurement thread")
}

/// A program that matches a line and reads a capture `iters` times.
fn program(iters: usize) -> String {
    format!(
        "sub w() {{ my $l = 'key1=value-1'; my $a = 0; \
         for ^{iters} {{ if $l ~~ / ( 'key' (\\d+) ) / {{ $a += $0[0].Str.chars }} }}; \
         say $a }}; w()"
    )
}

#[test]
fn a_method_call_on_a_capture_does_not_build_its_attributes() {
    const LO: usize = 200;
    const HI: usize = 1200;
    let per_iteration =
        allocs_for(program(HI)).saturating_sub(allocs_for(program(LO))) as f64 / (HI - LO) as f64;
    assert!(
        per_iteration < 29.5,
        "{per_iteration:.1} allocations per match with one capture read; \
         27 without the attribute map, 32 with it"
    );
}
