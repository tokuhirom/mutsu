//! #7766 unit 2: a by-name call into a compiled routine must not re-intern the
//! callsite name and package once per call.
//!
//! `call_compiled_function_named[_inner]` took `fn_package: &str, fn_name:
//! &str` and interned both on entry, and `find_compiled_function_inner` interned
//! the same callsite name again one layer below — while every caller already
//! held the interned forms. A callsite name is a string constant with a
//! `CompiledCode::const_sym` entry, a resolved `FunctionDef` carries `package` /
//! `name` as `Symbol`s, and the current package has an atomic `Symbol` mirror
//! (`current_package_sym`). Several callers additionally built a `String` — some
//! of them twice, `current_package().to_string()` — purely to produce the `&str`
//! those signatures asked for.
//!
//! The pin is deterministic rather than timed. `symbol::intern_calls()` is an
//! exact per-thread counter, so this measures the *shape* of the cost — how much
//! interning one additional call performs — with no dependence on machine speed
//! or load. Budgets, not equalities: the remaining interns belong to the
//! resolution layers #7766 unit 2 still leaves open (`user_method_overloads`,
//! `multi_arg_type_keys`, `resolve_function_multi_cached`), and this file's job
//! is to stop the callee's own *name* from coming back, not to freeze every
//! caller.
//!
//! Same method as `tests/regex_match_intern_budget.rs`; see that file for the
//! rationale behind the two-length slope.
//!
//! **The debug and release calibrations have converged, and that is the point
//! of the round that did it.** These budgets used to carry two numbers because
//! a debug build interned far more than a release one — a `Test` assertion cost
//! 64 interns in debug against 21 in release. That gap was not the code under
//! test: it was seven `debug_assert!`s that checked a passed-in `Symbol`
//! against its string by *interning the string again*, including
//! `source_file_sym_by_walk`'s, which re-derived `?FILE` and the whole
//! declaring path on every routine entry. They now use `Symbol::lookup`, which
//! is the same check and interns nothing, so both configurations measure the
//! same count and one budget serves both.
//!
//! **Exact means exact.** Every run of the same commit must print the same
//! count. When one does not, some interning depends on state outside the
//! program: the two found so far (#9733) were an import loop whose intern count
//! followed `HashMap` iteration order, and a precompilation-cache hit that
//! registered a module's `my class` under a different key than a fresh parse
//! did. Find the source rather than widening a budget over the noise.
//!
//! Keep it that way. A new `debug_assert!` that interns does not just cost a
//! debug build — it silently inflates the number every test in this file
//! reads, since `cargo test` is a debug build everywhere in this repo.

/// Interns performed while running `src`, measured after a warm-up run so that
/// one-time interning (parsing, compiling, first pass through each code path)
/// is not counted.
///
/// Runs on its own thread with the `mutsu` binary's stack: libtest's 2 MiB
/// default is far below anything the interpreter is run on, and a debug-build
/// parse of `Test.rakumod` with a cold precomp cache sits right at it, so the
/// budget would otherwise fail on stack depth rather than on interning. The
/// intern counter is per-thread, so the whole measurement moves with it.
fn interns_for(src: &str) -> u64 {
    const STACK_SIZE: usize = 256 * 1024 * 1024;
    let src = src.to_string();
    std::thread::Builder::new()
        .stack_size(STACK_SIZE)
        .spawn(move || interns_for_on_this_thread(&src))
        .expect("spawn measurement thread")
        .join()
        .expect("measurement thread")
}

fn interns_for_on_this_thread(src: &str) -> u64 {
    let mut warm = mutsu::Interpreter::new();
    warm.run(src).expect("program runs");
    drop(warm);

    let before = mutsu::symbol::intern_calls();
    let mut interp = mutsu::Interpreter::new();
    interp.run(src).expect("program runs");
    mutsu::symbol::intern_calls() - before
}

/// Interns attributable to one extra iteration of a loop, isolated from the
/// program's fixed startup cost (and from any one-time declaration cost) by
/// running the same program at two loop lengths.
fn interns_per_iteration(program: impl Fn(usize) -> String) -> f64 {
    const LOW: usize = 100;
    const HIGH: usize = 1100;
    let lo = interns_for(&program(LOW));
    let hi = interns_for(&program(HIGH));
    assert!(
        hi >= lo,
        "interning cannot shrink with more iterations: {lo} -> {hi}"
    );
    (hi - lo) as f64 / (HIGH - LOW) as f64
}

/// A loop body that calls nothing: the same accumulation, the same literals.
/// Subtracting it leaves the call's own interning, so the budgets below are not
/// inflated by whatever the surrounding loop costs.
fn interns_per_call(preamble: &str, body: &str) -> f64 {
    let control = interns_per_iteration(|n| {
        format!("my $hits = 0;\nfor ^{n} {{ $hits = 1 + 2 }}\nsay $hits;")
    });
    let measured = interns_per_iteration(|n| {
        format!("{preamble}\nmy $hits = 0;\nfor ^{n} {{ {body} }}\nsay $hits;")
    });
    measured - control
}

/// A `where` constraint makes the call ineligible for the light entries, so it
/// takes `call_compiled_function_named` — the path this change is about — with
/// only one candidate to resolve.
#[test]
fn where_constrained_sub_call_does_not_intern_its_own_name() {
    let per_call = interns_per_call("sub w($a where * > 0) { $a }", r#"$hits = w(1);"#);
    eprintln!("where-constrained sub call: {per_call:.3} interns per call");
    // Measured 53.0 before [#8690](https://github.com/tokuhirom/mutsu/issues/8690)
    // (release 63 -> 61 -> 53, debug 72 -> 70 -> 53), 46.0 after: this path
    // falls through to `dispatch_func_call_inner`'s general branch, whose
    // `has_proto_cached`/`has_multi_candidates_cached` calls and its own
    // entry `Symbol::intern` no longer re-hash the callsite name. The budget
    // sits close to the new measurement because the rest is the
    // `where`-constraint machinery, which #8690 does not touch.
    let limit = 48.0;
    assert!(
        per_call <= limit,
        "a by-name call to a compiled sub re-interns its name/package per call \
         ({per_call:.3} interns/call, budget {limit}); see #7766"
    );
}

/// A `multi` is excluded from the name-keyed compiled-key cache, so every call
/// runs the full resolution chain and then the named entry.
#[test]
fn named_multi_call_does_not_intern_its_own_name() {
    let per_call = interns_per_call(
        "multi m(Int $a, Int $b) { $a * $b }\nmulti m(Str $a, Str $b) { $a ~ $b }",
        r#"$hits = m(2, 3);"#,
    );
    eprintln!("named multi call: {per_call:.3} interns per call");
    // Measured 15.0 before [#8690](https://github.com/tokuhirom/mutsu/issues/8690)
    // (release 25 -> 23 -> 15, debug 38 -> 36 -> 15), 3.0 after: same cause
    // as the where-constrained case above.
    let limit = 5.0;
    assert!(
        per_call <= limit,
        "a by-name call to a compiled multi re-interns its name/package per call \
         ({per_call:.3} interns/call, budget {limit}); see #7766"
    );
}

/// The shape #7766 is measured on: one `Test` assertion, which reaches the
/// named entry twice (`ok`, then `proclaim`) through `ExecCallPairs` — the
/// opcode that exists for exactly this call shape.
#[test]
fn test_assertion_does_not_intern_the_assertion_routine_names() {
    let per_assertion =
        interns_per_iteration(|n| format!("use Test;\nplan {n};\nfor ^{n} {{ ok 1, \"x\" }}\n"));
    eprintln!("Test assertion: {per_assertion:.3} interns per assertion");
    // Measured 10.0 in both configurations (release 21.0 -> 15.0 -> 10.0,
    // debug 64.0 -> 58.0 -> 10.0), then crept to ~12 with run-to-run noise
    // until [#9733](https://github.com/tokuhirom/mutsu/issues/9733) made it an
    // exact 9.000. What the 9 are, per assertion: `Mu` twice (the `Mu $cond`
    // constraint's meta value), `cond`/`desc` (the typed-lexical probe of each
    // parameter), `time_before`/`time_after` (their lexical stores), `Int`/`Str`
    // (`multi_arg_type_keys`, unit 2 item 3) and `Bool` (the `Bool(Mu)`
    // coercion's lexical-class remap probe). The budget sits one intern above
    // that: the count no longer varies, so any headroom is for a deliberate
    // change, not for noise.
    //
    // Then 7.000, and 4.000 once a store to a unit-level lexical stopped
    // interning the variable's name twice: `MetaNs::key_for_str` (the
    // sigilless-alias probe, armed by any `:=` in the program) and the
    // `constant`-package-alias probe of `package_alias_var_name` both looked
    // the name up instead. rakudo 2026.11's `Test.rakumod` binds
    // `my %ENV := %*ENV`, which armed the first probe and took this to 14.000
    // (#19210); see `unit_lexical_store_does_not_intern_its_name` below.
    let limit = 5.0;
    assert!(
        per_assertion <= limit,
        "a Test assertion re-interns its routine names per assertion \
         ({per_assertion:.3} interns/assertion, budget {limit}); see #7766"
    );
}

/// A routine that writes a lexical of its own compunit's top level, in a unit
/// that also binds a lexical to a dynamic variable (`my $out := $*OUT`, the
/// shape of rakudo 2026.11's `my %ENV := %*ENV` in `Test.rakumod`). The bind
/// arms the sigilless-alias probe for the whole program, and each store then
/// interned the written name twice: once for that probe's key and once for the
/// `constant`-package-alias check (#19215). The name is a compiled constant,
/// already in the symbol table, so both now look it up.
#[test]
fn unit_lexical_store_does_not_intern_its_name() {
    // The repository's `t/lib`, by absolute path: cargo runs this test binary
    // from `crates/mutsu-cli`, not from the repository root.
    let preamble = format!(
        "use lib '{}/t/lib';\nuse InternBudgetDynBind;",
        env!("MUTSU_REPO_ROOT")
    );
    let preamble = preamble.as_str();
    // The first load of the fixture in this process interns a couple of names
    // the later loads do not (the module is compiled once per process and
    // looked up afterwards), and which test of this file ran before decides
    // whether that lands inside the measured LOW run. Load it once here so
    // both lengths measure the same, cached load.
    interns_for(&format!("{preamble}\nbump-count(1);"));
    let per_call = interns_per_call(preamble, r#"$hits = bump-count(1);"#);
    eprintln!("unit-lexical store after a dynamic bind: {per_call:.3} interns per call");
    // Measured 2.000 before the fix and 0.000 after.
    let limit = 0.0;
    assert!(
        per_call <= limit,
        "a store to a unit-level lexical re-interns its name per call \
         ({per_call:.3} interns/call, budget {limit}); see #19215"
    );
}
