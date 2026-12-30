//! Short paths for plain objects whose output is the same with or without
//! them: the store of a plain `is rw` accessor (`vm_accessor_write_lane.rs`),
//! which until 2026-12 a variable on the right side silently missed, and
//! `Mu.clone` (`vm_clone_lane.rs`), and a whole-array attribute store in a
//! compiled body (`vm_spec_exec_attr_array.rs`). Only the counters tell that
//! they run.

use std::process::Command;

fn stats(code: &str) -> String {
    let output = Command::new(env!("CARGO_BIN_EXE_mutsu"))
        .args(["-e", code])
        .env("MUTSU_VM_STATS", "1")
        .output()
        .expect("failed to spawn mutsu");
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    assert!(output.status.success(), "program failed: {stderr}");
    stderr
}

fn count(stats: &str, counter: &str) -> u64 {
    stats
        .split_whitespace()
        .find_map(|word| word.strip_prefix(counter)?.strip_prefix('='))
        .and_then(|value| value.parse().ok())
        .unwrap_or(0)
}

fn outcome(code: &str, counter: &str) -> u64 {
    count(&stats(code), counter)
}

/// The completed runs of compiled bodies, and the runs that stopped on the way.
#[cfg(feature = "jit")]
fn tier_outcomes(code: &str) -> (u64, u64) {
    let stats = stats(code);
    let tier = stats.lines().find(|line| line.contains(" spec-tier:"));
    let tier = tier.expect("the tier's counters");
    (count(tier, "entries"), count(tier, "unhandled"))
}

#[test]
fn a_variable_on_the_right_side_takes_the_accessor_store_lane() {
    let code = r#"
class P { has $.any is rw; has P $.next is rw }
my $p = P.new;
my $q = P.new;
for ^50 { $p.any = $_; $p.any = 1; $p.any = $q; $p.next = $q; $p.any = P }
"#;
    let stores = outcome(code, "accessor-store:lane");
    assert!(stores >= 240, "only {stores} of 250 stores took the lane");
}

#[test]
fn clone_of_a_plain_object_takes_the_clone_lane() {
    let code = r#"
class P { has $.a; has @.b }
my $p = P.new(a => 1, b => [1, 2]);
sub f($o) { $o.clone.clone }
for ^50 { $p.clone; f($p); $p.clone(:a(2)) }
"#;
    let clones = outcome(code, "callmethod:clone-lane");
    assert!(clones >= 190, "only {clones} of 200 clones took the lane");
}

#[test]
#[cfg(feature = "jit")]
fn a_method_that_assigns_an_array_attribute_runs_its_compiled_body() {
    let code = r#"
class V { has @.a; method set(@v) { @!a = @v; 1 } }
my $v = V.new;
$v.set([1, 2]) for ^2000;
"#;
    let stats = stats(code);
    let tier = stats.lines().find(|line| line.contains(" spec-tier:"));
    let entries = count(tier.expect("the tier's counters"), "entries");
    assert!(entries >= 1700, "only {entries} of 2000 calls ran compiled");
}

#[test]
#[cfg(feature = "jit")]
fn a_method_that_stores_an_array_copy_in_a_hash_runs_its_compiled_body() {
    let code = r#"
class H { has %!h; method keep($k, @x) { %!h{$k} = @x.clone; 1 } }
my $h = H.new;
my @x = 1, 2;
$h.keep('a', @x) for ^2000;
"#;
    let stats = stats(code);
    let tier = stats.lines().find(|line| line.contains(" spec-tier:"));
    let entries = count(tier.expect("the tier's counters"), "entries");
    assert!(entries >= 1700, "only {entries} of 2000 calls ran compiled");
}

#[test]
#[cfg(feature = "jit")]
fn a_sub_that_builds_a_typed_carray_runs_its_compiled_body() {
    let code = r#"
use NativeCall;
sub words(Positional:D $word --> CArray[Str]) {
    my $result = CArray[Str].new;
    for $word.list.kv -> $i, $token { $result[$i] = $token.Str }
    $result[$word.elems] = Str;
    $result
}
my @w = <a b c>;
words(@w) for ^2000;
"#;
    let stats = stats(code);
    let tier = stats.lines().find(|line| line.contains(" spec-tier:"));
    let entries = count(tier.expect("the tier's counters"), "entries");
    assert!(entries >= 1700, "only {entries} of 2000 calls ran compiled");
}

#[test]
#[cfg(feature = "jit")]
fn a_method_that_calls_a_code_attribute_with_a_slip_runs_its_compiled_body() {
    let code = r#"
class F { has &.f; has $!v; method eval(*@a) { $!v = &!f(|@a); 1 } }
my $f = F.new(f => -> $x, $y { $x + $y });
$f.eval(1, 2) for ^2000;
"#;
    let stats = stats(code);
    let tier = stats.lines().find(|line| line.contains(" spec-tier:"));
    let entries = count(tier.expect("the tier's counters"), "entries");
    assert!(entries >= 1700, "only {entries} of 2000 calls ran compiled");
}

#[test]
#[cfg(feature = "jit")]
fn a_method_that_refills_arrays_runs_compiled_to_its_end() {
    let code = r#"
class F { has $.t; method Str { $!t } }
class R {
    has @.f; has Str @!s; has @.a;
    method go($x) {
        my @c = 1;
        @c = @!a;
        my $k = $[ @c ];
        @c = ();
        @!s = $x, 'b';
        my @t = @!f».Str;
        @c = @!s;
        1
    }
}
my $r = R.new(f => (F.new(t => 'q'),), a => (1, 2));
$r.go('z') for ^2000;
"#;
    let stats = stats(code);
    let tier = stats.lines().find(|line| line.contains(" spec-tier:"));
    let tier = tier.expect("the tier's counters");
    let entries = count(tier, "entries");
    assert!(entries >= 1700, "only {entries} of 2000 calls ran compiled");
    let stops = count(tier, "unhandled");
    assert!(stops <= 20, "{stops} compiled runs stopped on the way");
}

#[test]
fn a_block_that_subscripts_its_topic_classifies_without_a_frame() {
    let code = r#"
my @k = (^100).map({ [('a', 'b', 'c')[$_ % 3], $_] });
@k.classify({ $_[0] });
@k.classify({ .[1] }, as => { .[0] });
@k.categorize({ $_[0] });
"#;
    let calls = outcome(code, "classify:light");
    assert_eq!(calls, 400, "{calls} of 400 calls of the blocks ran light");
}

#[test]
#[cfg(feature = "jit")]
fn a_method_with_a_hot_loop_runs_its_compiled_body_after_a_few_calls() {
    let code = r#"
class M {
    has @.a = 1 .. 300;
    method sums { my %h; for @!a -> $x { %h{$x} += $x }; %h{300} }
}
my $m = M.new;
for ^20 { die unless $m.sums == 300 }
"#;
    let entries = tier_outcomes(code).0;
    assert!(entries >= 10, "only {entries} of 20 calls ran compiled");
}

#[test]
#[cfg(feature = "jit")]
fn nested_for_loops_run_to_their_end_in_the_compiled_body() {
    let code = r#"
class M {
    has @.p = 0, 2, 4, 6;
    method dot($n) {
        my @c = 0 xx $n;
        my @out;
        for ^$n -> $i {
            my %h;
            for @!p[$i] ..^ @!p[$i + 1] -> $j { for ^3 -> $k { %h{$k} += $j * $k } }
            for %h.keys.sort -> $j { @out.push(%h{$j}) }
            @c[$i] = @out.elems;
        }
        @c[$n - 1] + @out[8]
    }
}
my $m = M.new;
for ^400 { die unless $m.dot(3) == 27 }
"#;
    let (entries, stops) = tier_outcomes(code);
    assert!(entries >= 100, "only {entries} of 400 calls ran compiled");
    assert!(stops <= 10, "{stops} of {entries} runs left it early");
}

#[test]
fn pairs_of_array_elements_take_the_pair_lane() {
    let code = r#"
my @a = ^50;
my $i = 3;
my @p;
for ^50 { @p.push(Pair.new(($i, @a[$_]), @a[$_])) }
"#;
    let pairs = outcome(code, "callmethodmut:pair-new");
    assert!(pairs >= 50, "only {pairs} of 50 pairs took the lane");
}

#[test]
fn array_attributes_are_read_without_the_list_dispatch() {
    let code = r#"
class M {
    has @.v = 1, 2, 3;
    method total() { my $n = 0; for ^50 { $n += @.v[1] + @.v.elems }; $n }
}
M.new.total;
"#;
    let stats = stats(code);
    let lists = count(&stats, "callmethodmut:list-self-lane");
    assert!(
        lists >= 100,
        "only {lists} of 100 `.list` calls took the lane"
    );
}

/// `$k = @a.sort` runs on the containers of the elements, answered from the
/// Array, and leaves `.max` and `max()` of the Array on their short ways.
#[test]
fn sorting_held_elements_reads_the_array_itself() {
    let code = r#"
my @a = 3, 1, 2;
my $k;
for ^100 { $k = @a.sort; $k = reverse(@a); $k = @a.max; $k = max(@a) }
"#;
    let sorts = outcome(code, "held-cells:sort");
    assert!(sorts >= 100, "only {sorts} of 100 sorts took the lane");
    let reversals = outcome(code, "held-cells:reverse");
    assert!(
        reversals >= 95,
        "only {reversals} of 100 reversals took the lane"
    );
    let calls = outcome(code, "callfunc:plain-builtin");
    assert!(calls >= 95, "only {calls} of 100 `max(@a)` took the lane");
}

#[test]
fn a_list_routine_goes_from_its_site_to_the_built_in() {
    let code = r#"
my @a = 3, 1, 2;
my $k;
for ^100 { $k = unique(@a); $k = @a.squish; $k = map({ $_ + 1 }, @a); $k = first({ $_ > 2 }, @a) }
"#;
    let calls = outcome(code, "callfunc:terminal");
    assert!(calls >= 195, "only {calls} of 200 calls took the lane");
    for name in ["held-cells:unique", "held-cells:squish"] {
        let calls = outcome(code, name);
        assert!(calls >= 95, "only {calls} of 100 calls counted as {name}");
    }
}

#[test]
fn a_built_in_routine_on_plain_values_answers_from_the_stack() {
    let code = r#"
my $n = 0;
for ^300 -> $i { $n += abs($i); $n++ if defined $i; $n += chars("a$i") }
"#;
    let calls = outcome(code, "callfunc:plain-builtin");
    assert!(calls >= 890, "only {calls} of 900 calls took the short way");
}

#[test]
#[cfg(feature = "jit")]
fn a_compiled_method_calls_string_functions_itself() {
    let code = r#"
class M {
    has $.a;
    method m($s) { my $t = substr($s, 1); my $u = uc($t); return $u if defined $!a; $t }
}
my $m = M.new(a => 1);
for ^400 { die unless $m.m('xab') eq 'AB' }
"#;
    let (entries, stops) = tier_outcomes(code);
    assert!(entries >= 180, "only {entries} of 400 calls ran compiled");
    assert!(stops <= 5, "{stops} runs left it early");
}

#[test]
#[cfg(feature = "jit")]
fn a_reduce_step_over_a_list_stays_in_its_compiled_body() {
    let code = r#"
sub steps($n) {
    sub inc($n) { $n + 1 }
    reduce -> $A, $j {
        $A[1], inc($A[0]), $A[0] + (BEGIN [* + *, { $^a - $^b }])[$j mod 2](|$A[1..2]) mod 7
    }, (1, 2, 3), |^$n
}
die unless steps(500) eqv (251, 252, 255);
"#;
    for code in [code.to_string(), format!("use Test;{code}")] {
        let (entries, stops) = tier_outcomes(&code);
        assert!(entries >= 180, "only {entries} of 500 steps ran compiled");
        assert!(stops <= 5, "{stops} steps left it early");
    }
}

/// A finished loop that wrote through the elements of an array must not keep
/// later loops over it out of the loop kernels (`vm_element_cell.rs`).
#[test]
#[cfg(feature = "jit")]
fn elements_nothing_shares_leave_their_containers() {
    let code = "my @a = 3, 1, 2; for @a { $_++ }; my $k = 0; \
                for ^30000 { $k = @a[0] + @a[2] }; die unless $k == 7";
    let stats = stats(code);
    let kernel = stats.lines().find(|line| line.contains(" loop-kernel:"));
    let kernel = kernel.expect("the loop kernels' counters");
    assert!(count(kernel, "entries") >= 1, "{kernel}");
    assert_eq!(count(kernel, "bails"), 0, "{kernel}");
}

/// An omitted named parameter whose default is arithmetic on a variable of the
/// file is computed ahead of the compiled body, which then runs.
#[test]
#[cfg(feature = "jit")]
fn an_arithmetic_default_does_not_keep_a_sub_out_of_the_tier() {
    let (entries, unhandled) = tier_outcomes(
        "my $eps = 0.25e0; my $hits = 0; \
         sub near($x, :tol(:$tolerance) = 2 * $eps) { $x.abs <= $tolerance } \
         for ^2000 { $hits++ if near(0.5e0) }; say $hits",
    );
    assert!(entries > 1500, "{entries} compiled runs");
    assert_eq!(unhandled, 0);
}

/// `.values` and its like hand out element containers on an array, which kept
/// a `Match` off the lane as well.
#[test]
fn a_matchs_captures_are_listed_by_the_lane() {
    let code = r#"
grammar G { token TOP { <x> }; token x { \d+ } }
sub f($/) { my $n = 0; for ^100 { $n += $/.values.elems + $/.pairs.elems }; $n }
die unless f(G.parse("12")) == 200;
"#;
    let calls = outcome(code, "callmethod:match-lane");
    assert!(calls >= 195, "only {calls} of 200 calls took the lane");
}

/// `@objects».name` answers an accessor and a user method per element without
/// the interpreter's full dispatch (`vm_hyper_object_lane.rs`).
#[test]
fn a_hyper_call_on_objects_takes_the_object_step() {
    let code = "class P { has $.a; method b { $!a } }; my @p = P.new(a => 2) xx 10; \
                my $n = 0; for ^20 { $n += (@p>>.a).sum + (@p>>.b).sum }; die unless $n == 800";
    let steps = outcome(code, "hypermethodcall:object");
    assert_eq!(steps, 400, "elements answered by the object step");
}

/// A sub that calls its `&f` parameter runs compiled to its end, with a
/// parameter, a variable or a `$_` as the argument, and with none.
#[test]
#[cfg(feature = "jit")]
fn a_sub_that_calls_its_code_parameter_runs_its_compiled_body() {
    for (sub, call) in [
        ("sub f(&c, $x) { c($x) }", "f(-> $v { $v + 1 }, 4) == 5"),
        ("sub f(&c, $x) { c($x) }", "f({ $_ + 1 }, 4) == 5"),
        ("sub f(&c, $x) { c($x) }", "f(&g, 4) == 4"),
        ("sub f(&c) { c() }", "f({ 5 }) == 5"),
        (
            "sub f(&c, $x) { my $y = $x + 1; c($y) + 1 }",
            "f(&g, 4) == 6",
        ),
        ("sub f(&c, @a) { c(@a[1]) }", "f(&g, [1, 2]) == 2"),
        ("sub f(&c, $x) { h(&c, $x) }", "f(&g, 4) == 4"),
    ] {
        let code = format!(
            "sub g($v) {{ $v }}; sub h(&c, $x) {{ c($x) }}; {sub}; \
             sub run() {{ for ^2000 {{ die unless {call} }} }}; run()"
        );
        let (entries, unhandled) = tier_outcomes(&code);
        assert!(entries > 1500, "{entries} compiled runs of {sub}");
        assert_eq!(unhandled, 0, "{sub}");
    }
}

/// The same for a method, whose invocant takes a local slot but no argument.
#[test]
#[cfg(feature = "jit")]
fn a_method_that_calls_its_code_parameter_runs_its_compiled_body() {
    for (method, call) in [
        (
            "method m(&c, $x) { c($x) }",
            "$o.m(-> $v { $v + 1 }, 4) == 5",
        ),
        ("method m($x, &c) { c($x) }", "$o.m(4, &g) == 4"),
        ("method m(&c) { c() }", "$o.m({ 5 }) == 5"),
        ("method m(&c) { c($!n) }", "$o.m({ $_ + 1 }) == 11"),
        (
            "method m(&c, $x) { my $r = c($x); $r + 1 }",
            "$o.m(&g, 4) == 5",
        ),
        ("method m(&c, $x) { self.h(&c, $x) }", "$o.m(&g, 4) == 4"),
    ] {
        let code = format!(
            "sub g($v) {{ $v }}; \
             class C {{ has $.n = 10; method h(&c, $x) {{ c($x) }}; {method} }}; \
             my $o = C.new; \
             sub run() {{ for ^2000 {{ die unless {call} }} }}; run()"
        );
        let (entries, unhandled) = tier_outcomes(&code);
        assert!(entries > 1500, "{entries} compiled runs of {method}");
        assert_eq!(unhandled, 0, "{method}");
    }
}
