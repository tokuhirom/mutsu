use Test;

# ADR-18874 (#18874): rakudo's optimizer runs after the BEGIN-time traits and
# judges a call against the signature as the traits left it. A trait that
# leaves it as written (a no-op trait, a `.wrap`) does not stop the
# compile-time refutation; one that rewrites the signature (binding the
# routine's `$!signature`, or setting a parameter's `$!flags` through the MOP)
# leaves the call to the run-time binder. Every expectation is rakudo
# 2026.11's: what runs, whether the error is a compile-time one, and the
# refutation's message.

plan 10;

sub run-code(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close).trim-trailing;
    ($out, $err, $p.exitcode)
}

sub refuted(Str $code, @want, Str $desc) {
    my ($out, $err, $exit) = run-code($code);
    subtest $desc => {
        plan 4;
        is $out, '', 'nothing ran';
        like $err.lines[0], /^ '===SORRY!===' /, 'a compile-time error';
        is-deeply $err.lines.grep(/^ 'Calling '/).List, @want.List, 'the refutations';
        is $exit, 1, 'exit code 1';
    }
}

sub runs-then-dies(Str $code, Str $desc) {
    my ($out, $err, $exit) = run-code($code);
    subtest $desc => {
        plan 3;
        is $out, "1\n", 'the unit ran';
        unlike $err, /'===SORRY!==='/, 'no compile-time error';
        is $exit, 1, 'the call failed at run time';
    }
}

my $noop = 'multi trait_mod:<is>(Routine $r, :$noop!) { }; ';
my $wrapped = 'multi trait_mod:<is>(Routine $r, :$wrapped!) { $r.wrap(-> |c { callsame }) }; ';
my $loose = 'use nqp; multi trait_mod:<is>(Routine $r, :$loose!) { '
    ~ 'nqp::bindattr(nqp::decont($r), Code, q[$!signature], :($x?)) }; ';
my $opt = 'multi trait_mod:<is>(Routine $r, :$opt!) { for $r.signature.params -> $p { '
    ~ 'my $a = $p.^attributes.first(*.name eq q[$!flags]); $a.set_value($p, $a.get_value($p) +| 2048) } }; ';

refuted $noop ~ 'say 1; sub f(Int $x) is noop {}; f("a")',
    ('Calling f(Str) will never work with declared signature (Int $x)',),
    'a no-op trait leaves the call refuted';

refuted $wrapped ~ 'say 1; sub h(Int $x) is wrapped {}; h("a")',
    ('Calling h(Str) will never work with declared signature (Int $x)',),
    'a trait that wraps the routine leaves the call refuted';

runs-then-dies $loose ~ 'say 1; sub g(Int $x) is loose {}; g()',
    'a trait that binds a new signature leaves the call to the binder';

runs-then-dies $opt ~ 'say 1; sub g(Int $x) is opt {}; g()',
    "a trait that sets a parameter's flags leaves the call to the binder";

refuted $noop ~ $loose ~ 'sub f(Int $x) is noop {}; sub k(Int $x) {}; sub g(Int $x) is loose {}; '
    ~ 'f("a"); k("b"); g("c")',
    ('Calling f(Str) will never work with declared signature (Int $x)',
     'Calling k(Str) will never work with declared signature (Int $x)'),
    'traited and plain refutations report together, the rewritten one left out';

runs-then-dies $loose ~ 'say 1; sub g(Int $x) is loose {}; sub k(Int $x) {}; g("c")',
    'a rewritten callee alone leaves the unit to run';

refuted $noop ~ 'say 1; multi sub m(Int $x) is noop {}; multi sub m(Rat $x) {}; m("a")',
    ('Calling m(Str) will never work with any of these multi signatures:',),
    'a multi candidate with a no-op trait leaves the call refuted (#20040)';

refuted $noop ~ 'say 1; proto sub m(|) {*}; multi sub m(Int $x) is noop {}; multi sub m(Rat $x) is noop {}; m("a")',
    ('Calling m(Str) will never work with any of these multi signatures:',),
    '... every candidate traited, under a proto';

runs-then-dies $noop ~ $opt ~ 'say 1; multi sub m(Int $x) is noop {}; multi sub m(Rat $x) is opt {}; m()',
    "a candidate whose trait set a parameter's flags leaves the call to the binder";

{
    my ($out, $err, $exit) = run-code($opt ~ 'my $seen; multi trait_mod:<is>(Routine $r, :$see!) { $seen = $r.signature }; '
        ~ 'multi sub m(Int $x) is see is opt {}; multi sub m(Rat $x) {}; '
        ~ 'print ($seen === &m.candidates[0].signature, &m.candidates[0].signature.params[0].optional).join(",")');
    is $out, 'True,True', "a trait's candidate is the one .candidates hands out, signature and all";
}
