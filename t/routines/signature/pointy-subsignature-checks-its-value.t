use v6;
use Test;

# A pointy block's sub-signature binds like a routine's: a value it does not
# fit is refused instead of being read as far as it goes (#23618).

plan 5;

sub message(&code) {
    my $message = 'no error';
    try { code(); CATCH { default { $message = .message } } }
    $message
}

subtest 'the number of elements' => {
    plan 11;
    my @seen;
    is message({ for ((1, 2, 3),) -> ($a, $b) { @seen.push: $a } }),
        "Too many positionals passed to '<anon>'; expected 2 arguments but got 3 in sub-signature",
        'for with an element too many';
    is-deeply @seen, [], '... and its body does not run';
    is message({ for ((1,),) -> [$a, $b] { } }),
        "Too few positionals passed to '<anon>'; expected 2 arguments but got 1 in sub-signature",
        'for with an element too few';
    like message({ for ((1, 2, 3), 4) -> ($a, $b), $c { } }), /'Too many positionals'/,
        'one of several parameters';
    like message({ given (1, 2, 3) -> ($a, $b) { } }), /'Too many positionals'/, 'given';
    like message({ with (1, 2, 3) -> ($a, $b) { } }), /'Too many positionals'/, 'with';
    like message({ if (1, 2, 3) -> ($a, $b) { } }), /'Too many positionals'/, 'if';
    like message({ my @q = (1, 2, 3),; while @q.shift -> ($a, $b) { } }), /'Too many positionals'/, 'while';
    is message({ for ((1, (2, 3, 4)),) -> ($a, ($b, $c)) { } }),
        "Too many positionals passed to '<anon>'; expected 2 arguments but got 3 in sub-signature in sub-signature",
        'a nested sub-signature';
    is message({ for ((1,),) -> ($a, $b, *@r) { } }),
        "Too few positionals passed to '<anon>'; expected at least 2 arguments but got only 1 in sub-signature",
        'a slurpy';
    is message({ for ((),) -> ($a, *@r) { } }),
        "Too few positionals passed to '<anon>'; expected at least 1 argument but got only 0 in sub-signature",
        'a slurpy after one parameter';
}

subtest 'types, literals and where clauses' => {
    plan 6;
    is message({ for ((1, "x"),) -> (Int $a, Int $b) { } }),
        "Type check failed in binding to parameter '\$b'; expected Int but got Str (\"x\")", 'a type';
    is message({ for ((1, 2),) -> (@a, $b) { } }),
        "Type check failed in binding to parameter '\@a'; expected Positional but got Int (1)", 'an array';
    is message({ for ((1, 2),) -> (&f, $b) { } }),
        "Type check failed in binding to parameter '\&f'; expected Callable but got Int (1)", 'a callable';
    is message({ for ((1, 2),) -> (7, $b) { } }),
        "Constraint type check failed in binding to parameter '<anon>'; expected 7 but got 1", 'a literal';
    like message({ for ((2, 1),) -> ($a, $b where { $b > $a }) { } }),
        /'Constraint type check failed in binding to parameter'/, 'a where clause';
    my @seen;
    for ((1, 2),) -> ($a, $b where { $b > $a }) { @seen.push: $b }
    is-deeply @seen, [2], 'a where clause that holds';
}

subtest 'what a value is taken apart as' => {
    plan 11;
    like message({ for (a => 1,) -> ($k) { } }), /'Too few positionals'/, 'a Pair has no positional part';
    like message({ for ((1..3),) -> ($a, $b, $c) { } }), /'Too few positionals'/, 'nor has a Range';
    is message({ for ((1, k => 2),) -> ($a) { } }),
        "Unexpected named argument 'k' passed in sub-signature", 'a Pair in a list is a named part';
    sub two(($a, $b)) { "$a $b" }
    is two(gather { take 1; take 2 }), '1 2', 'a gather is pulled';
    is two((1, 2).Seq), '1 2', 'a Seq';
    like message({ two(1..2) }), /'Too few positionals'/, 'a Range as a routine argument';
    like message({ two(Any) }), /'Too few positionals' .* 'got 0'/, 'Any';
    like message({ two(Int) }), /'Cannot unpack or Capture `(Int)`'/, 'a type object';
    sub rest((*%h)) { %h }
    my $pair = a => 1;
    is-deeply rest($pair), %(key => 'a', value => 1), 'a Pair gives its key and value only';
    multi pick(($a)) { 'unpacked' }
    multi pick($x) { 'whole' }
    is pick($pair), 'whole', 'a multi candidate does not take a Pair apart by position';
    is pick(1..1), 'whole', 'nor a Range';
}

subtest 'nothing is evaluated twice' => {
    plan 4;
    my $n = 0;
    my @seen;
    for ((1,), (2,)) -> ($a, $b = ++$n) { @seen.push: $b }
    is-deeply @seen, [1, 2], 'a default runs once per iteration';
    my @coerced;
    for ((1, "2"),) -> ($a, Int() $b) { @coerced.push: $b }
    is-deeply @coerced, [2], 'a coercion';
    my @a = [1, 2], [3, 4];
    for @a -> ($a is rw, $b) { $a = 9 }
    is-deeply @a, [[9, 2], [9, 4]], 'is rw still reaches the elements';
    for @a <-> ($a, $b) { $b = 0 }
    is-deeply @a, [[9, 0], [9, 0]], 'and so does <->';
}

subtest 'patterns that fit' => {
    plan 8;
    my @seen;
    for (a => 1), (b => 2) -> (:$key, :$value) { @seen.push: "$key$value" }
    is-deeply @seen, ['a1', 'b2'], 'the parts of a Pair';
    @seen = ();
    for (a => (1, 2),) -> (:$key, :value(($x, $y))) { @seen.push: "$key$x$y" }
    is-deeply @seen, ['a12'], 'a nested value';
    @seen = ();
    for ((1, 2, 3),) -> ($a, |c) { @seen.push: $a, c.elems }
    is-deeply @seen, [1, 2], 'a capture';
    @seen = ();
    for ((1, 2),) -> |c ($a) { @seen.push: $a.join('-') }
    is-deeply @seen, ['1-2'], 'the sub-signature of a capture';
    is-deeply (given (1, 2) -> |c { c }), \((1, 2)), 'given with a capture';
    with (1, 2) -> |c ($a) { is-deeply $a, (1, 2), 'with, and its sub-signature' }
    @seen = ();
    for ((1, 2),) -> ($a, $b, $c?) { @seen.push: $c }
    is-deeply @seen, [Mu], 'an optional part';
    @seen = ();
    for { k => 1 }, { k => 2 } -> % (:$k) { @seen.push: $k }
    is-deeply @seen, [1, 2], 'a hash';
}
