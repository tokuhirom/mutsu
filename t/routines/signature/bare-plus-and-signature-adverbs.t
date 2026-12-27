use Test;

# Leftovers of #25116: a bare `+` behind a type or a literal, the place and
# wording of the error for something that is no parameter, a signature written
# as an adverb, and assignments to nested declared lists.

plan 7;

# The class of the error `code` fails to compile with, its message and the
# text in front of its place.
sub refusal(Str $code) {
    my $failed = True;
    try { EVAL $code; $failed = False }
    return 'compiled' unless $failed;
    ($!.^name.subst(/'+{' .*/, ''), $!.message.lines.head)
}

sub place(Str $code) {
    try EVAL $code;
    $!.?pre // 'no place'
}

subtest 'a bare + behind a type is the anonymous slurpy' => {
    plan 14;
    sub typed(Int +) { 5 }
    is typed("a"), 5, 'its type constrains nothing';
    is typed(1, 2), 5, 'it takes several arguments';
    is typed(), 5, 'it takes none';
    is &typed.signature.raku, ':(Int +$)', 'its signature';
    is :(Int:D +).raku, ':(Int:D +$)', 'with a smiley';
    is :(+).raku, ':(+$)', 'without a type';
    sub returns(Int + --> Int) { 3 }
    is returns(1), 3, 'in front of a return type';
    sub traits(Int + is raw) { 4 }
    is traits(1), 4, 'with a trait';
    sub condition(+ where 1) { }
    is &condition.signature.params.elems, 1, 'with a where clause';
    multi either(Int +) { 'slurpy' }
    multi either(Str) { 'string' }
    is either("a"), 'string', 'a candidate with a plain parameter is narrower';
    is either(1), 'slurpy', 'the slurpy candidate binds';
    is either(1.5), 'slurpy', 'the slurpy candidate binds any value';
    is (-> Int + { 5 })(1, 2), 5, 'in a pointy block';
    sub literal(5 +) { }
    is &literal.signature.raku, ':(5)', 'behind a literal, only the literal counts';
}

subtest 'a bare + in a declared list' => {
    plan 3;
    lives-ok { EVAL 'my (+); my (Int +); my (5 +) = 5' }, 'it declares nothing';
    my ($first, Int +) = 1, 2;
    is $first, 1, 'the variable ahead of it is assigned';
    is refusal('my (+?)').head, 'X::Syntax::Malformed', 'a mark behind it is refused';
}

subtest 'an operator behind a type or a literal' => {
    my @cases =
        'sub f(Int *) { }'     => 'sub f(Int',
        'sub f($a, Int!) { }'  => 'sub f($a, Int',
        'sub f(5 -) { }'       => 'sub f(5',
        'sub f("a" ~ "b") { }' => 'sub f("a"',
        'sub f(Int + $x) { }'  => 'sub f(Int +',
        'sub f(5 + 1) { }'     => 'sub f(5 +',
        '-> Int * { }'         => '-> Int',
        ':(Int!)'              => ':(Int',
        'my ($x -)'            => 'my ($x',
        'my ($a, Int -)'       => 'my ($a, Int';
    plan 2 * @cases;
    for @cases -> (:key($code), :value($before)) {
        is-deeply refusal($code), ('X::Syntax::Malformed', 'Malformed parameter'), $code;
        is place($code), $before, "the place in $code";
    }
}

subtest 'a list of no parameters' => {
    plan 4;
    is-deeply refusal('my (-> $x)'), ('X::Syntax::Malformed', 'Malformed my'), 'my';
    is place('my (-> $x)'), 'my', 'its place';
    is-deeply refusal('our (-> $x)'), ('X::Syntax::Malformed', 'Malformed our'), 'our';
    is-deeply refusal('my (* )'), ('X::Syntax::Malformed', 'Malformed my'), 'a Whatever';
}

subtest 'a signature is no adverb' => {
    my @cases =
        'my $x; say $x:(3)'                => 'You can\'t adverb :(3)',
        'my $x; $x:(3)'                    => 'You can\'t adverb :(3)',
        'my $x; $x.foo:(3)'                => 'You can\'t adverb :(3)',
        'my $x; $x.foo(1) :(3)'            => 'You can\'t adverb :(3)',
        'my $x; $x .= foo:(3)'             => 'You can\'t adverb :(3)',
        'my @a; @a[0]:(3)'                 => 'You can\'t adverb :(3)',
        'say 1 + 2:(3)'                    => 'You can\'t adverb :(3)',
        'my &g:(Int $x)'                   => 'You can\'t adverb :(Int $x)',
        'state @a:(3)'                     => 'You can\'t adverb :(3)',
        'my class A { has $.x:(Int) = 3 }' => 'You can\'t adverb :(Int)';
    plan 1 + @cases;
    for @cases -> (:key($code), :value($message)) {
        is refusal($code).tail, $message, $code;
    }
    my (&g:(Int $x), $y) = { $_ + 1 }, 6;
    is g(2) + $y, 9, 'a declared list takes one, as a signature does';
}

subtest 'assignment to a nested declared list' => {
    plan 2;
    (my ($a, ($b, $c))) = 1, 2, 3;
    is-deeply ($a, $b, $c), (1, 2, 3), 'the variables are filled in order';
    (my ($d, ($e, $f))) = 1, (2, 3);
    is-deeply ($d, $e, $f), (1, (2, 3), Any), 'a list is one value';
}

subtest 'a trailing comment behind a constrained variable' => {
    plan 2;
    my $code = q:to/CODE/;
        my $c where { $_ } = { 1 }; #= the block
        $c.WHY.Str ~ '/' ~ $=pod.elems
        CODE
    is EVAL($code), 'the block/1', 'it documents the block of the initializer';
    is EVAL(q:to/CODE/), 0, 'it documents no block of the constraint';
        my $c where { $_ } = 5; #= nothing
        $=pod.elems
        CODE
}
