use v6;
use Test;

# Small differences from rakudo around assignment operators and parameters
# (#23261). Every value was measured on rakudo 2026.11.

plan 29;

sub message(&code) {
    try code();
    $! ?? $!.message !! 'lived';
}

# --- an undefined target starts from the operator's value for no arguments
{
    my @a = 1, Any;
    @a X*= 5;
    is-deeply @a, [5, 5], 'X*= over an undefined element';
    my @b = 1, Any;
    @b »*=» 5;
    is-deeply @b, [5, 5], '»*=» over an undefined element';
    my @c = 1, Any;
    @c Z*= 5, 6;
    is-deeply @c, [5, 6], 'Z*= over an undefined element';
}
{
    my %h = a => 1;
    %h<a b> X*= 5;
    is-deeply %h, {a => 5, b => 5}, 'X*= over a slice with a key that does not exist';
    my %s = a => 1;
    %s<a b> X~= 5;
    is-deeply %s, {a => '15', b => '5'}, 'X~= over such a slice';
    my @a = 1;
    @a[0, 2] X*= 5;
    is-deeply @a.raku, '[5, Any, 5]', 'X*= over an array slice past the end';
    my @z = 1;
    @z[0, 2] Z*= 5, 6;
    is-deeply @z.raku, '[5, Any, 6]', 'Z*= over an array slice past the end';
}

# --- a hyper assignment to a list of variables
{
    my ($a, $b);
    ($a, $b) »*=» 3;
    is-deeply ($a, $b), (3, 3), '»*=» over undefined variables';
    ($a, $b) »+=« (3, 4);
    is-deeply ($a, $b), (6, 7), '»+=« pairs them';
    is-deeply (($a, $b) »+=» 1), (7, 8), 'the value is the list of results';
    my $c = 1;
    (($a, $b), $c) »+=» 1;
    is-deeply ($a, $b, $c), (8, 9, 2), 'a nested list';
    my @d = 1, 2;
    ($c, @d) »+=» 1;
    is-deeply @d, [2, 3], 'an array in the list, element by element';
    my @e = 1, 2;
    my %h;
    (@e[0], %h<x>) »+=» 5;
    is-deeply (@e, %h), ([6, 2], {x => 5}), 'elements in the list';
    is message({ ($c, 3) »+=» 1 }), 'Cannot modify an immutable Int (3)', 'a literal in the list is refused';
}

# --- ++ on a binding
{
    my $b = 1;
    (my $c := $b)++;
    is $b, 2, '(my $c := $b)++ moves $b';
    ($c := $b)++;
    is $b, 3, '($c := $b)++ too';
    (my \d = $b)++;
    is $b, 4, '(my \d = $b)++ too';
    ++(my $e := $b);
    is $b, 5, 'the prefix form';
}

# --- an assignment through a method that gives a value
{
    my %h = a => 1;
    is message({ %h.values = 7 }), 'Cannot modify an immutable Seq ((1))', '%h.values = 7';
    my @a = 1, 2;
    is message({ @a.max = 9 }), 'Cannot modify an immutable Int (2)', '@a.max = 9';
}

# --- a literal as a parameter
{
    sub copied(1 is copy) { 'ran' }
    is copied(1), 'ran', 'a literal parameter takes a trait';
    sub constrained(1 where 2) { }
    like message({ constrained(|(1,)) }), /"parameter '<anon>'"/, 'it is anonymous in a message';
}

# --- a typed slurpy is refused wherever it is written
for '-> Int +@a { }', 'my $c = -> Int *@a { }', 'for 1, 2 -> Int *@a { }', 'for 1, 2 -> Int +@a { }', 'sub f(Int +@x) { }' -> $code {
    throws-like $code, X::Parameter::TypedSlurpy, $code;
}
throws-like 'my $c = -> Int *%a { }', X::Parameter::TypedSlurpy, 'a hash', kind => 'named';
lives-ok { EVAL 'my $c = -> Int +a { }' }, 'a sigilless +a may be typed';
