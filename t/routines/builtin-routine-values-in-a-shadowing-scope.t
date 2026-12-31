use Test;

# A built-in routine held in a value is that routine wherever it is called,
# also beside a routine or a variable of its name (#25866).

plan 24;

my $plus     = &infix:<+>;
my $minus    = &prefix:<->;
my $absolute = &abs;

{
    my &infix:<+> = -> $a, $b { "var" };
    is $plus(1, 2), 3, 'an infix';
    is $plus.(1, 2), 3, '... with a dot';
    is (1, 2, 3).reduce($plus), 6, '... under reduce';
}
{
    my &prefix:<-> = -> $a { "var" };
    is $minus(1), '-1', 'a prefix';
    is (1, 2).map($minus).join(' '), '-1 -2', '... under map';
}
{
    my sub abs($a) { "sub" }
    is $absolute(-1), 1, 'a function beside a sub of its name';
    is-deeply (-1, 2).map($absolute).List, (1, 2), '... under map';
    is-deeply (-3, 2).sort($absolute).List, (2, -3), '... under sort';
    is abs(-1), 'sub', 'the call by name is the sub';
    is &abs(-1), 'sub', '... and so is &abs';
}
{
    my &abs = -> $a { "var" };
    is $absolute(-1), 1, 'a function beside a variable of its name';
    is abs(-1), 'var', 'the call by name is the variable';
}
{
    my $p = &uc;
    my $core = &CORE::uc;
    {
        my sub uc($a) { "sub" }
        is $p("a"), 'A', 'a value taken outside of the block';
        is $core("a"), 'A', '&CORE::uc';
        is-deeply <a b>.map($p).List, <A B>, 'under map';
        is "a".$p, 'A', 'as a method';
        is uc("a"), 'sub', 'the call by name';
    }
}
{
    class Shape { }
    my $before = &abs;
    {
        multi abs(Shape) { "shape" }
        is $before(-1), 1, 'beside a multi candidate of its name';
        is &abs(Shape), 'shape', 'the candidate';
        is &abs(-2), 2, '... beside the built-in ones';
        my $p = &abs;
        is $p(Shape), 'shape', 'the family in a value has the candidate';
        is $p(-2), 2, '... and the built-in ones';
    }
}
{
    class Money { has $.n }
    multi infix:<*>(Money $a, Money $b) { Money.new(n => $a.n + $b.n) }
    my $p = &infix:<*>;
    is $p(Money.new(n => 1), Money.new(n => 2)).n, 3, 'an operator with a candidate of the program';
    is $p(2, 3), 6, "... on numbers";
}
