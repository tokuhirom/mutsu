use Test;

plan 9;

# A blockless `BEGIN my $x = EXPR` in a block or a routine runs when the parse
# reaches it and declares `$x` in that block (ADR-20414). Its initializer
# sees what the parse has made so far, not what the mainline assigns later.

my $u = 1;
{
    BEGIN my $p = $u;
    ok $p === Any, 'the initializer reads a unit variable at parse time';
}

{
    BEGIN my $plus = '+';
    is $plus, '+', 'the block reads the declared variable';
}

my $seen;
{
    BEGIN my $a = 5;
    BEGIN $seen = $a + 1;
    is $a, 5, 'the variable keeps the value its BEGIN gave';
}
is $seen, 6, 'a later BEGIN of the block reads the declared variable';

sub f { BEGIN my $x = 5; $x++ }
f;
is f(), 5, 'each call of a routine starts from the BEGIN-time value';

my $s = 'unit';
{
    BEGIN my $s = 'inner';
    is $s, 'inner', 'the declaration shadows the unit variable in its block';
}
is $s, 'unit', 'the unit variable is untouched';

{
    BEGIN my $n;
    ok $n === Any, 'a declaration with no initializer holds Any';
}

my @order;
{
    BEGIN my $x = @order.push('nested').elems;
}
BEGIN @order.push('top');
is @order, <nested top>, 'a nested declaring BEGIN runs in source order';

# vim: expandtab shiftwidth=4
