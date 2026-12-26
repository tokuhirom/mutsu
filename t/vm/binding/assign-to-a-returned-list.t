use Test;

# Assigning to a call that answers a List assigns to its elements (#23611).

plan 24;

my ($x, $y, @a, %h);
sub reset-all { $x = 1; $y = 2; @a = 8, 9; %h = () }

{
    reset-all;
    sub l { ($x, $y) }
    l() = 3, 4;
    is "$x $y", '3 4', 'two variables';
    l() = 5;
    is $x, 5, 'too few values: the first';
    is $y, Any, 'too few values: the rest is reset';
    l() = 1 .. Inf;
    is "$x $y", '1 2', 'an endless range';
    l() = $y, $x;
    is "$x $y", '2 1', 'a swap';
    my $stored = (l() = 6, 7);
    is-deeply $stored.List, (6, 7), 'the assignment answers the list';
}
{
    reset-all;
    sub l { ($x, @a, $y) }
    l() = 3, 4, 5;
    is $x, 3, 'a scalar ahead of an array';
    is-deeply @a, [4, 5], 'the array takes the rest';
    is $y, Any, 'nothing is left for the scalar after it';
}
{
    reset-all;
    sub l { ($x, %h) }
    l() = 3, (a => 5);
    is-deeply %h, {a => 5}, 'a hash takes the rest';
}
{
    reset-all;
    sub l { return ($x, $y) }
    l() = 3, 4;
    is "$x $y", '3 4', 'through return';
    sub m { return-rw ($x, $y) }
    m() = 5, 6;
    is "$x $y", '5 6', 'through return-rw';
    sub typed(--> List) { $x, $y }
    typed() = 7, 8;
    is "$x $y", '7 8', 'a routine with a return type';
    my &code = -> $ { ($x, $y) };
    code(1) = 9, 10;
    is "$x $y", '9 10', 'a block';
}
{
    reset-all;
    my class C {
        method plain { ($x, $y) }
        method rw is rw { ($x, $y) }
        method empty { () }
    }
    C.new.plain = 3, 4;
    is "$x $y", '3 4', 'a method';
    C.new.rw = 5, 6;
    is "$x $y", '5 6', 'an is rw method';
    lives-ok { C.new.empty = 3 }, 'an empty List has nothing to refuse';
}
{
    reset-all;
    sub l { ($x, 2) }
    throws-like { l() = 3, 4 }, X::Assignment::RO, message => /'Int (2)'/,
        'the error names the element that is no container';
    is $x, 3, 'the elements ahead of it are stored';
    sub literals { (1, 2) }
    throws-like { literals() = 3 }, X::Assignment::RO, message => /'Int (1)'/,
        'a List of values';
    sub values { @a.List }
    throws-like { values() = 3, 4 }, X::Assignment::RO, message => /'Int (8)'/,
        'the values of an array';
}
{
    my Int ($p, $q) = 1, 2;
    sub l { ($p, $q) }
    throws-like { l() = 'a', 4 }, X::TypeCheck::Assignment, 'the type of the variable holds';
    is $p, 1, 'and it keeps its value';
}
{
    sub l { [1, 2] }
    is-deeply (l() = 3).Array, [3], 'an Array is replaced as a whole';
}
