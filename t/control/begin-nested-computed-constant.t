use v6;
use Test;

# A computed term constant is computed when the parser reaches it, in a
# routine, a block, a loop body or a package body as at the top level
# (ADR-20414): a unit variable it changes holds the change only at BEGIN
# time, and a loop body does not compute it again.

plan 10;

{
    my $c;
    constant G0 = ++$c;
    is $c, 1, 'a block variable keeps what its constant left at BEGIN time';
}

{
    my $c = 0;
    constant G1 = ++$c;
    is G1, 1, 'a constant reaching an initialized block variable';
    is $c, 0, '... whose run-time initializer runs after it';
}

{
    my $count = 0;
    my @seen;
    for ^3 { constant G = ++$count; @seen.push(G) }
    is @seen.join, '111', 'a loop body\'s constant is computed once';
    is $count, 0, '... at parse time, before the unit assigns the variable';
}

{
    my $log = '';
    sub f() { constant C = do { $log ~= 'c'; 42 }; C }
    is f() + f(), 84, 'a routine\'s constant holds its value';
    is $log, '', '... computed at parse time, not per call';
}

{
    my @a = 1, 2;
    sub i { constant M = @a.elems; M }
    is i(), 0, 'a routine\'s constant sees the unit array as of parse time';
}

{
    class K { constant D = (1..3).sum; method d { D } }
    is K.d, 6, 'a class body\'s computed constant';
}

{
    role R { my constant E = 'e' x 3; method e { E } }
    class L does R { }
    is L.e, 'eee', 'a role body\'s computed constant';
}

