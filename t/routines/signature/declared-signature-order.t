use v6;
use Test;

# The order of the parameters of a declared signature is checked when the
# program is compiled, as that of a routine is (#24329).

plan 28;

sub refused($code, $after, $parameter, $misplaced = 'required') {
    throws-like $code, X::Parameter::WrongOrder, :$after, :$parameter, :$misplaced, $code;
}

refused 'my (*@a, $d) = 1, 2', 'variadic', '$d';
refused 'my (*@a, $d);', 'variadic', '$d';
refused 'our (*@a, @d) = 1, 2', 'variadic', '@d';
refused 'my (*%h, $b) = 1, 2', 'variadic', '$b';
refused 'my (|c, $d) = 1, 2', 'variadic', '$d';
refused 'my (*@a, [$b]) = 1, 2', 'variadic', '';
refused 'my (:$a, $b) = 1, 2', 'named', '$b';
refused 'my (:$a, \b) = 1, 2', 'named', 'b';
refused 'my (*@a, :$c, $d) = 1', 'named', '$d';
refused 'my (:$c, *@a, $d) = 1', 'variadic', '$d';
refused 'sub f(*@a, :$c, $d) { }', 'named', '$d';

# An optional element is one of a bind or of a nested signature only.
refused 'my (*@a, $b?) = 1', 'variadic', '$b';
refused 'my (*@a, $b?) := (1,)', 'variadic', '$b', 'optional positional';
refused 'my ($a?, $b) := (1, 2)', 'optional', '$b';
refused 'my ($a = 3, $b) := (1, 2)', 'optional', '$b';
refused 'my ($c, [$a?, $b]) = 1, 2', 'optional', '$b';
refused 'my ($c, [:$a, $b = 3]) = 1, 2', 'named', '$b', 'optional positional';
is EVAL('my ($a?, $b) = 1, 2; $b'), 2, 'an optional element of an assignment';
is EVAL('my ($a = 3, $b) = 1, 2; $a'), 1, '... with a default';
is EVAL('my (*@a, *%h, :$c) = 1, 2; @a.elems'), 2, 'variadic and named ones in any order';

# Traits of a parameter.
for 'my ($a, [$b is default(7), $c]) = 1, [2, 3]',
    'my ($a, ($b is dynamic, $c)) = 1, (2, 3)',
    'my ($a is default(3), $c) := (1, 2)' -> $code {
    throws-like $code, X::Comp::Trait::Unknown, $code;
}
is EVAL('my ($a is default(3), $c) = Nil, 2; $a'), 3, 'an assigned element is a variable, with its traits';

# An assignment to a composed array.
{
    my ($a, $b) = 7, 8;
    my $result = ([$a, $b] = 1, 2, 3);
    is-deeply $result, $[1, 2, 3], 'a composed array takes the whole list';
    is-deeply ($a, $b), (7, 8), '... and the variables in it nothing';
    ([$a, $b]) = 1, 2;
    is-deeply ($a, $b), (7, 8), '... in parentheses too';
    lives-ok { [1, 2] = 3 }, 'an array of literals';
}
