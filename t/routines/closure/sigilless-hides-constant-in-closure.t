use Test;

# A sigilless parameter or variable hides an outer constant of its name in the
# closures nested in its scope too, although the constant's value is known at
# compile time (ADR-23781).

plan 5;

constant K = 'outer';

is (-> \K { { K }() })('argument'), 'argument', 'a parameter of a pointy block';
sub f(\K) { { K }() }
is f('argument'), 'argument', 'a parameter of a sub';
{
    my \K = 'variable';
    is { K }(), 'variable', 'a variable of a block';
}
class A { method m(\K) { { K }() } }
is A.m('argument'), 'argument', 'a parameter of a method';
is { K }(), 'outer', 'the constant is untouched';
