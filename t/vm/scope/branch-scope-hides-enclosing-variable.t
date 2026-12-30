use Test;

plan 13;

# A block compiled in line keeps a variable of its own in a slot of the
# enclosing routine or closure. What the code after the block names is the
# variable of the scope around that routine.

{
    my $e = 5;
    my &c = { try { if 1 { my $e = 7 } }; $e };
    is-deeply (c(), $e), (5, 5), 'an `if` that ends a `try`';
}
{
    my $e = 5;
    my &c = { try { if 0 { 3 } else { my $e = 7; 4 } }; $e };
    is-deeply (c(), $e), (5, 5), 'its `else`';
}
{
    my $e = 5;
    my &c = { $e = 6; try { unless 0 { my $e = 7 } }; $e++; $e };
    is-deeply (c(), $e), (7, 7), 'a later write goes to the enclosing variable';
}
{
    sub fo(\e) { my &c = { try { e = 9; if 1 { my \e = 7 } }; e }; (c(), e) }
    my $x = 5;
    is-deeply fo($x), (9, 9), 'a sigilless term';
    is $x, 9, '... whose container has the value';
}
{
    sub fo(\e) { try { my (\e, \f) = 7, 8 }; e = 9; e }
    my $x = 5;
    is fo($x), 9, 'a term of a list declaration in a `try`';
    is $x, 9, '... leaves the enclosing term writable';
}

# The source of a bind is found by name when it is no variable of the routine.
{
    sub fo(\e) { sub c { try { my \e = 7 }; my \h := e; h++; e }; (c(), c(), e) }
    my $x = 5;
    is-deeply fo($x), (6, 7, 7), 'a term bound after a `try` that hides the source';
    is $x, 7, '... names the container of the source';
}
{
    sub fo($e is rw) { sub c { if 1 { my $e = 7 }; my $h := $e; $h++; $e }; (c(), c(), $e) }
    my $x = 5;
    is-deeply fo($x), (6, 7, 7), 'a variable bound after an `if`';
    is $x, 7, '... names the container of the source';
}
{
    my $e = 5;
    my &c = { { my $e = 7 }; my $h := $e; $h++; $e };
    c() for ^2;
    is $e, 7, 'in a closure';
}
is EVAL(q[my $e = 5; try { if 1 { my $e = 7 } }; EVAL q[$e]]), 5, 'in an EVAL';
