use Test;

# A term declared in a nested scope is another variable than the captured one
# of the same name, for a store as well as for a read (#25644).

plan 24;

my $refused = /'Cannot modify an immutable Int (5)'/;

{
    my $x = 5;
    (-> \e { my &c = { { my \e = 7 }; e = 9 }; c(); is e, 9, 'assignment through a captured term' })($x);
    is $x, 9, '... reaches the variable';
}
{
    my $x = 5;
    (-> \e { my &c = { if 1 { my \e = 7 }; e++ }; c() })($x);
    is $x, 6, 'postfix increment of a captured term';
}
{
    my $x = 5;
    (-> \e { my &c = { { my \e = 7 }; e += 2 }; c() })($x);
    is $x, 7, 'compound assignment to a captured term';
}
{
    my $x = 5;
    (-> \e { my &c = { e = 6; { my \e = 7 } }; c() })($x);
    is $x, 6, 'the nested declaration can come after the store';
}
{
    my $x = 1;
    sub f(\e) { my &c = { { my \e = 7 }; (e = 9) }; c() }
    is f($x), 9, 'the assignment as an expression';
    is $x, 9, '... stores too';
}
{
    my $x = 5;
    my \e := $x;
    sub c { { my \e = 7 }; e = 9 }
    c();
    is $x, 9, 'assignment in a sub';
}
{
    my $x = 5;
    my \e := $x;
    class K { method c { { my \e = 7 }; e = 9 } }
    K.c;
    is $x, 9, 'assignment in a method';
}
{
    my \e = [1, 2];
    my &c = { { my \e = 7 }; e = 9, 8, 7 };
    c();
    is-deeply e, [9, 8, 7], 'a term bound to an Array takes the list';
}
{
    my %h;
    my &c = -> \e { my &d = { { my \e = 7 }; e = 9 }; d };
    c(%h<a>);
    is-deeply %h, { a => 9 }, 'a term bound to a missing element creates it';
}
{
    my \e = 5;
    my &c = { { my \e = 7 }; e = 9 };
    throws-like { c() }, X::Assignment::RO, message => $refused, 'a term bound to a value refuses the store';
    my &d = { { my \e = 7 }; e += 9 };
    throws-like { d() }, X::Assignment::RO, message => $refused, '... and the compound one';
    my &i = { { my \e = 7 }; e++ };
    throws-like { i() }, X::Multi::NoMatch, message => /'Int:D'/, '... and the increment';
}

# After the nested scope, a by-name read finds the enclosing term again.
{
    my \e = 5;
    try { my \e = 9 };
    is EVAL(q[e]), 5, 'EVAL after a try block that shadows the term';
    is ::("e"), 5, 'a symbolic lookup after it';
}
{
    my \e = 5;
    { my \e = 9; die; CATCH { default { } } }
    is EVAL(q[e]), 5, 'EVAL after a block with a CATCH';
}
{
    my $x = 5;
    (-> \e { my &c = { try { my \e = 7 }; e }; is c(), 5, 'a closure after its try block' })($x);
    (-> \e { try { my \e = 9 }; EVAL q[e = 3] })($x);
    is $x, 3, 'EVAL stores into the enclosing term';
}
{
    my \e = 5;
    for ^2 { my \e = $ = 9 }
    throws-like q[e = 3], X::Assignment::RO, message => $refused, 'EVAL after a loop with a writable term';
}
{
    my \e = 5;
    if 1 { my \e = $ = 9 }
    throws-like q[e = 3], X::Assignment::RO, message => $refused, 'EVAL after a branch with one';
}
{
    my \e = 5;
    try { my \e = $ = 9 };
    is EVAL(q[e]), 5, 'EVAL after a try block with one';
    throws-like q[e = 3], X::Assignment::RO, message => $refused, '... refuses the store';
}
{
    my $x = 1;
    my \e = $x;
    try { my \e = 9 };
    e = 7;
    is $x, 7, 'the enclosing term is still writable';
}
