use Test;

# A named parameter that is a dynamic array, hash or code variable (#24283).

plan 10;

sub array-of { @*A.elems }
sub hash-of  { %*H<a> }
sub code-of  { &*C() }

{
    sub f(:@*A) { array-of() }
    is f(A => [1, 2]), 2, ':@*A';
    is f(:A[1, 2, 3]), 3, 'as a colonpair';
}
{
    sub f(:%*H) { hash-of() }
    is f(H => { a => 4 }), 4, ':%*H';
}
{
    sub f(:&*C) { code-of() }
    is f(C => { 5 }), 5, ':&*C';
}
{
    multi f(:@*A!) { array-of() }
    multi f(:%*H!) { hash-of() }
    is f(A => [1, 2]), 2, 'a required one selects a multi candidate';
    is f(H => { a => 6 }), 6, 'and the other';
}
{
    my &b = -> :@*A { array-of() };
    is b(A => [3]), 1, 'of a pointy block';
}
{
    class K { method m(:@*A) { array-of() } }
    is K.m(A => [1, 2]), 2, 'of a method';
}
{
    sub f(:@*A = [7, 8]) { array-of() }
    is f(), 2, 'its default';
    throws-like { f(B => 1) }, Exception, 'another name is still refused',
        message => /B/;
}
