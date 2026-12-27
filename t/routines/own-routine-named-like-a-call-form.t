use Test;

# A routine of the program named like a core one that the compiler turns into a
# form of its own is called as the routine it is, from inside its own body, from
# a place ahead of its declaration and from a nested block.

plan 13;

{
    sub first($n, $t) { $n < 3 ?? first($n + 1, $t) !! 'own' }
    is first(1, 2), 'own', 'first calls itself';
}
{
    sub grep($n, $t) { $n < 3 ?? grep($n + 1, $t) !! 'own' }
    is grep(1, 2), 'own', 'grep calls itself';
}
{
    sub first($n, $t) { my &b = { first($n + 1, $t) }; $n > 3 ?? 'own' !! b() }
    is first(1, 2), 'own', 'first from a block in it';
}
{
    multi sub first(Int $n, Str $t) { $n < 3 ?? first($n + 1, $t) !! 'own' }
    is first(1, 'a'), 'own', 'a multi';
}
{
    sub f { my $x = 1; map({ 3 }, $x) }
    is f(), 'own', 'map ahead of its declaration';
    sub map($n, $t) { 'own' }
}
{
    my $x = 1;
    is first({ 3 }, $x), 'own', 'first ahead of its declaration';
    sub first($n, $t) { 'own' }
}
{
    class A {
        method m { my $x = 1; first(1, $x) }
        sub first($n, $t) { 'own' }
    }
    is A.m, 'own', "a method calls its class's first";
}
{
    sub undefine($n) { $n < 3 ?? undefine($n + 1) !! 'own' }
    is undefine(1), 'own', 'undefine';
}
{
    sub return-rw($n) { $n < 3 ?? return-rw($n + 1) !! 'own' }
    is return-rw(1), 'own', 'return-rw';
}
{
    my $x = 1;
    is (map { $_++ }, $x).head, 1, 'the core map';
    is $x, 2, '... has the variable itself as the topic';
    is first({ $_ == 2 }, $x), 2, 'the core first';
    is-deeply (grep { $_ == 2 }, $x).List, (2,), 'the core grep';
}
