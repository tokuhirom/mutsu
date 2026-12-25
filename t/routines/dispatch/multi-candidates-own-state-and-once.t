use Test;

# Each candidate of a multi has its own `state` variables and `once` results,
# also when only a literal, a `where` or a named parameter tells them apart
# (#23940).

plan 14;

{
    multi f($x where * > 5) { state $n = 0; ++$n }
    multi f($x) { state $n = 0; ++$n }
    is (f(9), f(1), f(8)), (1, 1, 2), 'state: a `where`';
}
{
    multi f(1) { state $n = 0; ++$n }
    multi f(2) { state $n = 0; ++$n }
    is (f(1), f(1), f(2)), (1, 2, 1), 'state: a literal';
}
{
    multi f(:$a!) { state $n = 0; ++$n }
    multi f(:$b!) { state $n = 0; ++$n }
    is (f(:a), f(:a), f(:b)), (1, 2, 1), 'state: a named parameter';
}
{
    multi f(1) { state @a; @a.push(1); +@a }
    multi f(2) { state @a; @a.push(1); +@a }
    is (f(1), f(1), f(2)), (1, 2, 1), 'state: an array';
}
{
    multi infix:<zz>($x where * > 5, $y) { state $n = 0; ++$n }
    multi infix:<zz>($x, $y) { state $n = 0; ++$n }
    is (9 zz 1, 1 zz 1, 8 zz 1), (1, 1, 2), 'state: an operator';
}
{
    proto f($) { state $n = 0; ++$n; {*} }
    multi f(1) { state $n = 0; ++$n }
    multi f(2) { state $n = 0; ++$n }
    is (f(1), f(1), f(2)), (1, 2, 1), 'state: with a proto that has the same variable';
}
{
    multi h(Int $x) { once { "i$x" } }
    multi h(Str $x) { once { "s$x" } }
    is (h(9), h('a'), h(8)), <i9 sa i9>, 'once in a sub';
    my &g = &h;
    is (g(1), g('b')), <i9 sa>, 'the same results through a code object';
}
{
    my class A {
        multi method f(Int) { once { "i" } }
        multi method f(Str) { once { "s" } }
        method g { once { "g" } }
    }
    is (A.f(1), A.f("a"), A.f(2), A.g), <i s i g>, 'once in a method';
}
{
    my class A {
        multi method f(Int) { (1,).map({ once { "i" } }).join }
        multi method f(Str) { (1,).map({ once { "s" } }).join }
    }
    is (A.f(1), A.f("a")), <i s>, 'once in a block of a method';
    my class B {
        has $.n = 0;
        method f { (1, 2).map({ once { ++$!n } }).eager; $!n }
    }
    my $b = B.new;
    is ($b.f, $b.f), (1, 2), 'which runs once for each clone of the block';
}
{
    multi h(Int $x) { once { rand } }
    multi h(Str $x) { once { rand } }
    is h(1), h(2), 'the first candidate runs its once a single time';
    isnt h(1), h("a"), 'the second one has another result';
    is (await (^4).map({ start h(1) })).unique.elems, 1, 'one result for all threads';
}
