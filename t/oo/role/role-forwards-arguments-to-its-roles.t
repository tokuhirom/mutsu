use Test;

# The members a role gets from a role it does keep the arguments of that
# composition (#23737).

plan 27;

{
    my role I[::K, ::V] { method in { K, V } }
    my role O[::K, ::V] does I[V, K] { }
    is-deeply O[Int, Str].new.in, (Str, Int), 'swapped parameters of equal names';
    my role Q[::V, ::K] does O[K, V] { }
    is-deeply Q[Int, Str].new.in, (Int, Str), 'swapped twice';
    is-deeply (5 but Q[Int, Str]).in, (Int, Str), 'in a mixin';
}
{
    my role I[$n, ::V] { method in { $n, V } }
    my role O[::T] does I[3, T] { }
    my class C does O[Str] { }
    my role M does O[Num] { }
    is-deeply C.new.in, (3, Str), 'a value among the arguments, in a class';
    is-deeply O[Int].new.in, (3, Int), 'in a pun';
    is-deeply (5 but O[Rat]).in, (3, Rat), 'in a mixin';
    is-deeply M.new.in, (3, Num), 'through a role without parameters';
    is-deeply (5 but M).in, (3, Num), 'mixing that role in';
}
{
    my role I[::K] { method in { K } }
    my role O[::K] does I[Str] { method out { K } }
    is-deeply (O[Int].new.in, O[Int].new.out), (Str, Int), 'a fixed argument for a parameter of the same name';
    my role I2[::K] { method in2 { K } }
    my role P[::K] does I[Str] does I2[K] { }
    is-deeply (P[Rat].new.in, P[Rat].new.in2), (Str, Rat), 'two roles with one parameter name';
}
{
    my role I[::K] { multi method m(K $x) { K } }
    my role O does I[Str] does I[Int] { }
    is-deeply (O.new.m('a'), O.new.m(3)), (Str, Int), 'one role twice';
    my role P[::A, ::B] does I[A] does I[B] { }
    is-deeply (P[Str, Int].new.m('a'), P[Str, Int].new.m(4)), (Str, Int), 'one role twice with parameters';
}
{
    my role I[::K] { method in { 'one' } }
    my role I[::K, ::V] { method in { V } }
    my role I { method in { 'none' } }
    my role O[::T] does I[Str, T] { }
    is O[Int].new.in, Int, 'the arguments select the candidate of a role group';
}

# Attributes
{
    my role I { has Int $.a }
    my role O does I { }
    my class C does O { }
    dies-ok { O.new(a => 'x') }, 'the type of an attribute of a role a role does, in a pun';
    dies-ok { C.new(a => 'x') }, 'in a class';
    is C.new(a => 3).a, 3, 'a value of the type';
}
{
    my role I[::T] { has T $.a; has T @.l }
    my role F does I[Int] { }
    my role O[::X] does I[X] { }
    my class CF does F { }
    my class CO does O[Int] { }
    for CF, CO -> $c {
        dies-ok { $c.new(a => 'x') }, "{$c.^name}: a parameter as the type, wrong value";
        is $c.new(a => 3).a, 3, "{$c.^name}: right value";
        dies-ok { $c.new(l => ('x',)) }, "{$c.^name}: wrong element";
        is-deeply $c.new(l => (3, 4)).l.List, (3, 4), "{$c.^name}: right elements";
    }
}
{
    my role I[::K] { has $.d = K }
    my role O[::K, ::V] does I[V] { has $.e = K }
    my $o = O[Int, Str].new;
    is-deeply ($o.d, $o.e), (Str, Int), 'defaults read the parameters of their own role';
}
{
    my @built;
    my role I[::K] { submethod BUILD { @built.push: K } }
    my role O[::K, ::V] does I[V] { }
    O[Int, Str].new;
    is-deeply @built, [Str], 'BUILD reads the parameter of its own role';
}
{
    my role A { method m { 'A' } }
    my role B does A { }
    my role C[::T] does A { }
    my class D does B does A does C[Int] { }
    is D.new.m, 'A', 'one method that arrives by three ways is no conflict';
}
