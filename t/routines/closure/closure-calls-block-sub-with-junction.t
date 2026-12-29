use v6;
use Test;

# A closure that calls a sub of its enclosing block reaches it through the
# captured code object. A Junction argument threads there as in a direct call
# (#25398).

plan 11;

{
    sub positional(Int $c) { $c + 1 }
    sub named(Int :$c) { $c + 1 }
    sub untyped($c) { $c.^name }
    sub two(Int $a, Int $b) { "$a$b" }
    sub whole(Mu $c) { $c.^name }
    sub slurpy(*@c) { @c.elems }

    my &a = { positional(any(1, 2)) };
    my &b = { named(:c(any(1, 2))) };
    my &c = { untyped(all(1, "x")) };
    my &d = { two(1, all(3, 4)) };
    my &e = { two(any(1, 2), all(3, 4)) };
    my &f = { whole(any(1, 2)) };
    my &g = { slurpy(any(1, 2)) };

    is a().raku, 'any(2, 3)', 'a positional argument threads';
    is b().raku, 'any(2, 3)', 'a named argument threads';
    is c().raku, 'all("Int", "Str")', 'an untyped parameter threads';
    is d().raku, 'all("13", "14")', 'the second argument threads';
    is e().raku, 'all(any("13", "23"), any("14", "24"))', 'two junctions thread, `all` outermost';
    is f(), 'Junction', 'a `Mu` parameter takes the junction whole';
    is g(), 1, 'a slurpy takes the junction whole';
}

{
    my $calls = 0;
    sub counted($x) { $calls++; $x }
    my &count = { counted(1 | 2 | 3) };
    ok count() == 2, 'the junction of the results collapses';
    is $calls, 3, 'one call for each value, whose effects all stay';
}

{
    my $j = 1 | 2;
    sub raw(Any \x) { x.^name }
    my &r = { raw($j) };
    is r().raku, 'any("Int", "Int")', 'a raw parameter gets the value, not the variable';
    is $j.raku, 'any(1, 2)', 'the variable keeps its junction';
}
