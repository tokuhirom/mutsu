use v6;
use Test;

# `{ @^a; @a.elems }` is `-> @a { @a.elems }`: the plain name of a placeholder
# names the parameter in the block and in every block below it (#24085).

plan 30;

is { @^a; @a.elems }([1, 2, 3]), 3, '@a in the block itself';
is { %^h; %h<x> }({ x => 4 }), 4, '%h';
is { $:n; $n }(n => 4), 4, '$n of $:n';
is { @:n; @n[0] }(n => [4]), 4, '@n of @:n';
is { &^f; f(3) }(* + 1), 4, 'f() of &^f';
is { &^f; &f(3) }(* + 1), 4, '&f of &^f';

{
    my &c = { @^a; my &g = { @a.elems }; g() };
    is c([1, 2, 3]), 3, 'in a closure';
    my &d = { $:n; (1..2).map({ $n }) };
    is-deeply d(n => 4).List, (4, 4), 'in a map block';
    my &e = { &^f; (1..2).map({ f($_) }) };
    is-deeply e(* + 1).List, (2, 3), 'a routine in a map block';
    my &h = { @^a; sub f { @a.elems }; f() };
    is h([1, 2]), 2, 'in a named routine';
    my &i = { @^a; if 1 { @a[0] } };
    is i([7]), 7, 'in an if block';
    my &j = { @^a; "x{ @a }y@a[]" };
    is j([7]), 'x7y7', 'in a string';
    my &k = { @^a; my $r; "x" ~~ / x { $r = @a[0] } /; $r };
    is k([7]), 7, 'in a regex';
    my &l = { @^a; -> { EVAL q[@a[0]] }() };
    is l([7]), 7, 'in an EVAL';
    my &m = { @^a; start { @a + 1 } };
    is await(m([1, 2])), 3, 'in another thread';
    my &n = { $^a; $:b; start { $a + $b } };
    is await(n(1, :b(3))), 4, 'beside a scalar';
    my &o = { @^a; gather { take @a[1] } };
    is-deeply o([3, 5]).List, (5,), 'in a gather';
}
{
    my &c = { @^a; -> { @a.push(5) }(); @a };
    is-deeply c([3, 4]), [3, 4, 5], 'a change below is a change of the argument';
    my @a = 9;
    my &d = { @^a; (1..2).map({ @a[0] }) };
    is-deeply d([1, 2]).List, (1, 1), 'it hides an outer variable';
    is @a[0], 9, 'which is left alone';
    my &e = { @^a; (1..2).map({ my @a = 7; @a[0] }) };
    is-deeply e([1]).List, (7, 7), 'and an inner variable hides it';
    is { @^a; { @^b; @a.elems + @b }([1]) }([3, 5]), 3, 'two blocks';
    is { @^a; { @^a; @a.elems }([1]) }([3, 5]), 1, 'two blocks with one name';
}

sub f { @^a; (1..2).map({ @a[0] }) }
is-deeply f([3, 5]).List, (3, 3), 'a sub';
sub g { $:k; (1..2).map({ $k }) }
is-deeply g(k => 5).List, (5, 5), 'a named parameter of a sub';

my @seen;
for [1, 2], [3, 4] { @^a; { @seen.push: @a.elems } }
is-deeply @seen, [2, 2], 'a for block';
if [1, 2] { @^a; { @seen.push: @a[1] } }
is @seen.tail, 2, 'an if block';
given [1, 5] { @^a; { @seen.push: @a[1] } }
is @seen.tail, 5, 'a given block';
{ @^a; { @seen.push: @a[1] } } given [1, 6];
is @seen.tail, 6, 'a block with a modifier';
dies-ok { { $:n; $n = 3 }(n => 1) }, 'the parameter is read-only';
