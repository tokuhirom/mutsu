use v6;
use Test;

# A HyperSeq or a RaceSeq is an Iterable: where a list gives its elements, it
# gives its elements too, and is not one element itself.

plan 28;

{
    my @a;
    @a[0, 1] = (1, 2).hyper;
    is-deeply @a, [1, 2], 'positional slice, .hyper';
    @a[0, 1] = (3, 4).race;
    is-deeply @a, [3, 4], 'positional slice, .race';
    @a[*] = (5, 6).hyper.map(* + 1);
    is-deeply @a, [6, 7], 'whatever slice, a mapped .hyper';
}
{
    my %h;
    %h<a b> = (1, 2).hyper;
    is-deeply %h, { a => 1, b => 2 }, 'associative slice';
    my ($x, $y);
    ($x, $y) = (1, 2).hyper;
    is $y, 2, 'list assignment';
}

is-deeply Array.new((1, 2).hyper), [1, 2], 'Array.new';
is-deeply Array[Int].new((1, 2).hyper).elems, 2, 'Array[Int].new';
is-deeply List.new((1, 2).hyper).elems, 1, 'List.new keeps one element';
is-deeply Set.new((1, 2).hyper), set(1, 2), 'Set.new';
is-deeply Bag.new((1, 1).hyper), bag(1, 1), 'Bag.new';
is-deeply Mix.new((1, 2).hyper.map(* + 1)), mix(2, 3), 'Mix.new, a mapped .hyper';
is-deeply Buf.new((1, 2).hyper), Buf.new(1, 2), 'Buf.new';

{
    constant @c = (1, 2).hyper;
    is @c.elems, 2, 'constant @c';
    constant %c = ("a" => 1, "b" => 2).hyper;
    is %c<b>, 2, 'constant %c';
    my @s[2] = (1, 2).hyper;
    is @s[1], 2, 'a shaped array';
}
{
    my class C { has %.a; has @.b }
    my $c = C.new(a => (a => 1, b => 2).hyper, b => (1, 2).hyper);
    is $c.a<b>, 2, 'a hash attribute';
    is $c.b.elems, 2, 'an array attribute';
}
{
    my %h;
    %h.push(("a" => 1, "b" => 2).hyper);
    is-deeply %h, { a => 1, b => 2 }, 'Hash.push';
}
{
    my @got;
    react { whenever Supply.from-list((1, 2).hyper) { @got.push: $_ } }
    is-deeply @got, [1, 2], 'Supply.from-list';
}

ok (1, 2).hyper.map(* + 1)[1]:exists, ':exists on a mapped .hyper';

ok (1, 2).hyper eqv (1, 2).hyper, 'eqv, the same elements';
nok (1, 2).hyper eqv (3, 4).hyper, 'eqv, other elements';
nok (1, 2).hyper eqv (1, 2).race, 'eqv, a HyperSeq and a RaceSeq';
ok (1, 2).race.map(* + 1) eqv (2, 3).race, 'eqv, a mapped .race';

is-deeply $((1, 2).hyper).Array, [1, 2], '.Array of one in a $';
is $((1, 2).hyper.map(* + 1)).List.elems, 2, '.List of one in a $';
is (1, 2).hyper.^mro.map(*.^name).join(' '), 'HyperSeq Any Mu', '.^mro of a HyperSeq';
is (1, 2).race.^mro.map(*.^name).join(' '), 'RaceSeq Any Mu', '.^mro of a RaceSeq';
