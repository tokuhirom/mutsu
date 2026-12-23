use v6;
use Test;

# The source of a list assignment is iterated; a value that does not iterate is
# a list of itself, so the targets after the first one stay undefined.

plan 35;

sub assigned(Mu \source) {
    my ($a, $b);
    ($a, $b) = source;
    ($a, $b)
}

is-deeply assigned(5), (5, Any), 'Int';
is-deeply assigned("5"), ("5", Any), 'Str';
is-deeply assigned(1/2), (0.5, Any), 'Rat';
is-deeply assigned((x => 1)), ((x => 1), Any), 'Pair';
is-deeply assigned(Int), (Int, Any), 'a type object';
is-deeply assigned(set(1)), (set(1), Any), 'Set';
is-deeply assigned(bag(1, 1)), (bag(1, 1), Any), 'Bag';
is-deeply assigned(Buf.new(1, 2)), (Buf.new(1, 2), Any), 'Buf';
is-deeply assigned({ a => 1 }), ((a => 1), Any), 'a hash is its pairs';
is-deeply assigned(Map.new((a => 1))), ((a => 1), Any), 'so is a Map';
is-deeply assigned(1..3), (1, 2), 'Range';
is-deeply assigned((1, 2, 3)), (1, 2), 'List';
is-deeply assigned((1, 2, 3).Seq), (1, 2), 'Seq';
is-deeply assigned(1..Inf), (1, 2), 'an infinite Range';
{
    my $r = 1..3;
    my ($a, $b);
    ($a, $b) = $r;
    is-deeply ($a, $b), (1, 2), 'an itemized Range';
    my $h = { k => 7 };
    ($a, $b) = $h;
    is-deeply ($a, $b), ((k => 7), Any), 'an itemized hash';
}
{
    my ($a, $b) = { k => 7 };
    is-deeply ($a, $b), ((k => 7), Any), 'a declaration takes the pairs too';
    my ($c, $d) = set(1);
    is-deeply ($c, $d), (set(1), Any), 'and one Set';
}
{
    my class Two does Iterable { method iterator { (7, 8).iterator } }
    is-deeply assigned(Two.new), (7, 8), 'a user Iterable is iterated';
    my class Plain { has $.x }
    my ($a, $b) = 1, 2;
    ($a, $b) = Plain.new(x => 3);
    is-deeply ($a.x, $b), (3, Any), 'any other object is one element';
}
{
    my @x = 1, 2;
    my $b;
    (@x[0], $b) = 7;
    is-deeply (@x, $b), ([7, 2], Any), 'an element target';
    my ($a, @rest);
    ($a, @rest) = 5;
    is-deeply ($a, @rest), (5, []), 'an array target takes what is left';
}

# An assignment metaoperator on a list assigns its one result to the list.
{
    my ($a, $b) = 5, 2;
    ($a, $b) += 1;
    is-deeply ($a, $b), (3, Any), '+=';
}
{
    my ($a, $b) = 5, 2;
    ($a, $b) ~= 1;
    is-deeply ($a, $b), ("5 21", Any), '~=';
}
{
    my ($a, $b) = 5, 2;
    ($a, $b) &&= 7;
    is-deeply ($a, $b), (7, Any), '&&= stores';
    ($a, $b) //= 9;
    is-deeply ($a, $b), (7, Any), '//= keeps a defined list';
}
{
    my ($a, $b) = 5, 2;
    ($a, $b) minmax= 1;
    is-deeply ($a, $b), (1, 2), 'minmax= iterates the range it built';
}
{
    my ($a, $b) = 5, 2;
    my $range = (($a, $b) minmax 1);
    $a = 9;
    is-deeply $range, 1..5, 'a minmax Range holds values, not variables';
}
{
    my ($a, $b) = 5, 2;
    ($a, $b) Z= 1, 2;
    is-deeply ($a, $b), (1, 2), 'Z= as a statement takes the comma list';
}
{
    my $d = 1;
    my $c;
    ($c := $d) = 2;
    is-deeply ($c, $d), (2, 2), 'assigning to a binding writes through it';
}
{
    my $b = bag(1);
    my $d = bag(2);
    $b R(+)= $d;
    is-deeply ($b, $d), (bag(1), bag(1, 2)), 'R(+)= assigns to its right side';
}
ok [!(<)](1, 2), '[!(<)]';
ok [!(elem)](1, 2), '[!(elem)]';
nok [!(elem)](1, 1), '[!(elem)] of a member';
ok [!⊂](1, 2), '[!⊂]';
