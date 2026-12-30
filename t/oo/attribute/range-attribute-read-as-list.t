use v6;
use Test;

# The generated accessor of `has $.x` answers the value itself, not the `$`
# container that holds it, so a Range it returns is a list to loop over.

plan 21;

class C {
    has $.x;
    method own-item { my $n = 0; $n++ for $.x; $n }
    method private  { my $n = 0; $n++ for $!x; $n }
    method own-call { my $n = 0; $n++ for self.x; $n }
}
my $c = C.new(x => 1..3);

{ my @seen; for $c.x { @seen.push($_) }; is-deeply @seen, [1, 2, 3], 'for $c.x { }' }
{ my @seen; @seen.push($_) for $c.x; is-deeply @seen, [1, 2, 3], '... for $c.x' }
{ my @b = $c.x; is-deeply @b, [1, 2, 3], 'my @b = $c.x' }
{ my ($a, $b) = $c.x; is-deeply ($a, $b), (1, 2), 'my ($a, $b) = $c.x' }
{ my @z = <a b c d e>; is-deeply @z[$c.x], <b c d>, 'as the index of a slice' }
{ sub f(*@a) { @a.elems }; is f($c.x), 3, 'as a slurpy argument' }
is ([+] $c.x), 6, 'reduced';
is ($c.x X 1).elems, 3, 'crossed';
is ($c.x Z 1..3).elems, 3, 'zipped';
is flat($c.x, 4).elems, 4, 'flattened';
{ my $n = 0; for $c.x, 5 { $n++ }; is $n, 2, 'one item among others in a loop' }
is $c.own-item, 1, '$.x is one item';
is $c.private, 1, '$!x is one item';
is $c.own-call, 3, 'self.x is the list';

{
    my @seen;
    for C.new(x => 1..*).x { last if $_ > 3; @seen.push($_) }
    is-deeply @seen, [1, 2, 3], 'a range without an end';
}
{
    my class T { has Range $.x = 'a'..'c' }
    my @seen;
    @seen.push($_) for T.new.x;
    is-deeply @seen, ['a', 'b', 'c'], 'a typed attribute with a default';
}
{
    my class W { has $.x is rw }
    my $w = W.new(x => 1..3);
    my $n = 0;
    $n++ for $w.x;
    is $n, 1, 'an `is rw` accessor hands out the container';
    $w.x = 1..4;
    is $w.x.elems, 4, 'and can be assigned a range';
}
{
    my class S { has $.x; method set($!x) { self } }
    my $s = S.new.set(2..3);
    my $n = 0;
    for ^3 { $n += $s.x.elems; $n++ for $s.x }
    is $n, 12, 'the same call many times';
}
is-deeply $c.x, 1..3, 'the range itself';
isa-ok $c.x, Range;
