use Test;

# A Proxy that FETCHes a list or a hash is that list or hash to every operator
# that takes one apart.

plan 21;

sub proxy($value) is rw { Proxy.new(FETCH => { $value }, STORE => -> $, $ { }) }

is-deeply [|proxy([1, 2]), 3], [1, 2, 3], 'prefix | in a list';
is-deeply (0, |proxy([1, 2])).List, (0, 1, 2), '... at its end';
{
    my @a = |proxy({a => 1});
    is-deeply @a, [a => 1], '... of a hash';
    my %h = |proxy({a => 1}), b => 2;
    is-deeply %h, {a => 1, b => 2}, '... in a hash';
}

sub positional($x, $y) { "$x-$y" }
is positional(|proxy([1, 2])), '1-2', '| in an argument list';
sub named(:$x, :$y) { "$x-$y" }
is named(|proxy({x => 1, y => 2})), '1-2', '... of a hash';
sub slurpy(*%named) { %named }
is-deeply slurpy(|proxy({x => 1})), {x => 1}, '... to a slurpy hash';

is-deeply proxy([1, 2]) »+» 1, [2, 3], 'the left side of a hyper operator';
is-deeply [3, 4] »+« proxy([1, 2]), [4, 6], 'the right side';
is-deeply proxy({a => 1}) »+» 1, {a => 2}, 'a hash';
is-deeply proxy([1, 2])».succ, [2, 3], 'a hyper method call';
is-deeply proxy({a => 1})».succ, {a => 2}, '... on a hash';
is-deeply ([Z+] proxy([1, 2]), proxy([3, 4])).List, (4, 6), 'the operands of [Z+]';

{
    my ($x, $y) = proxy([1, 2]);
    is-deeply ($x, $y), (1, 2), 'my ($x, $y) = ...';
    ($x, $y) = proxy([3, 4]);
    is-deeply ($x, $y), (3, 4), '($x, $y) = ...';
    my @a;
    @a[0, 1] = proxy([1, 2]);
    is-deeply @a, [1, 2], 'an array slice';
    my %h;
    %h<a b> = proxy([1, 2]);
    is-deeply %h, {a => 1, b => 2}, 'a hash slice';
    %h<c> = proxy([1, 2]);
    is-deeply %h<c>, $[1, 2], 'one element takes the whole list';
}

{
    my $stored;
    my $bound := Proxy.new(FETCH => { [1, 2] }, STORE => -> $, $v { $stored = $v });
    my @a;
    @a[0] := $bound;
    @a[0] = 5;
    is $stored, 5, 'a bound element keeps the Proxy';
    is-deeply $bound».succ, [2, 3], 'a variable bound to a Proxy';
    $bound = 6;
    is $stored, 6, '... keeps it too';
}
