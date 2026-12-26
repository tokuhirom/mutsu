# The test and the `:as` of `.classify` / `.categorize` called once per element
# without a frame, and the elements a list literal takes from an array.
use Test;
plan 27;

my @rows = [<a 1>], [<b 2>], [<a 3>];
is-deeply @rows.classify({ $_[0] }).map({ .key => .value.elems }).sort.List,
    ('a' => 2, 'b' => 1), 'a block that subscripts its topic';
is-deeply @rows.classify({ .[0] }, as => { .[1].Str }).sort.map({ .key ~ .value.join('+') }).List,
    ('a1+3', 'b2'), 'an :as block';
is-deeply @rows.classify(-> $r { $r[0] }).keys.sort.List, <a b>, 'a pointy block';
is-deeply @rows.classify(-> @r { @r[0] }).keys.sort.List, <a b>, 'a pointy block with an array parameter';
is-deeply @rows.classify(-> ($k, $v) { $k }).keys.sort.List, <a b>, 'a pointy block that takes the row apart';

is-deeply (1..6).classify({ $_ %% 2 ?? 'even' !! 'odd' })<even>.List, (2, 4, 6), 'a Range';
is-deeply (1..6).classify(* % 3).map({ .key => .value.List }).sort.List,
    (0 => (3, 6), 1 => (1, 4), 2 => (2, 5)), 'a WhateverCode';
is-deeply <x yy zz>.classify(*.chars).map({ .key => .value.List }).sort.List,
    (1 => ('x',), 2 => <yy zz>), 'a method of a Whatever';

my $limit = 3;
is-deeply (1..5).classify({ $_ < $limit ?? 'low' !! 'high' })<low>.List, (1, 2), 'a captured variable';
my $seen = 0;
my %c = (1..5).classify({ $seen++; $_ %% 2 });
is $seen, 5, 'a captured variable written once per element';
is-deeply (1..5).classify({ $seen = $_ }).keys.map(*.Int).sort.List, (1, 2, 3, 4, 5),
    'the keys of a block that ends in an assignment are the values';

is-deeply (1..5).classify({ when 3 { 'three' }; default { 'other' } })
    .map({ .key => .value.List }).sort.List, ('other' => (1, 2, 4, 5), 'three' => (3,)), 'when and default';
is-deeply (1..3).classify({ [ $_ %% 2 ?? 'e' !! 'o', $_ ] })<o>.keys.sort.map(*.Int).List, (1, 3),
    'two levels';
is-deeply (1..4).categorize({ ($_ %% 2 ?? 'e' !! 'o', $_ > 2 ?? 'big' !! 'small') })
    .map({ .key => .value.List }).sort.List,
    ('big' => (3, 4), 'e' => (2, 4), 'o' => (1, 3), 'small' => (1, 2)), 'categorize';
is-deeply %(a => 1, b => 2, c => 1).classify({ .value }).map({ .key => .value.map(*.key).sort.List }).sort.List,
    (1 => <a c>, 2 => ('b',)), 'the pairs of a Hash';
is-deeply (1, 'a', 2.5, 'b').classify({ .^name }).keys.sort.List, <Int Rat Str>, 'mixed elements';
dies-ok { (1..3).classify({ die 'no' if $_ == 2; $_ }) }, 'an exception reaches the caller';
sub first-key(@l) { @l.classify({ return $_ if $_ > 1; $_ }); 'none' }
is first-key([1, 2, 3]), 2, 'a return in the test leaves the routine';
{
    $_ = 'outer';
    (1..3).classify({ $_ });
    is $_, 'outer', 'the topic of the caller is kept';
}
my %into;
(1..4).classify({ $_ %% 2 ?? 'e' !! 'o' }, :%into);
is-deeply %into<e>.List, (2, 4), ':into';

my @w = ['p', 1, 'x'], ['q', 2, 'y'];
my @r = do for @w -> $row { ($row[0], $row[1] + 1, $row[2]) };
is-deeply @r.map(*.List).List, (('p', 2, 'x'), ('q', 3, 'y')), 'lists of the elements of each row';
my @a = 1, 2, 3;
my $list = (@a[0], @a[2]);
@a[0] = 10;
is $list[0], 10, 'a list holds the container of an element';
$list[1] = 30;
is @a[2], 30, 'and writes through it';
$list = (@a[7], 1);
is @a.elems, 3, 'a position past the end grows nothing';
my Int @t = 1, 2;
my $typed = (@t[0], @t[1]);
dies-ok { $typed[0] = 'no' }, 'the container keeps the type of the array';

my $s = 'abcdef';
is $s.substr(2, *), 'cdef', 'a Whatever length takes the rest';
is ($s.substr(6, *), $s.substr(9, *) ~~ Failure).join('|'), '|True', 'at and past the end';
