# A `.map` block that ends in a subscript of its element hands out the
# element's container, whichever way the block runs.
use Test;

plan 22;

my @a = [1, 2], [3, 4];
is-deeply @a.map({ $_[0] }).List, (1, 3), 'the first of each';
is-deeply @a.map(*[1]).List, (2, 4), 'a WhateverCode';
is-deeply @a.map(-> $r { $r[1] }).List, (2, 4), 'a parameter';
is-deeply @a.map({ .[0] }).List, (1, 3), 'a topic subscript';
is @a.map({ $_[0] }).sum, 4, 'summed';
my @copy = @a.map({ $_[0] });
@copy[0] = 9;
is-deeply @a, [[1, 2], [3, 4]], 'an assigned copy is apart';
for @a.map({ $_[0] }) { $_++ }
is-deeply @a, [[2, 2], [4, 4]], 'a loop writes the elements';
$_++ for @a.map(*[1]);
is-deeply @a, [[2, 3], [4, 5]], 'through a WhateverCode';
my $seq = @a.map({ $_[0] }).cache;
@a[0][0] = 7;
is $seq[0], 7, 'the cached items are the containers';

my @h = { a => 1, b => 2 }, { a => 3 };
is-deeply @h.map({ $_<a> }).List, (1, 3), 'a hash element';
is-deeply @h.map(*<a>).List, (1, 3), 'a WhateverCode';
is-deeply @h.map({ $_<b> // 0 }).List, (2, 0), 'a missing key with a default';
nok @h.map({ $_<b> }).List[1].defined, 'a missing key';
nok @h[1]<b>:exists, 'is not created by reading it';
for @h.map({ $_<a> }) { $_ *= 10 }
is-deeply @h.map(*<a>).List, (10, 30), 'a loop writes hash elements';

my @l = (1, 2), (3, 4);
is-deeply @l.map({ $_[1] }).List, (2, 4), 'elements of a List';
dies-ok { for @l.map({ $_[1] }) { $_ = 0 } }, 'have no container';
is-deeply @a.map({ $_[5] // 'none' }).List, ('none', 'none'), 'past the end';
is @a[0].elems, 2, 'does not grow the array';

my $i = 1;
is-deeply @a.map({ $_[$i] }).List, (3, 5), 'a captured index';
is-deeply @a.map({ $_[0, 1] }).List, ((7, 3), (4, 5)), 'a slice';
my %look = 2 => 'two', 4 => 'four';
is-deeply (2, 4).map({ %look{$_} }).List, ('two', 'four'), 'an element of a captured hash';
