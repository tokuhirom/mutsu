use Test;

# `cmp` of two Pairs compares the keys, then the values; a Hash is the list of
# its Pairs beside a Hash or a list.

plan 37;

is-deeply (a => 2) cmp (a => 10), Less, 'values that are numbers';
is-deeply (a => 10) cmp (a => 9), More, 'and the other way';
is-deeply (a => 3) cmp (a => 10**40), Less, 'a big integer';
is-deeply (a => 1.5) cmp (a => 10), Less, 'a Rat beside an Int';
is-deeply (2 => 1) cmp (10 => 1), Less, 'keys that are numbers';
is-deeply (b => 1) cmp (a => 2), More, 'the key comes first';
is-deeply (a => 2) cmp (a => 2), Same, 'equal pairs';
is-deeply (a => "10") cmp (a => 9), Less, 'a string beside a number';
is-deeply (a => <10>) cmp (a => <9>), More, 'allomorphs';
is-deeply (a => (1, 2)) cmp (a => (1, 10)), Less, 'lists as values';
is-deeply (a => (b => 2)) cmp (a => (b => 10)), Less, 'a pair as the value';
is-deeply (a => v1.2) cmp (a => v1.10), Less, 'versions';
is-deeply ((a => 2),) cmp ((a => 10),), Less, 'pairs in lists';
is-deeply [a => 2, b => 3] cmp [a => 2, b => 20], Less, 'pairs in arrays';
is-deeply (a => 2) before (a => 10), True, 'before';
is-deeply (a => 2) after (a => 10), False, 'after';
is-deeply ((a => 2) max (a => 10)), (a => 10), 'infix max';
is-deeply ((a => 10) min (a => 9)), (a => 9), 'infix min';
is-deeply ((a => 10), (a => 9), (a => 2)).sort.map(*.value).List, (2, 9, 10), 'sort';

is-deeply {a => 2} cmp {a => 10}, Less, 'two hashes';
is-deeply {b => 1} cmp {a => 5}, More, 'by key';
is-deeply {a => 2} cmp {a => 2}, Same, 'equal hashes';
is-deeply {a => 2} cmp (a => 10,), Less, 'a hash beside a list';
is-deeply {a => 2} cmp (a => 10), More, 'a hash beside a pair is its string';
is-deeply {a => 2} cmp 5, More, 'and beside a number';
is-deeply Map.new((a => 2)) cmp Map.new((a => 10)), Less, 'maps';
is-deeply ({a => 2}, 1) cmp ({a => 10}, 1), Less, 'hashes in lists';
is-deeply ({a => 10}, {a => 2}).sort.map(*<a>).List, (2, 10), 'sort of hashes';
is-deeply max({a => 10}, {a => 2}), {a => 10}, 'max of hashes';
is-deeply (a => {b => 2}) cmp (a => {b => 10}), Less, 'a hash as the value';
is-deeply %(a => 10) cmp %(a => 9), More, 'the other way';

# The order the entries were stored in does not count.
is-deeply {a => 1, b => 2} cmp {b => 2, a => 1}, Same, 'equal hashes built in another order';
is-deeply set(<a b c>) cmp set(<c b a>), Same, 'and equal sets';
is-deeply $({a => 1}) cmp $({a => 2}), Less, 'itemized hashes';
is-deeply $({a => 1}) cmp (a => 2,), Less, 'an itemized hash beside a list';
is-deeply bag(2) cmp bag(10), Less, 'bags';
is-deeply (set(10), set(9)).sort.map(*.keys.head).List, (9, 10), 'sort of sets';
