use Test;

# A sub that is declared in another scope does not change what a call of the
# core routine of its name is handed.

plan 20;

{
    sub first($a, $b) { 'inner' }
    sub grep($a, $b) { 'inner' }
    sub map($a, $b) { 'inner' }
    sub reduce($a, $b) { 'inner' }
    sub produce($a, $b) { 'inner' }
    sub classify($a, $b) { 'inner' }
    sub categorize($a, $b) { 'inner' }
    sub deepmap($a, $b) { 'inner' }
    sub duckmap($a, $b) { 'inner' }
    sub nodemap($a, $b) { 'inner' }
    sub max($a, $b) { 'inner' }
    sub sort($a, $b) { 'inner' }
    sub cross($a, $b) { 'inner' }
    sub zip($a, $b) { 'inner' }
    sub roundrobin($a, $b) { 'inner' }
    sub item($a, $b) { 'inner' }
    sub list($a, $b) { 'inner' }
    sub val($a, $b) { 'inner' }
    is reduce(1, 2), 'inner', 'the inner sub is called where it is declared';
}

my @a = 3, 1, 2;
my &is-there = &defined;
my &plus = &[+];

is first(&is-there, @a), 3, 'first';
is-deeply grep(&is-there, @a).List, (3, 1, 2), 'grep';
is-deeply map(&is-there, @a).List, (True, True, True), 'map';
is reduce(&plus, @a), 6, 'reduce over an array';
is reduce(&[+], 1, 2, 3), 6, 'reduce with an operator';
is-deeply produce(&plus, 1, 2, 3).List, (1, 3, 6), 'produce';
is-deeply classify(&is-there, 1, 2).keys.List, (True,), 'classify';
is-deeply categorize(&is-there, 1, 2).keys.List, (True,), 'categorize';
is-deeply deepmap(&is-there, @a), [True, True, True], 'deepmap';
is-deeply duckmap(&is-there, @a), [True, True, True], 'duckmap';
is-deeply nodemap(&is-there, @a).List, (True, True, True), 'nodemap';
is max(@a), 3, 'max';
is-deeply sort(@a).List, (1, 2, 3), 'sort';
is cross(@a, @a, :with(&plus)).elems, 9, 'cross with an operator';
my $l = (1, 2);
is zip($l, @a).elems, 1, 'zip reads a scalar as one item';
is roundrobin(@a, @a).elems, 3, 'roundrobin';
is item(@a).raku, '$[3, 1, 2]', 'item';
is list(@a, 2).raku, '([3, 1, 2], 2)', 'list';
my $text = '3';
is val($text).raku, 'IntStr.new(3, "3")', 'val';
