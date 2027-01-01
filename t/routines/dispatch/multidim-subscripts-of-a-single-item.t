use Test;

# `[i;j]` on a value that is no list reads it as a list of one (#25578).

plan 27;

my %h = a => 1;
ok %h[0;0]:exists, ':exists of a hash';
nok %h[0;1]:exists, '... past its one item';
is-deeply (%h[0;0]:k), (0, 0), ':k of a hash';
is-deeply (%h[0;0]:v), %h, ':v';
is (%h[0;0]:p).key, (0, 0), ':p';
is (%h[0;0]:kv).elems, 2, ':kv';
is-deeply (%h[0;0]:!k), %h, ':!k';

ok 5[0;0]:exists, ':exists of a number';
nok 5[0;1]:exists, '... past its one item';
is-deeply (5[0;0;0]:k), (0, 0, 0), ':k with three dimensions';
is (5[0;0]:v), 5, ':v';
is-deeply (5[0;1]:k), (), ':k past the one item';

my $pair = a => 1;
is-deeply $pair[0;0], $pair, 'a pair is read as a list of one';
ok $pair[0;0]:exists, '... and exists';

class Thing { }
my $thing = Thing.new;
ok $thing[0;0] === $thing, 'an object is a list of one';
ok $thing[0;0]:exists, '... and exists';

my @a = [1, 2], [3, 4];
my $no = 0;
is (@a[0;0]:k($no)), 1, ':k with a false condition answers the value';
is-deeply (@a[0;0]:k(!$no)), (0, 0), '... with a true one the indices';
ok @a[1;1]:exists, ':exists of an array';
nok @a[1;2]:exists, '... past its row';

throws-like { %h[0;0]:delete }, Exception, message => 'Can not remove elements from a Hash',
    ':delete from a hash';
is %h.elems, 1, '... which keeps its pair';
throws-like { 5[0;0]:delete }, Exception, message => 'Can not remove elements from a Int',
    ':delete from a number';
my @flat = 1, 2;
throws-like { @flat[0;0]:delete }, Exception, message => 'Can not remove elements from a Int',
    ':delete from an element that is no list';
is @a[0;1]:delete, 2, ':delete from a row';
is-deeply @a, [[1], [3, 4]], '... takes it out';

class Rows { method DELETE-POS($i, $j) { "$i/$j" } }
is Rows.new[0;1]:delete, '0/1', ':delete asks the own DELETE-POS';
