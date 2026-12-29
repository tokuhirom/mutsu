use Test;

# A sigilless name in a list declaration that binds is the value itself.

plan 9;

my (\a, $b) := [1, 2], [3, 4];
is a.raku, '[1, 2]', 'an array is not itemized';
is-deeply (gather { .take for a }).List, (1, 2), '... and `for` reads its elements';
is $b.raku, '$[3, 4]', 'a `$` variable next to it is one item';
my (\c, $d) := (3, 4), 5;
is-deeply (gather { .take for c }).List, (3, 4), 'a List';
my (\e, *@rest) := (1, 2), 3, 4;
is-deeply (gather { .take for e }).List, (1, 2), 'before a slurpy array';
my (\h, \i) := {x => 1}, 5;
is-deeply (gather { .take for h }).List, (x => 1,), 'a hash';
my @source = 1, 2;
my (\s, $) := @source, 5;
s.push(3);
is-deeply @source, [1, 2, 3], 'an array variable';
is s.map({ $_ }).elems, 3, '... is read by its elements';
my $item = [1, 2];
my (\j, $) := $item, 5;
is (gather { .take for j }).elems, 1, 'a `$` variable stays one item';
