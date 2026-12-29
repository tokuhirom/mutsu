use Test;

# `%h<a> ~~ -> $x is rw { ... }` calls the block with the element's container.

plan 5;

my %h;
%h<a> ~~ -> $x is rw { $x = 3 };
is-deeply %h, %(a => 3), 'a missing element is created';
%h<b><c> ~~ -> $x is rw { $x = 4 };
is %h<b><c>, 4, 'a nested one too';
my @a = 1, 2;
@a[1] ~~ <-> $x { $x++ };
is-deeply @a, [1, 3], 'an element of an array';
ok (@a[0] ~~ -> $x is rw { $x == 1 }), 'the match is the truth of the answer';
nok (@a[0] ~~ -> $x is rw { $x == 2 }), '... false too';
