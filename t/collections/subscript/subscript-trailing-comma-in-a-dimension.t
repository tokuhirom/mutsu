use Test;

plan 12;

# A trailing comma makes a list of a dimension, as in `@a[0,]`.
my @m = [1, 2], [3, 4];
is-deeply @m[0,;1], (2,), 'in the first dimension';
is-deeply @m[0;1,], (2,), 'in the last dimension';
is-deeply @m[0,;1,], (2,), 'in both';
is-deeply @m[0;1], 2, 'no comma, no list';
is-deeply @m[0,;0,1], (1, 2), 'beside a list';
is-deeply @m[0;1,]:exists, (True,), 'with an adverb';

# A list infix behind `lazy` or `eager` takes the whole list.
my @a = 5, 6, 7, 8;
is-deeply @a[eager 0, 1 X+ 2], (7, 8), 'eager 0, 1 X+ 2';
is-deeply @a[lazy 0, 1 X+ 2].List, (7, 8), 'lazy 0, 1 X+ 2';
is-deeply (eager 0, 1 Z+ 2, 3), (2, 4), 'eager 0, 1 Z+ 2, 3';
is-deeply (eager 1, 2, 3), (1, 2, 3), 'a plain list';

my $t = Str;
throws-like { array[$t] }, X::AdHoc, message => /'native type, not Str'/, 'array of a type that is not native';
is array[int].new(1, 2).elems, 2, 'array[int]';
