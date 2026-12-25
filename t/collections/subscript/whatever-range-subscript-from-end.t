use Test;

# `*-2 .. *` as a subscript is a range from the second to last element to the
# end: the bare `*` endpoint is Inf, not a second parameter.

plan 21;

my @a = 1..6;
is-deeply @a[*-2 .. *], (5, 6), 'from the end, open';
is-deeply @a[*-2 ..^ *], (5, 6), 'an excluded open end';
is-deeply @a[*-3 ^.. *], (5, 6), 'an excluded start';
is-deeply @a[*-3 .. *-2], (4, 5), 'both from the end';
is-deeply @a[2 .. *], (3, 4, 5, 6), 'from the start, open';
is-deeply @a[2 .. *-2], (3, 4, 5), 'to a position from the end';
is-deeply (1..6)[*-2 .. *], (5, 6), 'of a Range';
is-deeply (1, 2, 3, 4)[*-2 .. *], (3, 4), 'of a List';

my &open = *-2 .. *;
my &both = *-3 .. *-1;
is &open.count, 1, 'a bare * is no parameter';
is &both.count, 2, 'two parameters';
is-deeply open(6), 4 .. Inf, 'the range called by hand';
is-deeply both(6, 9), 3 .. 8, 'two arguments';

my @b = 1..6;
@b[*-2 .. *] = <x y>;
is-deeply @b, [1, 2, 3, 4, 'x', 'y'], 'assignment to it';
@b[*-3 .. *-2] = <p q>;
is-deeply @b, [1, 2, 3, 'p', 'q', 'y'], 'assignment to a range with both ends from the end';
is-deeply @a[*-2 .. *]:exists, (True, True), ':exists';
is-deeply @a[*-2 .. *]:k, (4, 5), ':k';

my class L { has @.v; method AT-POS($i) { @!v[$i] }; method elems { @!v.elems }; method EXISTS-POS($i) { $i < @!v } }
is-deeply L.new(v => (1..5))[*-2 .. *], (4, 5), 'an object with AT-POS';
is "abcdef".comb[*-2 .. *].join, 'ef', 'of a method result';

# In the prefix `^*` the `*` is the operand, so it does prime.
is-deeply (^*)(3), 0 ..^ 3, '^* takes the end';
my &position = *-3 .. *-1;
is-deeply &position.POSITIONS(<a b c d>), 1 .. 3, '.POSITIONS with two parameters';
is-deeply (0 ..^ *), 0 ..^ Inf, '0 ..^ * is a Range';
