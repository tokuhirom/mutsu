use Test;

# A block-first listop's argument list ends at a trailing comma before any
# terminator, `)` and `]` included (#20548).

plan 6;

is-deeply (map { $_ * 2 }, 1, 2, ), (2, 4), 'map with a trailing comma in parentheses';
is join(',', map { $_ * 2 }, 1 .. 3, ), '2,4,6', 'a range then a trailing comma in a call';
is-deeply (grep { $_ > 1 }, 1, 2, 3, ), (2, 3), 'grep with a trailing comma';
is-deeply [map { $_ }, 1, 2, ], [1, 2], 'a trailing comma before ]';
is-deeply (map { $_ }, 1, ), (1,), 'one argument and a trailing comma';
sub foo(&b, *@x) { @x }
is-deeply (foo { 1 }, 2, ), [2], 'a user listop with a block argument';
