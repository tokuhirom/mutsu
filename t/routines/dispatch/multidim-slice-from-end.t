use Test;

# A list of a multi-dimensional subscript may count from the end of the level
# it selects from (`@a[0, *-1; 0]`), as a lone `*-1` does.
plan 9;

my @a = [1, 2], [3, 4];
is-deeply @a[0, *-1; 0], (1, 3), 'in the first dimension';
is-deeply @a[0; *-1, 0], (2, 1), 'in the last dimension';
is-deeply @a[*; *-1, 0], (2, 1, 4, 3), 'below a *';
is-deeply @a[*-1, *-2; *-1, *-2], (4, 3, 2, 1), 'in both';
is-deeply @a[0, *-1; 0]:exists, (True, True), 'with :exists';

my @rows = [1, 2, 3], [4], [5, 6];
is-deeply @rows[0, *-1; *-1, 0], (3, 1, 6, 5), 'each row counts from its own end';

my @flat = 1 .. 5;
is-deeply @flat[*-1, 0; 0], (5, 1), 'on elements that are no lists';

@a[0, *-1; *-1] = 8, 9;
is-deeply @a, [[1, 8], [3, 9]], 'and in an assignment';
is-deeply @a[1, 0; 1], (9, 8), 'plain indexes are as before';
