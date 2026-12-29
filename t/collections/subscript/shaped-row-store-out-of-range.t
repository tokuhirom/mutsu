use Test;

# A chained subscript cannot leave a dimension of a set length.

plan 5;

my @a[2;2];
throws-like { @a[1][7] = 4 }, Exception,
    message => /'Index 7 for dimension 2 out of range (must be 0..1)'/, 'past a row';
is @a[1].elems, 2, '... which stays as long as it was';

my @j[2;*];
@j[1].push(4);
throws-like { @j[2].push(4) }, Exception,
    message => /'Index 2 for dimension 1 out of range (must be 0..1)'/, 'push to a row past the end';
throws-like { @j[2][0] = 1 }, Exception,
    message => /'Index 2 for dimension 1 out of range (must be 0..1)'/, 'a store to one';
is @j[1].elems, 1, 'a row of `*` grows';
