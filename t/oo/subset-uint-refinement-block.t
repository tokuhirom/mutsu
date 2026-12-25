use Test;

# `UInt.^refinement` is a block of one parameter, as `subset UInt of Int
# where { $_ >= 0 }` would have.

plan 5;

my &r = UInt.^refinement;
ok  r(3),  'accepts a natural number';
nok r(-1), 'rejects a negative one';
is &r.count, 1, 'takes one argument';
ok  0  ~~ &r, 'smartmatches';
nok -3 ~~ &r, 'and rejects by smartmatch';
