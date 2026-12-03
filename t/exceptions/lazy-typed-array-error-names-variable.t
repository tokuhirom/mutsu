use Test;

plan 4;

# An element a typed array's lazy tail hands it is type-checked as it is
# reified, and the failure names the array's variable, as rakudo's container
# descriptor does (#20160). Each message below is rakudo 2026.11's.

throws-like { my Str @s = lazy gather { take 1 }; @s[0] },
    X::TypeCheck::Assignment,
    message => 'Type check failed for an element of @s; expected Str but got Int (1)',
    'a lazy gather element names the array';

throws-like { my Str @r = 1..*; @r[0] },
    X::TypeCheck::Assignment,
    message => 'Type check failed for an element of @r; expected Str but got Int (1)',
    'an unbounded range element names the array';

throws-like { my Int @u = lazy 1, 'x'; @u[1] },
    X::TypeCheck::Assignment,
    message => 'Type check failed for an element of @u; expected Int but got Str ("x")',
    'a later element names the array too';

my Int @t = 1..*;
is @t[2], 3, 'an element of the right type reads as usual';
