# Class variables of a repeated declaration start anew

A `my class` in a loop or a routine kept the values of its class attributes
(`my $.count = 0`, `my @.list`) from the round before, so `for 1..2 { my class
C { my $.n = 0 }; ... }` counted on. They now get their initial value each time
the declaration is reached, as in Rakudo, while the class stays one type.

A package variable set from outside (`$C::x = 5`) no longer becomes the value
of the class body's own `my $x` in the next round
([#24374](https://github.com/tokuhirom/mutsu/issues/24374)).
