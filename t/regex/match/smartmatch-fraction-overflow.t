use Test;

# `~~` between a fraction and a number compares exactly, however large the
# cross products are.

plan 7;

nok 4611686018427387904 ~~ <-4611686018427387904/3>, 'Int against a fraction';
nok <-4611686018427387904/3> ~~ 4611686018427387904, 'a fraction against an Int';
nok <1/3> ~~ 9223372036854775807, 'a product beyond 64 bits';
nok <-2735334769697/69602739> ~~ <2/49189119>, 'two fractions';
nok 4611686018427387904 ~~ any(<-4611686018427387904/3>, 1), 'inside a Junction';
ok <4/2> ~~ 2, 'a fraction equal to an Int';
ok <2/6> ~~ <1/3>, 'equal fractions';
