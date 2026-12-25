use Test;

# Two ranges are `eqv` when their endpoints and exclusions are, however the
# open end was written.

plan 15;

ok (0 ..^ *) eqv (0 ..^ Inf), '0 ..^ * and 0 ..^ Inf';
ok (0 ^.. *) eqv (0 ^.. *), 'a range is eqv to its twin';
ok (0 ^..^ Inf) eqv (0 ^..^ *), 'both ends excluded';
ok (0 ^.. *) eqv (0 ^.. Inf), 'the start excluded';
ok (-Inf .. 0) eqv (* .. 0), 'an open start';
ok (* .. *) eqv (-Inf .. Inf), 'both ends open';
ok (^Inf) eqv (0 ..^ *), '^Inf';
ok (1 .. *) eqv (1 .. Inf), 'none excluded';
ok ("a" .. "c") eqv ("a" .. "c"), 'strings';
ok (1.5 .. 2.5) eqv (1.5 .. 2.5), 'Rats';
nok (1 .. 2) eqv (1.0 .. 2.0), 'endpoints of another type';
nok (1 ..^ 3) eqv (1 .. 2), 'the same elements, another range';
nok (1 .. *) eqv (1 ^.. *), 'another exclusion';
nok (1 .. 2) eqv (1, 2), 'a List of the elements';
is-deeply [0 ..^ *, 1], [0 ..^ Inf, 1], 'inside an Array';
