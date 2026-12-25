use v6;
use Test;

plan 63;

# Every element, and lists of positions.
is-deeply (1..3)[*], (1, 2, 3), '[*] of a Range is every element';
is-deeply (1..0)[*], (), '[*] of an empty Range';
is-deeply ('b'..'d')[*], ('b', 'c', 'd'), '[*] of a string Range';
is-deeply (1.5..3)[*], (1.5, 2.5), '[*] of a Rat Range';
is-deeply (1..3)[**].List, (1, 2, 3), '[**] of a Range';
is-deeply (1..5)[*-1, 0], (5, 1), 'a computed position in a list of positions';
is-deeply (1..5)[1.5, 0], (2, 1), 'a fractional position truncates';
is-deeply (1..5)["1", 2], (2, 3), 'a string position';
is-deeply (1..5)[1..2, 0], ((2, 3), 1), 'a range among the positions';
is-deeply (1..5)[(1, 2), 0], ((2, 3), 1), 'a list among the positions';
is-deeply (1..5)[1, 9], (2, Nil), 'Nil past the end';
is-deeply ('a'..'c')[1, *-1], ('b', 'c'), 'positions of a string Range';
is-deeply (1.5..4)[1, *-1], (2.5, 3.5), 'positions of a Rat Range';
is-deeply (1^..5)[0, *-1], (2, 5), 'positions of a Range without its first end';
is-deeply (1..Inf)[1, 5], (2, 6), 'positions of an endless Range';

# Ranges of positions.
is-deeply (1..3)[0..5], (1, 2, 3, Nil, Nil, Nil), 'a range of positions past the end';
is-deeply (1..3)[5..6], (Nil, Nil), 'a range of positions after the end';
is-deeply (1..3)[0^..4], (2, 3, Nil, Nil), 'a range of positions without its first end';
is-deeply (1..3)[1..*], (2, 3), 'an open range of positions stops at the end';
is-deeply (1..3)[*-2..*], (2, 3), 'an open computed range of positions';
is-deeply (1..3)[*-3..*-1], (1, 2, 3), 'a computed range of positions';
is-deeply (1..0)[0..1], (Nil, Nil), 'a range of positions in an empty Range';
is-deeply (1.5..3)[0..3], (1.5, 2.5, Nil, Nil), 'a range of positions in a Rat Range';

# .end
is (2..5).end, 3, '.end';
is (1^..^5).end, 2, '.end without the ends';
is (1..0).end, -1, '.end of an empty Range';
is ('a'..'d').end, 3, '.end of a string Range';
is (0.5..3).end, 2, '.end of a Rat Range';
throws-like { (1..Inf).end.Str }, X::Cannot::Lazy, '.end of an endless Range';
my class R is Range { }
is R.new(1, 4).end, 3, '.end of a subclass of Range';

# A position before the first element.
my @a = 1, 2, 3;
my $minus = -1;
throws-like { @a[$minus, 0].gist }, X::OutOfRange, 'an Array slice refuses a negative position';
throws-like { @a[0, *-5].gist }, X::OutOfRange, 'a computed one refuses at once';
throws-like { (1, 2)[$minus, 0].gist }, X::OutOfRange, 'a List refuses at once';
throws-like { (1..3)[$minus, 0].gist }, X::OutOfRange, 'a Range too';
throws-like { (1..3)[$minus..1].gist }, X::OutOfRange, 'a range of positions from -1';
throws-like { @a[*-5..*-1].gist }, X::OutOfRange, message => /'-2'/,
    'a computed range from before the first element';
throws-like { (1..3)[*-5..*-1].gist }, X::OutOfRange, message => /'-2'/, '... of a Range';
throws-like { "abc".comb[*-1, *-5].gist }, X::OutOfRange, '... of a Seq';
is-deeply @a[*-1..*-3], (), 'an empty computed range is an empty slice';
is-deeply @a[1, *-1], (2, 3), 'a computed position in range';
is-deeply @a["1", 0], (2, 1), 'a string position in an Array slice';

# A closure that answers several positions reads each one.
is-deeply @a[{0, 7}], (1, Any), 'a list from a block keeps places past the end';
is-deeply @a[*-2..5], (2, 3, Any, Any, Any), 'a range from a WhateverCode does too';
is-deeply (1, 2, 3)[*-2..5], (2, 3, Nil, Nil, Nil), '... in a List';
is-deeply "abc".comb[*-1..*+1], ('c', Nil, Nil), '... in a Seq';
is-deeply @a[*-2..*], (2, 3), 'an open range from a WhateverCode stops at the end';

# A bare * beside a WhateverCode is the open end of the range.
is-deeply (*-1..*)(5), 4..Inf, '(*-1..*) has one parameter';
is-deeply (*..*-1)(5), -Inf..4, '(*..*-1) too';
my &two = *-3..*-1;
is &two.arity, 2, '(*-3..*-1) has two';
is-deeply (*-3..*-1)(5, 9), 2..8, '... which are bound in order';
is-deeply @a[0, *-1..*], (1, (3,)), 'an open range among the positions';
is-deeply (*+1..*+2, 0)[0](1, 2), 2..4, 'each * is a parameter of its own';

# An open start is -Inf.
ok (*..4) eqv (-Inf..4), '*..4 eqv -Inf..4';
ok (*..*) eqv (-Inf..Inf), '*..* eqv -Inf..Inf';

# A string end after a bare * stays a string.
is-deeply (* .. "5").max, "5", 'the end of *.."5" is a string';
is (* .. "5").min, -Inf, '... and its start is -Inf';
ok 42 ~~ * .. "5", '... which is compared as a string';
ok 'b' ~~ * .. 'c', 'a string before the end is in *.."c"';
nok 'd' ~~ * .. 'c', '... and one after it is not';
nok 'c' ~~ * ..^ 'c', '... nor an excluded end';

# An excluded open end is as open as an included one.
is-deeply (^3)[0 ..^ Inf], (0, 1, 2), 'a slice up to an excluded Inf stops at the end';
is-deeply (^3)[1 ..^ *], (1, 2), '... and up to an excluded *';
is-deeply (^3)[0 ^..^ Inf], (1, 2), '... also from an excluded start';
