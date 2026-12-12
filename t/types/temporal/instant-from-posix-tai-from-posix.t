use v6;
use Test;

# `Rakudo::Internals.tai-from-posix(\posix, int $prefer-leap-second)` and the
# `Instant.from-posix($posix, $prefer-leap-second)` built on it (#21331).

plan 9;

is-deeply Rakudo::Internals.tai-from-posix(1000000000, 0), 1000000032,
    'an Int POSIX time gives an Int';
is-deeply Rakudo::Internals.tai-from-posix(1e9, 0), 1000000032e0,
    'a Num POSIX time gives a Num';
is-deeply Rakudo::Internals.tai-from-posix(1/3, 0), 31/3,
    'a Rat POSIX time gives a Rat';
is Rakudo::Internals.tai-from-posix(0, 0), 10, 'before 1972 the offset is 10';
is Rakudo::Internals.tai-from-posix(1483228799, 1), 1483228835,
    'the second before a leap second';
is Rakudo::Internals.tai-from-posix(1483228800, 0), 1483228837,
    'the second after a leap second, not preferring it';
is Rakudo::Internals.tai-from-posix(1483228800, 1), 1483228836,
    'the second after a leap second, preferring the leap second';
is Instant.from-posix(1483228800, True).tai, 1483228836,
    'Instant.from-posix prefers the leap second when asked';
is Instant.from-posix(1483228800).tai, 1483228837,
    '...and does not by default';
