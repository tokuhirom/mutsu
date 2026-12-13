use Test;

# A `;` (or `;;`) between the elements of a grouped declaration separates
# them like a `,`, as in a signature: Date::Calendars' t/99-megatest
# declares `my (..., $akan-stem; Int() $coptic-year, ...) = @components`.
# Expected answers are rakudo 2026.11's.

plan 3;

my ($a, $b; $c) = 1, 2, 3;
is-deeply ($a, $b, $c), (1, 2, 3), 'a `;` separates two elements';

my (Int() $d, $e; Int() $f) = '4', 5, '6';
is $d + $f, 10, 'typed coercion elements around a `;`';

my ($g;; $h) = 7, 8;
is-deeply ($g, $h), (7, 8), 'a `;;` separates too';
