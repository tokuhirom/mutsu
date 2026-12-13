use Test;

# A routine named like a loop-control word (`next`, `last`, `redo`) is called
# as a listop when it is in scope, its arguments on the same line or the
# next: Date::Calendars' `sub next($initial, &condition)`. Expected answers
# are rakudo 2026.11's.

plan 4;

{
    sub next($a, &b) { $a + b() }
    sub g { next
        1, { 3 } }
    is g(), 4, 'arguments on the following lines';
    is (next 2, { 5 }), 7, 'arguments on the same line';
}
{
    sub last(*@a) { @a.elems }
    is (last 1, 2, 3), 3, 'a `last` routine';
}
my @seen;
for 1..3 { next if $_ == 2; @seen.push: $_ }
is-deeply @seen, [1, 3], 'without such a routine `next` is loop control';
