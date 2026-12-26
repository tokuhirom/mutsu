use Test;

# A closure in a loop's body holds the container a `:=` alias of the body
# holds, so a later write to the aliased variable reaches it.

plan 11;

sub collect(&loop) {
    my @closures;
    loop(@closures);
    @closures.map({ $_() }).join(' ')
}

is collect(-> @c { for ^2 { my $v = 3; my $y := $v; @c.push({ $y }); $v = 9 } }),
    '9 9', 'an alias in a for loop';
is collect(-> @c { for ^2 { my $v = 3; my \y := $v; @c.push({ y }); $v = 9 } }),
    '9 9', 'a sigilless alias';
is collect(-> @c { for ^2 { my $v = 3; my $t := $v; my $y := $t; @c.push({ $y }); $v = 9 } }),
    '9 9', 'an alias of an alias';
is collect(-> @c { my $i = 0; while $i++ < 2 { my $v = $i; my $y := $v; @c.push({ $y }); $v += 10 } }),
    '11 12', 'each iteration has its own container';
is collect(-> @c { for 1, 2 -> $i { my $y := $i; @c.push({ $y }) } }),
    '1 2', 'an alias of the loop parameter';
is collect(-> @c { for ^2 { my $v = 3; given $v -> \y { @c.push({ y }); $v = 9 } } }),
    '9 9', 'given with a sigilless parameter';
is collect(-> @c { for ^2 { my $v = 3; if $v -> \y { @c.push({ y }); $v = 9 } } }),
    '9 9', 'if with a sigilless parameter';

# The parameter of a `while` loop.
is collect(-> @c { for ^2 { my $v = 3; while $v -> \y { @c.push({ y }); $v-- } } }),
    '0 0 0 0 0 0', 'while with a sigilless parameter in a loop';
is collect(-> @c { my $v = 3; while $v -> $y { @c.push({ $y }); $v-- } }),
    '3 2 1', 'while with a scalar parameter holds the value of its iteration';
is collect(-> @c { for ^2 { my $v = 2; while $v -> $y { @c.push({ $y }); $v-- } } }),
    '2 1 2 1', 'the same inside a loop';
is collect(-> @c { my $v = 1; until $v > 2 -> $y { @c.push({ $y }); $v++ } }),
    'False False', 'until passes its condition';
