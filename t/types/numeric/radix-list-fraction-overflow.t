use Test;

plan 6;

# A `:N[...]` radix list with a fractional part is a Rat while its reduced
# denominator fits 64 bits, and a Num past that (a FatRat under
# `$*RAT-OVERFLOW = FatRat`), as rakudo's division of the digits makes it.

isa-ok :10[1, '.', 5], Rat, 'a small fraction is a Rat';
isa-ok :18446744073709551615[1, '.', 1], Rat, 'a denominator of 2**64 - 1 still fits';
isa-ok :18446744073709551616[1, '.', 1], Num, 'a denominator past 64 bits is a Num';
isa-ok :4294967296[1, '.', 1, 1], Num, 'two fraction digits of a 32-bit base overflow';
isa-ok :10[1, '.', 5, |(0 xx 19)], Rat, 'the denominator is checked after reduction';

{
    my $*RAT-OVERFLOW = FatRat;
    isa-ok :18446744073709551616[1, '.', 1], FatRat, '$*RAT-OVERFLOW = FatRat upgrades instead';
}
