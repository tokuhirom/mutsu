# Big Rat and FatRat `+ - * /` reduce on the operands, not the result

Adding two fractions used to form `a·d + c·b` over `b·d` and divide out their gcd, a gcd of
the two largest numbers in the sum. Because every Rat, FatRat and Int is already in lowest
terms, the common factor can only come from where the operands meet. So the four operations now
take the gcd there instead (Knuth 4.5.1, after Henrici):

- a sum takes the gcd of the two denominators, then of the new numerator with that gcd;
- a product takes each numerator against the other operand's denominator.

Coprime denominators need no second gcd at all. The result is the same fraction. Raku++'s
`pi` kernel (`$*RAT-OVERFLOW = FatRat`, 1000 digits) runs 650M -> 362M instructions, and
about 63 -> 48 ms of wall time, against 150 ms for rakupp 5.12.
