use Test;

# Numbers past 64 bits, and the type a numeric operation answers (#23502).

plan 11;

subtest 'sqrt of a big Int' => {
    is-deeply sqrt(2**64), 4294967296e0, 'sqrt(2**64)';
    is-deeply (2**64).sqrt, 4294967296e0, '(2**64).sqrt';
    is (10**400).sqrt, Inf, 'an Int past the range of Num';
    is-deeply sqrt(-(2**64)).isNaN, True, 'a negative one is NaN';
    is-deeply sqrt(True), 1e0, 'sqrt(True)';
}

subtest 'Int.new is .Int of its argument' => {
    is-deeply Int.new(2**80), 2**80, 'a big Int';
    is-deeply Int.new(1e30), 1e30.Int, 'a big Num';
    is-deeply Int.new("2" x 30), ("2" x 30).Int, 'a long digit string';
    is-deeply Int.new("0x1F"), 31, 'a radix string';
    is-deeply Int.new("42".IO), 42, 'an IO::Path';
    is-deeply Int.new(Duration.new(3)), 3, 'a Duration';
    is-deeply Int.new(class { method Int { 7 } }.new), 7, "an object's own .Int";
    dies-ok { Int.new(NaN) }, 'NaN';
    dies-ok { Int.new("abc") }, 'a string that is no number';
}

subtest 'a subclass of Int boxes .Int of its argument' => {
    my class MyInt is Int { method next { self + 1 } }
    is MyInt.new(2**70), 2**70, 'a big Int';
    is-deeply MyInt.new(2**70).next, 2**70 + 1, 'and computes with it';
    is-deeply MyInt.new("0x10").next, 17, 'a radix string';
    is-deeply MyInt.new(3.7).next, 4, 'a Rat';
    is-deeply MyInt.new.next, 1, 'no argument';
    dies-ok { MyInt.new("abc") }, 'a string that is no number';
}

subtest 'an Int to the power of a Num is a Num' => {
    is-deeply 3 ** 2e0, 9e0, '**';
    is-deeply 0 ** 0e0, 1e0, '0 ** 0e0';
    is-deeply 2 ** -1e0, 0.5e0, 'a negative exponent';
    is-deeply 0 ** -1e0, Inf, '0 to a negative exponent';
    my $x = 3;
    $x **= 2e0;
    is-deeply $x, 9e0, '**=';
    is-deeply ([**] 3, 2e0), 9e0, '[**]';
    is-deeply ((2, 3) >>**>> 2e0).List, (4e0, 9e0), 'hyper';
}

subtest 'superscript exponents past 64 bits' => {
    is-deeply 1⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹⁹, 1, 'the program compiles and answers';
    is-deeply 2⁹⁹, 2**99, 'an ordinary one';
    is-deeply 3⁻², 1/9, 'a negative one';
}

subtest 'narrow of a big Num' => {
    is-deeply 2e20.narrow, 200000000000000000000, 'Num';
    is-deeply -1e19.narrow, -10000000000000000000, 'negative Num';
    is-deeply (1e20+0i).narrow, 100000000000000000000, 'Complex';
    is-deeply 2.5e0.narrow, 2.5e0, 'a fraction stays';
}

subtest 'rationals made from the smallest 64-bit Int' => {
    my $min = -9223372036854775808;
    is-deeply Rat.new($min, -1).nude, (9223372036854775808, 1), 'its negation';
    is-deeply Rat.new(1, $min).nude, (-1, 9223372036854775808), 'as a denominator';
    is-deeply Rat.new($min, 2).nude, (-4611686018427387904, 1), 'reduced';
    lives-ok { FatRat.new($min, 31) ** -1 }, 'as the base of a negative power';
}

subtest 'polymod of a Rat, and with Num divisors' => {
    is-deeply 17.5.polymod(1.25e0, 2).map(*.Int).List, (0, 0, 7), 'a Rat by a Num';
    is-deeply 7.polymod(1e0).List, (7,), 'a divisor equal to 1 stops';
    is-deeply (7/2).polymod(1e0).List, (3.5,), 'for a Rat as well';
    is-deeply 120.polymod(10).List, (0, 12), 'plain Ints';
}

subtest 'log with a Complex operand' => {
    is-deeply log(8+0i, 2), 3+0i, 'log(Complex, Int)';
    is-approx log(-8+0i, 2), 3+4.532360141827194i, 'of a negative real part';
    is-approx log(2, -1+0i), 0-0.2206356001526516i, 'a Complex base';
    is-approx log(3+4i, 2), 2.321928094887362+1.3378042124509761i, 'a general one';
    my class C is Cool { method Numeric { <1+0i> } }
    is-deeply C.new.log(2), 0+0i, 'an object whose number is Complex';
    is-deeply sqrt(C.new), 1+0i, 'sqrt of that object';
}

subtest '=~= of Complex numbers' => {
    is-deeply 41+1e-14i =~= 41, True, 'an imaginary part negligible beside the real one';
    is-deeply 1+1e-16i =~= 1+2e-16i, True, 'on both sides';
    is-deeply 1e10+1e-4i =~= 1e10+0i, False, 'one that is not negligible';
    is-deeply 1+1e-10i =~= 1+2e-10i, False, 'two that differ';
    is-deeply 1+1i =~= 1+1i, True, 'equal numbers';
    is-deeply NaN+0i =~= NaN, False, 'NaN';
}

subtest 'postfix i, and the truth of a Rational type' => {
    is-deeply "3"\i, 0+3i, 'a numeric string';
    is-deeply (2**70)\i, Complex.new(0e0, (2**70).Num), 'a big Int';
    throws-like { "x"\i }, X::Str::Numeric, 'a string that is no number';
    my class Custom does Rational[Int, Int] { }
    is-deeply ?Custom, False, 'the type object is False';
    is-deeply ?Custom.new(1, 2), True, 'a nonzero one is True';
    is-deeply ?Custom.new(0, 2), False, 'a zero is False';
}
