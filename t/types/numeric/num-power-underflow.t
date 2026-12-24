use Test;

# A Num power that rounds to zero is a soft X::Numeric::Underflow (#23510).

plan 14;

sub underflows($value, $what) {
    subtest $what => {
        plan 2;
        isa-ok $value, Failure;
        isa-ok $value.exception, X::Numeric::Underflow;
        $value.so;
    }
}

underflows 1e-200 ** 2e0, 'Num ** Num';
underflows 5e-324 ** 2, 'Num ** Int';
underflows 10e0 ** -400, 'a negative Int exponent';
underflows 10 ** -400e0, 'Int ** Num';
underflows (1 / 10) ** 400e0, 'Rat ** Num';
underflows (-0.5e0) ** 2001e0, 'a negative base';
underflows ([**] 1e-200, 2e0), 'in a reduction';
underflows infix:<**>(1e-200, 2e0), 'called by name';

is 0e0 ** 5e0, 0, 'a zero base stays zero';
is 0.5e0 ** Inf, 0, 'so does an infinite exponent';
is 2e0 ** -Inf, 0, 'and a negative one';
is 5e-324 ** 1e0, 5e-324, 'the smallest Num is no underflow';
ok 1e-160 ** 2e0 > 0, 'nor is a subnormal result';
throws-like { my num $n = 1e-200; $n **= 2e0 }, Exception, 'a native num refuses the Failure';
