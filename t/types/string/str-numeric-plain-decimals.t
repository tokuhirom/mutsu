use Test;

# Plain decimal texts have a short way to their number; it must give the same
# value and type as the literal.
plan 24;

sub is-number(Str $text, Real $expected) {
    my $got = $text.Numeric;
    subtest "'$text'", {
        plan 2;
        is $got.^name, $expected.^name, 'type';
        ok $got == $expected, 'value';
    }
}

is-number '3.976371176641209e1',  3.976371176641209e1;
is-number '-1.5E-3',              -1.5e-3;
is-number '+1e+5',                1e5;
is-number '.5e1',                 5e0;
is-number '6.219380797826468',    6.219380797826468;
is-number '1.2345678901234567',   1.2345678901234567;
is-number '9223372036854775807',  9223372036854775807;
is-number '9223372036854775808',  9223372036854775808;
is-number '-9223372036854775809', -9223372036854775809;
is-number '12345678901234567890.5', 12345678901234567890.5;
is-number '9' x 40,               10 ** 40 - 1;
is-number ' 42 ',                 42;
is-number '1_000.5',              1000.5;
is-number '1e400',                Inf;

is '-0e0'.Numeric.raku, '-0e0', 'a negative zero keeps its sign';
is '0.10'.Numeric.nude, (1, 10), 'a fraction is reduced';
is '0.12345678901234567890'.Numeric.nude, (1234567890123456789, 10000000000000000000),
    'a fraction past 18 digits is reduced';

for '1.', '1.e3', '1e', '1e+', '1e3x', '1.2.3', '-' -> $text {
    my $failure = $text.Numeric;
    ok $failure ~~ Failure && $failure.exception ~~ X::Str::Numeric, "'$text' is no number";
}
