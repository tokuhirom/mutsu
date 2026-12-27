use Test;

# Large and zero-denominator Rationals, and Unicode properties (#25042). Every
# expectation is what Rakudo answers.

sub dies-with(&code, $text, $name) {
    my $said = do { my $r = code(); $r ~~ Failure ?? $r.exception.message !! "lived" };
    CATCH { default { is .message, $text, $name; return } }
    is $said, $text, $name;
}

subtest 'numbers' => {
    is (10**30/3).FatRat.raku, (10**30/3).FatRat.raku.EVAL.raku, 'a large FatRat reads back';
    like (10**30/3).FatRat.raku, /^ 'FatRat.new(' \d+ ', 3)' $/, 'a large FatRat names its class';
    is 1e20.WHICH, 'Num|1e+20', 'Num.WHICH';
    is <1e3>.abs.^name, 'Num', 'abs of a NumStr is a Num';
    is <1.5>.abs.^name, 'RatStr', 'abs of a positive RatStr is itself';
    is <5>.abs.^name, 'Int', 'abs of an IntStr is an Int';
}

subtest 'a Rational with a zero denominator' => {
    my $text = 'Attempt to divide 1 by zero when coercing Rational to Str';
    dies-with { (1/0).chars }, $text, '.chars';
    dies-with { (1/0).uc }, $text, '.uc';
    dies-with { (1/0).words }, $text, '.words';
    dies-with { (1/0).ord }, $text, '.ord';
    dies-with { (1/0).fmt }, $text, '.fmt';
    dies-with { (1, 1/0).fmt('%s') }, $text, '.fmt of a list';
    dies-with { 'x' x 1/0 }, 'Attempt to divide by zero when calling .Int on Rational', 'infix x';
    ok (0/0) ~~ NaN, '0/0 matches NaN';
    isa-ok (1/0).Order, Failure, '.Order is the Failure of .Int';
    is (1/0).floor.exception.details, 'when calling .floor on Rational', '.floor names itself';
    is (1/0).truncate.exception.details, 'when calling .floor on Rational', '.truncate is .floor';
    is (-1/0).truncate.exception.details, 'when calling .ceiling on Rational', '... or .ceiling';
}

subtest 'uniprop' => {
    is-deeply "\x[301]".uniprop('ccc'), '230', 'ccc is the number, not a class name';
    is "\x[FFFF]".uniprop('bc'), 'BN', 'a noncharacter is BN';
}

done-testing;
