use MONKEY;
use Test;
# `bless` of a number or a pair with its components (#26227).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my $r = Rat.bless(numerator => 3, denominator => 2); say $r == 1.5; say $r.numerator; say $r.denominator｣,
    Q｢my $r = Rat.bless(numerator => 3, denominator => 2); say $r + 1; say $r.nude.raku｣,
    Q｢my $c = Complex.bless(re => 1e0, im => 2e0); say $c｣,
    Q｢my $c = Complex.bless(re => 1e0, im => 2e0); say $c.re; say $c.im｣,
    Q｢my class R is Rat { }; my $r = R.bless(numerator => 3, denominator => 2); say $r.numerator; say $r.^name｣,
    Q｢my class R is Rat { has $.x }; my $r = R.bless(numerator => 3, denominator => 2, x => 5); say $r.numerator; say $r.x｣,
    Q｢my $p = Pair.bless(key => 1, value => 2); say $p｣,
    Q｢my $r = Rat.bless(numerator => 3, denominator => 2); say $r.^name; say $r.WHAT; say $r ~~ Rat; say $r.defined; say so $r｣,
    Q｢use nqp; my role Tag { }; my $r = Rat.bless(numerator => 3 but Tag, denominator => 2); say $r.numerator ~~ Tag; say $r.denominator ~~ Tag; say $r.numerator + 1｣,
    Q｢my $r = FatRat.bless(numerator => 6, denominator => 4); say $r.numerator; say $r.^name｣,
    Q｢my class C is Complex { }; say C.bless(re => 1e0, im => 2e0).re｣,
);
my @expected = (
    "True\n3\n2\n",
    "2.5\n(3, 2)\n",
    "1+2i\n",
    "1\n2\n",
    "3\nR\n",
    "3\n5\n",
    "1 => 2\n",
    "Rat\n(Rat)\nTrue\nTrue\nTrue\n",
    "True\nFalse\n4\n",
    "6\nFatRat\n",
    "1\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
