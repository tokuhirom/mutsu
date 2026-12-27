use v6;
use Test;

# The variables of a declaration list are separated by commas, as the
# parameters of a routine are.

my @refused =
    'my ($a $b)', 'my ($a, $b $c)', 'my (Int $a $b)', 'my ($a $b) = 1, 2',
    'our ($a $b)', 'state ($a $b)', 'my ($a @b)', 'my ($a is default(3) $b)',
    'my ($a where 1 $b)', 'my ($a? $b)', 'my ($a,,$b)', 'my ($a 5)';

plan @refused + 5;

for @refused -> $code {
    throws-like $code, X::Syntax::Malformed, :what<parameter>, "$code is refused";
}
throws-like 'my ($a :$b)', X::Syntax::Signature::InvocantNotAllowed, 'a colon is an invocant marker';

my ($a, $b) = 1, 2;
is "$a $b", '1 2', 'with a comma';
my ($c, ($d, $e),) = 1, (2, 3);
is "$c $d $e", '1 2 3', 'a nested group and a trailing comma';
my ($f; $g) = 4, 5;
is $f, 4, 'a semicolon';
my ($h is default(3), $i);
is $h, 3, 'a trait before the comma';
