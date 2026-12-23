use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A subscript digit is no identifier character of the core grammar, so a slang's
# `identifier` token must be asked wherever a name is read, not only for a
# routine or a bareword term (Slang::Subscripts).

plan 9;

use SubscriptDigitsSlang;

my $x₁ = 42;
is $x₁, 42, 'a scalar';
my @y₂ = 1, 2, 3;
is-deeply @y₂, [1, 2, 3], 'an array';
my %z₃ = a => 42;
is-deeply %z₃, { a => 42 }, 'a hash';
my \foo₄ = 'foobar';
is foo₄, 'foobar', 'a sigilless name';
my constant bar₅ = 'barbaz';
is bar₅, 'barbaz', 'a constant';
my $H₂SO₄ = 666;
is $H₂SO₄, 666, 'digits inside a name';
sub f₆($p₇) { $p₇ + 1 }
is f₆(1), 2, 'a routine and its parameter';
is "$x₁ and @y₂[]", '42 and 1 2 3', 'an interpolated name';
my $x = 7;
is $x, 7, 'the name without the digits is another variable';
