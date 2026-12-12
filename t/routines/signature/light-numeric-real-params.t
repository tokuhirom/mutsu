use Test;

# `Numeric` / `Real` parameters (with or without a smiley) are checked on the
# light call paths: a built-in number inline, every other shape by the type
# matcher. Each routine is called repeatedly so its calls reach the cached
# light paths, and every answer must match the general binder's.

plan 22;

sub n(Numeric:D $a, Numeric:D $b) { $a + $b }
sub r(Real:D $a) { $a * 2 }
sub nu(Numeric $a) { $a.^name }
sub ru(Real:U $a) { $a.^name }

my $sum = 0;
$sum += n($_, 0.5) for ^20;
is $sum, 200, 'Numeric:D accepts Int and Rat';
is n(1e0, 2), 3e0, 'Numeric:D accepts Num';
is n(1+2i, 1), 2+2i, 'Numeric:D accepts Complex';
is n(True, 1), 2, 'Numeric:D accepts Bool';
is n(FatRat.new(1, 3), 0), FatRat.new(1, 3), 'Numeric:D accepts FatRat';
is n(<3>, 1), 4, 'Numeric:D accepts an allomorph';
my $s = '3';
throws-like { n($s, 1) }, X::TypeCheck::Binding::Parameter, 'Numeric:D rejects a Str';
throws-like { n(Int, 1) }, X::Parameter::InvalidConcreteness, 'Numeric:D rejects a type object';
throws-like { n([1], 1) }, X::TypeCheck::Binding::Parameter, 'Numeric:D rejects an Array';

my $rs = 0;
$rs += r($_) for ^20;
is $rs, 380, 'Real:D accepts Int';
is r(1.5), 3, 'Real:D accepts Rat';
my $c = 1+2i;
throws-like { r($c) }, X::TypeCheck::Binding::Parameter, 'Real:D rejects Complex';
throws-like { r(Num) }, X::Parameter::InvalidConcreteness, 'Real:D rejects a type object';

is (nu(1) for ^5).join(','), 'Int,Int,Int,Int,Int', 'smiley-less Numeric accepts Int';
is nu(Int), 'Int', 'smiley-less Numeric accepts a numeric type object';
is nu(Complex), 'Complex', 'smiley-less Numeric accepts Complex type object';
my $str-type = Str;
throws-like { nu($str-type) }, X::TypeCheck::Binding::Parameter, 'smiley-less Numeric rejects Str type object';

is ru(Int), 'Int', 'Real:U accepts a type object';
my $three = 3;
throws-like { ru($three) }, X::Parameter::InvalidConcreteness, 'Real:U rejects a defined Int';

# A user class that does Real is decided by the type matcher.
class Meters does Real {
    has $.v;
    method Bridge() { $!v.Num }
}
is r(Meters.new(v => 2)), 4, 'Real:D accepts an object of a class that does Real';
is n(Meters.new(v => 2), 1), 3, 'Numeric:D accepts it too';
class NotNum { }
throws-like { n(NotNum.new, 1) }, X::TypeCheck::Binding::Parameter, 'Numeric:D rejects an unrelated object';
