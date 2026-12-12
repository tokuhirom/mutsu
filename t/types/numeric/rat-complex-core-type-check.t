use Test;

# A Rat, FatRat or Complex argument is checked against its own core types
# (`Rat`, `Rational`, `Real`, `Numeric`, `Cool`, with or without `:D`) by the
# core scalar check, and still refused by the types it is not.

plan 14;

my $r = 1/3;
my $f = FatRat.new(1, 3);
my $c = 1+2i;

multi m(Real:D $x)    { 'real' }
multi m(Numeric:D $x) { 'numeric' }
multi m($x)           { 'other' }
is m($r), 'real', 'a Rat is Real:D';
is m($f), 'real', 'a FatRat is Real:D';
is m($c), 'numeric', 'a Complex is Numeric:D but not Real';
is m('x'), 'other', 'a Str is neither';

sub rat(Rat:D $x)         { $x.^name }
sub rational(Rational $x) { $x.^name }
sub fat(FatRat:D $x)      { $x.^name }
sub cplx(Complex:D $x)    { $x.^name }
sub cool(Cool:D $x)       { $x.^name }
is rat($r), 'Rat', 'Rat:D accepts a Rat';
is rational($f), 'FatRat', 'Rational accepts a FatRat';
is fat($f), 'FatRat', 'FatRat:D accepts a FatRat';
is cplx($c), 'Complex', 'Complex:D accepts a Complex';
is cool($r), 'Rat', 'Cool:D accepts a Rat';
throws-like { rat($f) }, X::TypeCheck::Binding::Parameter, 'Rat:D refuses a FatRat';
throws-like { fat($r) }, X::TypeCheck::Binding::Parameter, 'FatRat:D refuses a Rat';
throws-like { cplx($r) }, X::TypeCheck::Binding::Parameter, 'Complex:D refuses a Rat';

# Named arguments matched through an alias chain still bind by either name.
multi n(:degree(:$d)!, :index(:$i)!) { "$d/$i" }
is n(d => 3, i => 4), '3/4', 'inner alias names bind';
is n(degree => 3, index => 4), '3/4', 'outer alias names bind';
