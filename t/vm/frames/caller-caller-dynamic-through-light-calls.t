use Test;

# `$CALLER::CALLER::x` counts every call between the reader and the target,
# light calls included, although nothing in the program reads the immediate
# caller (#20517).

plan 6;

sub g { $CALLER::CALLER::x }

sub f1($n) { my $y is dynamic = 1; g() }
sub f2($n) { my $x is dynamic = 91; f1($n) }
is f2(1), 91, 'middle frame declaring a dynamic of its own';

sub f1c($n) { my $x is dynamic = 1; g() }
sub f2c { my $x is dynamic = 91; f1c(1) }
is f2c(), 91, 'middle frame declaring the same name does not hide the grand-caller';

sub f1d($n) { g() }
sub f2d { my $x is dynamic = 91; f1d(1) }
is f2d(), 91, 'middle frame with only a parameter';

sub f1e($n) { my $y is dynamic = 1; my $v = g(); $v }
sub f2e($n) { my $x is dynamic = 92; my $w = f1e($n); $w }
is f2e(1), 92, 'value survives being stored in each frame';

sub h1($n) { my $y is dynamic = 1; g() }
sub h2($n) { my $x is dynamic = 93; h1($n) }
sub h3 { my $x is dynamic = 7; h2(1) }
is h3(), 93, 'one more frame further out is not read';

sub g3 { $CALLER::CALLER::CALLER::x }
sub k1($n) { my $y is dynamic = 1; g3() }
sub k2($n) { my $z is dynamic = 2; k1($n) }
sub k3($n) { my $x is dynamic = 94; k2($n) }
is k3(1), 94, 'three levels up through light calls';
