use Test;

# `$CALLER::x` reads the named caller frame only: a dynamic declared in a
# frame further out is not found through it (#21125).

plan 6;

sub g { $CALLER::x }
sub f1 { g() }
sub f2 { my $x is dynamic = 91; f1() }
is-deeply f2(), Nil, 'a dynamic of the grand-caller is not the callers';

my $z is dynamic = 5;
sub g2 { $CALLER::CALLER::z }
sub k1 { g2() }
sub k2 { k1() }
is-deeply k2(), Nil, 'the program scope is not searched past the named frame';

sub g3 { $CALLER::z }
is g3(), 5, 'the mainline as the immediate caller';

sub g4 { $CALLER::q }
sub k4 { my $q is dynamic = 7; g4() }
is k4(), 7, 'the immediate callers own dynamic';

sub k5 { my $q is dynamic = 8; my &c = { g4() }; c() }
is-deeply k5(), Nil, 'a closure caller does not expose its lexical outer';

sub g6 { $CALLER::CALLER::x }
sub h1($n) { my $y is dynamic = 1; g6() }
sub h2($n) { my $x is dynamic = 92; h1($n) }
is h2(1), 92, 'CALLER::CALLER:: still reaches its own frame';
