use v6;
use Test;

# `with` and `cas` reach the variable that a pseudo-package's entry or a
# symbolic name stands for.

plan 13;

my $y = 5;
{ with OUTER::<$y> { $_ = 8 } }
is $y, 8, 'with OUTER::<$y> aliases the variable';
{ $_ = 9 with OUTER::<$y> }
is $y, 9, '... as a statement modifier';
{ my $r = do with OUTER::<$y> { $_ = 10 } }
is $y, 10, '... and under do';
{ with OUTER::<$y> -> $z is rw { $z = 11 } }
is $y, 11, '... and with an is rw parameter';
my $undefined;
{ without OUTER::<$undefined> { $_ = 12 } }
is $undefined, 12, 'without OUTER::<$x> aliases the variable';
my $*dyn = 1;
{ with DYNAMIC::<$*dyn> { $_ = 3 } }
is $*dyn, 3, 'with DYNAMIC::<$*dyn> aliases the variable';

sub with-caller { with CALLER::<$zz> { $_ = 8 } }
sub cas-caller { cas(CALLER::<$zz>, 8, 9) }
{
    my $zz is dynamic = 42;
    with-caller;
    is $zz, 8, 'with CALLER::<$zz> aliases the variable';
    is cas-caller(), 8, 'cas answers what CALLER::<$zz> held';
    is $zz, 9, '... and swaps it';
}

$y = 5;
{ cas(OUTER::<$y>, 5, 6) }
is $y, 6, 'cas(OUTER::<$y>, seen, new)';
{ cas(OUTER::<$y>, * + 3) }
is $y, 9, 'cas(OUTER::<$y>, &code)';
cas($::('y'), 9, 10);
is $y, 10, 'cas($::($name), seen, new)';
sub place is rw { $y }
cas(place(), 10, 11);
is $y, 11, 'cas(f(), seen, new) of an is rw routine';
