use v6.d;
use Test;

# `=~=` is an operator of its own, not `=~` with an assignment: its routine
# compares (Iter::Able).

plan 8;

my $same = &[=~=];
is-deeply $same(1, 1), True, '&[=~=] of equal numbers';
is-deeply $same(1, 1 + 1e-16), True, '&[=~=] of nearly equal numbers';
is-deeply $same(1, 2), False, '&[=~=] of different numbers';
is-deeply infix:<=~=>(3, 3), True, 'a call by the name of the routine';
is-deeply &infix:<≅>(3, 3), True, 'the Unicode spelling';

sub same-by(\a, \b, :&with = &[===]) { with(a, b) }
is-deeply same-by(5, 5.00000000000001, with => &[=~=]), False, 'outside the tolerance';
{
    my $*TOLERANCE = 1e-5;
    is-deeply same-by(5, 5.00000000000001, with => &[=~=]), True, 'with a wider $*TOLERANCE';
}
is-deeply ((1, 2) »=~=« (1, 3)), (True, False), 'hyper';
