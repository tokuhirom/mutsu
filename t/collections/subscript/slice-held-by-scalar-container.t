use Test;

# `my $r = f()` puts the slice a block answers into the container of `$r`. A
# later `$r = ...` replaces it there and does not reach the array. `:=` binds
# the slice itself.

my @c = 1, 2, 3;
my &slice = { @c[0, 1] };

{ my $r = slice(); $r = 'new'; is $r, 'new', 'the variable is replaced' }
{ my $r = slice(); $r ~= 'x'; is $r, '1 2x', 'by a compound assignment too' }
{ my $r; $r = slice(); $r = 5; is $r, 5, 'after an assignment' }
{ my $r = slice(); my $k = { $r = 5 }; $k(); is $r, 5, 'in a closure' }
{ my ($r, $s) = slice(), 3; $r = 5; is $r, 5, 'in a list of variables' }
{ my $r = slice() // 3; $r = 5; is $r, 5, 'after an operator' }
{ sub g($x is copy) { $x = 5; $x }; is g(slice()), 5, 'in an is copy parameter' }
is-deeply @c, [1, 2, 3], 'the array keeps its elements';

{
    my %h = :1a, :2b;
    my &f = { %h<a b> };
    my $r = f();
    $r = 'new';
    is-deeply %h, %(:1a, :2b), 'a hash too';
}

{ my $r = slice(); $r[0] = 9; is @c[0], 9, 'the elements of the slice are those of the array' }

done-testing;
