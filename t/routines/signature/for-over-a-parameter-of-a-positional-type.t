use Test;

# The argument of a parameter sits in a Scalar only when the parameter's type
# relates to Iterable: `for $w` over a `Positional $w`, or a subset of it, runs
# over the elements (#24951).

plan 7;

subset Pos of Positional;
subset Lst of List;
role Things does Positional { }

sub pos(Pos $w) { my $n = 0; for $w { $n++ }; $n }
sub lst(Lst $w) { my $n = 0; for $w { $n++ }; $n }
is pos([1, 2, 3]), 3, 'a subset of Positional';
is lst([1, 2, 3]), 1, 'a subset of List is one item';

sub inner(Pos $w) { my $n = 0; my &c = { for $w { $n++ } }; c(); $n }
is inner([1, 2, 3]), 3, 'in a block of the routine';

sub hides(Pos $w) { my $n = 0; { my $w = [1, 2, 3]; for $w { $n++ } }; $n }
is hides([1, 2]), 1, 'a variable that hides the parameter is one item';

# `$( … )` is no block: what it declares belongs to the scope around it.
my $sum = $(my $five = 5; $five + 1);
is $sum, 6, 'the value of $( … )';
is $five, 5, 'its variable is seen after it';
is do { my $l = $(my $k = 2; $k); $k }, 2, 'in a nested block too';
