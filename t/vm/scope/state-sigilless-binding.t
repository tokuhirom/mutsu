use Test;

# `state \x = ...` binds `x` to the container the source is.

plan 7;

{ my $s = 5; state \x = $s; x = 3; is $s, 3, 'the Scalar of a variable' }
{ my @a = 1, 2; state \x = @a[0]; x = 3; is @a, [3, 2], 'an element' }
{ my @a = 1, 2; state \x = @a; x = 3, 4; is @a, [3, 4], 'an Array' }
{ state \x = [1, 2]; is x.VAR.^name, 'Array', 'an Array has no Scalar'; x = 3; is x, [3], 'and is stored into' }
{ state \x = 5; is x.VAR.^name, 'Int', 'a value' }
throws-like { state \x = 5; x = 2 }, X::Assignment::RO, 'which refuses a store';
