use Test;

# A nested BEGIN binds a block scalar's parse-time copy as a Scalar cell, so
# a by-name store into one named like a type (`$Int`) assigns the variable
# instead of reading a type slot (#20731).

plan 6;

{ my $Int; BEGIN $Int = 6; is $Int, 6, 'BEGIN assigns a block $Int' }
{ my $Str; BEGIN { $Str = "a"; $Str ~= "b" }; is $Str, 'ab', 'BEGIN updates a block $Str in place' }

sub f { my $Num; BEGIN $Num = 1.5; $Num }
is f(), 1.5, 'BEGIN assigns a routine $Num';

{ my $x; BEGIN $x = 3; $x++; is $x, 4, 'the run writes the variable BEGIN left' }

class Foo {}
{ my $Foo; BEGIN $Foo = 2; is $Foo, 2, 'a scalar named like a user class' }

{ my $Int; BEGIN $Int = 6; my $s = EVAL q[ { my $Int; BEGIN $Int = 7; $Int } ]; is $s, 7, 'a nested BEGIN in an EVAL unit' }
