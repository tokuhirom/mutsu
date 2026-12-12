use Test;

# `Mu.isa` and `Mu.does` take their type as `Mu`, so a Junction argument binds
# as a value (its type is Junction) instead of autothreading the call: the
# answer is False, not a dispatch failure (#21338).

plan 9;

my $x = 5;
is $x.isa(Int|Str), False, 'isa with a junction argument';
is 5.isa(Int|Str), False, 'isa on a literal receiver';
is 5.does(Int|Str), False, 'does with a junction argument';
is $x.does(Int|Str), False, 'does on a variable receiver';

class C { }
is C.new.isa(C|Int), False, 'isa on a user instance';
is C.isa(C|Int), False, 'isa on a type object';

is 5.isa(Junction), False, 'an Int is not a Junction';
is any(1, 2).isa(Junction), True, 'a Junction receiver is a Junction';
is 5.isa(Int), True, 'a plain type argument is unchanged';
