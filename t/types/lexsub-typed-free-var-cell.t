use Test;

# A sub declared inside a routine writes the routine's typed free variable
# (here an `is copy` parameter) through the variable's cell, which carries the
# type constraint, so the write reaches the routine and a violating one dies
# (ADR-19693 stage 5: no call-exit replay of the write by name).

plan 6;

sub untyped($x is copy) { sub g { $x = 5 }; g(); $x }
is untyped(1), 5, 'an untyped is-copy parameter written by a nested sub';

sub cool(Cool $x is copy) { sub g2 { $x = 7 }; g2(); $x }
is cool(1), 7, 'a Cool-typed is-copy parameter written by a nested sub';

sub twice($x is copy) { sub n { $x++ }; n(); n(); $x }
is twice(1), 3, 'each call of the nested sub steps the same container';

sub int-typed(Int $x is copy) { sub k { $x = "a" }; k() }
throws-like { int-typed(1) }, X::TypeCheck::Assignment,
    'an Int-typed parameter still refuses a Str through the nested sub';

sub numeric-typed(Numeric $x is copy) { sub q { $x = "s" }; q() }
throws-like { numeric-typed(1) }, X::TypeCheck::Assignment,
    'a Numeric-typed parameter still refuses a Str through the nested sub';

sub mine { my Numeric $x = 1; sub r { $x = 2.5 }; r(); $x }
is mine(), 2.5, 'a typed my variable written by a nested sub';
