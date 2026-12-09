use Test;

plan 9;

# A BEGIN nested in a routine or a block calls a `sub` its scope (or a scope
# around it) declared ahead of it at parse time: the routine is installed for
# the BEGIN's run only, and stays lexical to its scope (#20166). None of the
# enclosing routines is called here.

my ($inner, $unit, $outer, $chain, $class);
sub g { 'unit-g' }
sub f { sub g { 'inner-g' }; sub k { g() ~ '!' }; BEGIN $inner = k() }
is $inner, 'inner-g!', "a scope's routine, which calls its scope's own g";

BEGIN $unit = g();
is $unit, 'unit-g', "the unit's routine of that name is untouched";
is g(), 'unit-g', 'and is the one the unit calls';

{ sub from-block { 'block' }; { BEGIN $outer = from-block() } }
is $outer, 'block', "a routine of an enclosing block";

sub chained { sub a { 'a' }; sub b { a() ~ 'b' }; BEGIN $chain = b() }
is $chain, 'ab', 'a routine that calls another of the scope';

class WithSub { sub helper { 'class-sub' }; BEGIN $class = helper() }
is $class, 'class-sub', 'a routine of a package body';

nok (try &::('from-block')).defined, 'the routine is not left installed outside its scope';

# A BEGIN that keeps the routine past its run (a closure that calls it, or
# `&name` as a value) still sees the scope's routine.
my ($closure, $code);
sub keeps { sub kept { 'kept' }; BEGIN $closure = { kept() }; BEGIN $code = &kept }
is $closure(), 'kept', 'a closure the BEGIN made calls the routine later';
is $code(), 'kept', 'the routine taken as a value';

