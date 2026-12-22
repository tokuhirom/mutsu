use v6;
use Test;

# The reason given to `is required(...)` is evaluated as rakudo evaluates a
# trait argument: at compile time. A constant is seen; a lexical's run-time
# value is not (#23015).

plan 6;

constant WHY = "a constant";

class A { has $.a is required("because of {WHY}") }
try A.new;
isa-ok $!, X::Attribute::Required, 'the attribute is required';
like $!.message, /'required because because of a constant,'/,
    'an interpolated constant is evaluated, not kept as source text';

class B { has $.b is required("x " ~ 40 + 2) }
try B.new;
like $!.message, /'required because x 42,'/, 'an expression reason is evaluated';
is B.^attributes[0].required, 'x 42', 'Attribute.required answers the evaluated reason';

role R { has $.r is required("role {WHY}") }
class C does R { }
try C.new;
like $!.message, /'required because role a constant,'/, 'a role attribute reason is evaluated';

# A lexical has no value yet when the reason is evaluated (rakudo also
# warns about the uninitialized value).
my $later = "set at run time";
class L { has $.l is required("x $later") }
try L.new;
like $!.message, /'required because x ,'/, "a lexical's run-time value is not seen";
