use Test;

# A typed required named parameter (`Int:D :$d!`, `UInt:D :degree(:$d)!`)
# binds on the light named-call plan: a supplied value is checked against
# the whole type (smiley and subset included), and an omitted one raises the
# missing-argument error.

plan 16;

sub c(Int:D :$d!) { "c $d" }
sub u(UInt:D :degree(:$d)!, Numeric:D :arg(:argument(:$x))!) { "u $d $x" }
sub r(Int :$d!) { "r {$d.raku}" }

for ^2 {
    is c(:d(3)), 'c 3', "Int:D required binds (pass $_)";
    is u(:d(2), :x(0.5e0)), 'u 2 0.5', "aliased UInt:D/Numeric:D bind (pass $_)";
    is u(:degree(2), :argument(1)), 'u 2 1', "outer alias names bind (pass $_)";
    is r(:d(Int)), 'r Int', "a type object passes a smiley-less type (pass $_)";
}

throws-like { c(|%()) }, X::AdHoc, message => /'Required named'/, 'omitted required named dies';
throws-like { c(:d(Int)) }, X::Parameter::InvalidConcreteness, ':D refuses a type object';
throws-like { c(:d("x")) }, X::TypeCheck::Binding::Parameter, 'Int refuses a Str';
throws-like { u(:d(-1), :x(1)) }, X::TypeCheck::Binding::Parameter, 'UInt refuses a negative Int';
throws-like { u(|%(d => 1)) }, X::AdHoc, message => /'Required named'/, 'omitted aliased required named dies';
throws-like { u(:d(1), :x("a")) }, X::TypeCheck::Binding::Parameter, 'Numeric refuses a Str';
throws-like { r(:d("s")) }, X::TypeCheck::Binding::Parameter, 'Int refuses a Str without a smiley';
throws-like { r(|%()) }, X::AdHoc, message => /'Required named'/, 'omitted smiley-less required named dies';
