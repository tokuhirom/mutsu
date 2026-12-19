use Test;
use lib 't/lib';
use CrossUnitLight;

plan 19;

# Calls into another compilation unit (#22850), repeated so the call sites
# settle on their cached, light dispatch.

my $count = 100;    # the script's own `$count`: the module's stays its own
is (^5).map({ CrossUnitLight::bump(1) }).join(','), '1,2,3,4,5', 'qualified positional call';
is CrossUnitLight::count(), 5, 'the module sees its own file-scope lexical';
is $count, 100, "the script's same-named lexical is untouched";

my @a = 0e0; my @b = 2e0;
my @r = (^5).map({ CrossUnitLight::length-calc(@a, @b, :!mid-point, working-precision => Num)<length> });
is @r.unique.join(','), '2', 'qualified call with @ positionals and named arguments';
is CrossUnitLight::length-calc(@a, @b)<mid-point>, False, ':D named default';
is CrossUnitLight::length-calc(@a, @b, :mid-point)<mid-point>, True, ':D named supplied';
is CrossUnitLight::cache-size(), 2, 'the module cache is its own';
throws-like { CrossUnitLight::length-calc(@a, @b, mid-point => Bool) for ^3 },
    X::Parameter::InvalidConcreteness, 'a type object for the :D named is refused';

my @c = 1;
CrossUnitLight::push-to(@c) for ^3;
is @c.join(','), '1,1,1,1', 'a qualified callee pushes into the caller array';

is (^5).map({ imported-calc(@c, :flag) }).unique.join(','), '4/True/x', 'imported call with named arguments';
is (^5).map({ imported-calc(@c) }).unique.join(','), '4/False/x', 'imported call, defaults';
is (^5).map({ imported-pos($_, 1) }).join(','), '1,2,3,4,5', 'imported positional call';

# A qualified multi still dispatches on each call's arguments.
my @kinds = (1, 'a', 2, 'b').map({ CrossUnitLight::kind($_) });
is @kinds.join(','), 'Int,Str,Int,Str', 'qualified multi dispatches per call';

# A qualified call from another package resolves the same routine.
package Other {
    our sub run() { CrossUnitLight::bump(10) }
}
is Other::run(), 15, 'qualified call from another package';
is (^3).map({ Other::run() }).join(','), '25,35,45', 'repeated from that package';

# A failing call reports the callee's own error.
throws-like { CrossUnitLight::bump() }, Exception, 'arity error from a qualified call';
throws-like { CrossUnitLight::length-calc(42, @b) }, X::TypeCheck::Binding::Parameter, 'a scalar for @a';

# A native integer type object binds to an `Int` parameter.
is CrossUnitLight::int-type(uint16, 1), 'uint16:1', 'uint16 type object for Int $t';
is CrossUnitLight::int-type(Int, 2), 'Int:2', 'Int type object for Int $t';
