use v6;
use Test;
use lib 't/lib';
use OwnNativeNames;

# A subset spelled like a native type that a module's `sub EXPORT` hands out
# is checked, not wrapped (#24726).

plan 8;

my int8 $a;
nok $a.defined, 'an unassigned variable holds the type object';
throws-like { $a = 1000 }, X::TypeCheck::Assignment, got => 1000,
    'a value out of range is refused';
$a = 100;
is $a, 100, 'a value in range is stored';

my uint8 $b = 200;
is $b, 200, 'an initializer in range';
throws-like { $b = -1 }, X::TypeCheck::Assignment, 'a negative value for uint8';
throws-like { my int8 $c = 128 }, X::TypeCheck::Assignment,
    'an initializer out of range';

my @refused;
for $a, 1000, $b, 256 -> \x, $value {
    CATCH { default { @refused.push($value); next } }
    x = $value;
}
is-deeply @refused, [1000, 256], 'through a sigilless alias';

my int16 $native;
is $native, 0, 'a native type the module does not hand out is still native';
