use Test;

# Only an object takes the value `R(v)` gives a role's attribute, and only a
# role composes into a type.

plan 13;

role R { has $.a }
enum E <aa bb>;
class C { }

throws-like { my $ = Int but R(5) }, X::Multi::NoMatch, 'a core type but R(v)',
    message => /'infix:<but>(Int:U, R:U, :value(Int))'/;
throws-like { my $ = C but R("x") }, X::Multi::NoMatch, 'a class but R(v)',
    message => /'infix:<but>(C:U, R:U, :value(Str))'/;
throws-like { my $t = Int; my $ = $t but R(5) }, X::Multi::NoMatch, 'a type in a variable';
throws-like { my $ = Int but E(1) }, X::Multi::NoMatch, 'an enum as the role',
    message => /'infix:<but>(Int:U, E:U, :value(Int))'/;

throws-like { my $ = Int but Str }, X::Mixin::NotComposable, 'a class on the right',
    message => 'Cannot mix in non-composable type Str into object of type Int';
throws-like { my $ = 5 but Str }, X::Mixin::NotComposable, '... of an object',
    message => 'Cannot mix in non-composable type Str into object of type Int';
throws-like { my $ = Int but R() }, X::Mixin::NotComposable, 'R() is a coercion type',
    message => 'Cannot mix in non-composable type R(Any) into object of type Int';
throws-like { my $ = 5 but R() }, X::Mixin::NotComposable, '... for an object too';
throws-like { my $t = Int; $t does R }, X::Does::TypeObject, 'does on a type object';

is (5 but R(7)).a, 7, 'an object takes the value';
is (5 but E(1)).E, bb, 'an object takes the member of an enum';
is (5 but R(:zz(7))).a, 7, 'the name of the value does not matter';
is (Int but R).^name, 'Int+{R}', 'a role without a value composes into a type';
