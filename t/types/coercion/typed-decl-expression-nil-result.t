use Test;

plan 7;

sub nil-of() { Nil }
sub identity($value) { $value }
class T { }
role R { }

my $str-result = (my Str $str = nil-of());
ok $str-result === Str, 'a typed declaration expression yields its Nil-reset type object';
ok $str === Str, 'the declared scalar holds the same type object';

my $class-result = (my T $class = nil-of());
ok $class-result === T, 'a user class constraint determines the expression value';
ok $class === T, 'the user-typed scalar holds its type object';

ok identity(my R $role = nil-of()) === R,
    'a declaration used as a call argument yields the role type object';
is (my Str $defaulted is default('d') = nil-of()), 'd',
    'an explicit default still determines the declaration expression value';
ok (my Str $literal = Nil) === Str, 'a literal Nil keeps the same result';
