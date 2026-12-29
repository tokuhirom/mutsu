use v6;
use Test;

# In the default of an attribute `$_` is the attribute's own initial value, and
# a role body has a `$_` of its own; neither is the caller's topic (#25252).

plan 16;

$_ = 9;
class Plain { has $.x = $_; has Int $.y = $_ // 4; has Int $.z = ($_ === Int ?? 1 !! 2) }
my $plain = Plain.new;
ok $plain.x === Any, 'an untyped attribute';
is $plain.y, 4, 'a typed attribute is undefined there';
is $plain.z, 1, '... and is its type object';
is Plain.new(x => 3).x, 3, 'a given value';
is $_, 9, 'the topic of the caller is as it was';

class Defaulted { has $.x is default(3) = $_ }
is Defaulted.new.x, 3, '`is default` gives the initial value';
class Aggregates { has %.h = $_.elems, 1 }
is-deeply Aggregates.new.h, %('0' => 1), 'a hash starts empty';

role InDefault { has $.x = $_; has Int $.y = $_ // 7 }
class Composed does InDefault { }
ok Composed.new.x === Any, 'an attribute of a composed role';
ok (3 but InDefault).x === Any, 'an attribute of a role mixed in with `but`';
is (3 but InDefault).y, 7, '... with a type';
my $does = 3; $does does InDefault;
ok $does.x === Any, 'an attribute of a role mixed in with `does`';
class Object { }
ok (Object.new but InDefault).x === Any, '... into an object';
role Params[$n] { has $.x = $n; has $.w = $_ }
is (3 but Params[4]).x, 4, 'the default of a parameterized role sees its argument';

my @seen;
role InBody { @seen.push: $_; $_ = 4; @seen.push: $_ }
InBody.new;
ok @seen[0] === Any, 'the body of a role has an undefined `$_`';
is @seen[1], 4, '... which it can write';
is $_, 9, '... with no effect on the caller';
