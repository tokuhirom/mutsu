use Test;

# `.can`, `.does` and `.isa` of a mixin (a value with a role mixed in by `but`)
# answer the mixin as itself: they are `Mu`'s `MIXIN_SELF` rows, which the
# mixin dispatch asks before it delegates to the inner value (ADR-11276 §9.233).

plan 17;

role R { method hi { "hi" } }
role P[$x] { }
enum Color <Red Green>;

my $m = 42 but R;
is $m.can('hi').elems, 1, ".can finds the role's method";
ok $m.can('Int').elems > 0, ".can finds the inner value's method";
is $m.can('nope').elems, 0, '.can of an unknown name is empty';

ok $m.does(R), 'the mixin does its role';
ok $m.does(Int), 'the mixin does the type of its inner value';
nok $m.does(Str), 'the mixin does not do an unrelated type';

ok $m.isa(Int), 'the mixin isa the class of its inner value';
nok $m.isa(R), 'the mixin is not a bare role';
nok $m.isa(Str), 'the mixin isa no unrelated class';
nok $m.isa(R.^pun), "a mixin over an Int is not its role's pun class";

my $c = 7 but Red;
nok $c.does(Green), 'an enum value mixed in does not do another value';

my $p = 5 but P[1];
ok $p.does(P[1]), 'the mixin does its curried role';

class A { }
my $a = A.new but R;
ok $a.isa(A), "a mixin over an instance isa the instance's class";
ok $a.does(R), 'a mixin over an instance does its role';
is $a.can('hi').elems, 1, ".can on a mixin over an instance finds the role's method";

my $name = 'does';
ok $m."$name"(R), 'a dynamic name reaches the same row';
$name = 'can';
is $m."$name"('hi').elems, 1, 'a dynamic .can reaches the same row';
