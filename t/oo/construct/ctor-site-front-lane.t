use Test;

# `Type.new(...)` on a class the ctor lane holds is answered at the front of
# the method-call site (`vm_ctor_site_front`); construction must be
# unchanged on warm sites.

plan 12;

class Animal { has $.name; has $.legs }
class Dog is Animal { has $.breed }

my $d;
$d = Dog.new(name => "Rex", legs => 4, breed => "Lab") for ^30;
is ($d.name, $d.legs, $d.breed).join(","), "Rex,4,Lab", 'named attributes on a warm site';
isa-ok $d, Animal, 'the subclass';

my @all = (^30).map({ Animal.new(name => "a$_", legs => $_) });
is @all[29].name, 'a29', 'distinct objects per call';
ok @all[0] !=== @all[1], 'not one shared instance';

my $tweaked = 0;
class T { has $.v; submethod TWEAK() { $tweaked++ } }
T.new(v => 1) for ^10;
is $tweaked, 10, 'TWEAK runs on every warm construction';

my @order;
class B { has $.x; submethod BUILD(:$!x) { @order.push($!x) } }
B.new(x => $_) for ^3;
is-deeply @order, [0, 1, 2], 'BUILD sees each argument';

class U { has $.v; method new(*%a) { self.bless(v => %a<v> * 2) } }
my $u;
$u = U.new(v => 3) for ^10;
is $u.v, 6, 'a user new still runs';

my $type = Dog;
my $viat;
$viat = $type.new(name => 'Var') for ^10;
is $viat.name, 'Var', 'a type held in a variable';

class Typed { has Int $.n }
throws-like { Typed.new(n => "x") for ^3 }, X::TypeCheck::Assignment,
    'an attribute type check still fails';

my $warm = 0;
$warm++ for (^20).map({ Dog.new(name => 'w') });
is $warm, 20, 'construction inside a map';

{
    use fatal;
    sub f() { fail "nope" }
    throws-like { Dog.new(name => f()) }, X::AdHoc, 'use fatal explodes a Failure argument';
}

my $p = Dog.new(name => 'P', legs => 3);
is $p.legs, 3, 'positional-free named construction after the fatal block';
