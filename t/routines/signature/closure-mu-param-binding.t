use Test;

# A closure whose parameters are declared `Mu $x` binds them as an untyped
# parameter would (the light closure bind), recording the `Mu` constraint;
# the observable behaviour must match the general binder's.

plan 12;

my &b = -> Mu $a, Mu $b { $a ~ $b };
is b("x", "y"), "xy", 'Mu-typed pointy block binds its arguments';
is b(1, 2), "12", 'Mu-typed pointy block binds Ints';

is (-> Mu $a { $a.VAR.of.^name })(1), 'Mu', 'pointy block Mu param has Mu container type';
is (sub (Mu $a) { $a.VAR.of.^name })(1), 'Mu', 'anon sub Mu param has Mu container type';

is (-> Mu $a { $a.^name })(1|2), 'Junction', 'Mu param takes a Junction whole';
is (sub (Mu $a) { $a.^name })(1|2), 'Junction', 'anon sub Mu param does not autothread';

is (-> Mu $a { $a.^name })(Int), 'Int', 'Mu param binds a type object';

throws-like { (-> Mu $a { $a = 5 })(1) }, Exception, 'Mu param is readonly';

my @arr = 1, 2;
is (-> Mu $x { $x.raku })(@arr), '$[1, 2]', 'Mu param itemizes an Array argument';
is (-> Mu $x is raw { $x.elems })(@arr), 2, 'is raw Mu param binds the Array';

dies-ok { b(1) }, 'arity mismatch still dies';

my $sum = 0;
my &acc = -> Mu $v { $sum += $v };
acc($_) for ^100;
is $sum, 4950, 'Mu-typed block called in a loop';
