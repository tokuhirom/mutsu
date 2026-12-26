use Test;

# The invocant that a method literal does not write is a `Mu` (#24426).

plan 9;

my $plain = method { "ran" };
ok $plain.signature.params[0].type =:= Mu, 'its parameter says Mu';
is $plain(Mu), "ran", 'called with Mu';
is $plain($plain.signature.params[0].type), "ran", 'called with its own parameter type';
is $plain(3), "ran", 'called with an Int';
my $with = method ($x) { "with $x" };
is $with(Mu, 1), "with 1", 'with a parameter of its own';
is (anon method foo { "named" })(Mu), "named", 'an anon method with a name';
is (method (Mu $s:) { "mu" })(Mu), "mu", 'a written Mu invocant';
my $written = method ($s:) { "any" };
throws-like { $written(Mu) }, X::TypeCheck::Binding::Parameter, 'a written untyped invocant is an Any';
throws-like { $with(1, Mu) }, X::TypeCheck::Binding::Parameter, 'and so is any other parameter';
