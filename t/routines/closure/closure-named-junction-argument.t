use Test;

# A closure's typed named parameter did not take a junction: the call died
# instead of being threaded (RakuLaws).

plan 9;

my &named = sub ($a, Int :$b) { "$a$b" };
is named("a", b => any(1, 2)).gist, 'any(a1, a2)', 'a typed named parameter threads';
is named(any("x", "y"), b => 3).gist, 'any(x3, y3)', 'a positional one as before';

my &pointy = -> Int :$b, Int :$c { "$b$c" };
is pointy(b => any(1, 2), c => 4).gist, 'any(14, 24)', 'in a pointy block';

my &alias = sub (Int :b($x)) { "<$x>" };
is alias(b => all(1, 2)).gist, 'all(<1>, <2>)', 'under another name';

my &coerce = sub (Int(Str) :$b) { $b + 1 };
is coerce(b => any("1", "2")).gist, 'any(2, 3)', 'with a coercion';

my &slurpy = sub (*@a, Int :$b) { "@a[]$b" };
is slurpy(1, b => any(1, 2)).gist, 'any(11, 12)', 'beside a slurpy';

my &mu = -> Mu :$b { $b.WHAT };
ok mu(b => any(1, 2)) === Junction, 'a Mu parameter takes the junction whole';

my &junction = -> Junction :$b { $b.WHAT };
ok junction(b => any(1, 2)) === Junction, 'and so does a Junction one';

my &untyped = -> :$b { $b.WHAT };
ok untyped(b => any(1, 2)) === Junction, 'and an untyped one of a pointy block';
