use Test;

# The early constructor lanes (the default `new` and a class's own
# `method new(*%_)`) decide from one scan of the arguments whether a call
# stays in the lane (#19399). Each loop runs the call often enough for the
# lane to be installed, then varies one argument's shape.

plan 18;

class P { has $.a; has $.b }
class U { has $.a; has $.b; method new(*%_) { self.bless(|%_) } }
class W { has $.a; has $.b; method new(*%_) { self.bless(|%_, :b(42)) } }

for ^5 { P.new(a => $_, b => 1); U.new(a => $_, b => 1); W.new(a => $_) }

# Plain values, after the lanes are warm.
is P.new(a => 1, b => 2).b, 2, 'default new, plain values';
is U.new(a => 1, b => 2).b, 2, 'user new, plain values';
is W.new(a => 7).b, 42, 'forwarding new adds its own named argument';

# A type object and an object as values (the user-`new` gate's Any lookup).
is U.new(a => Int, b => 2).a.^name, 'Int', 'user new, a type object value';
my $p = P.new(a => 3);
is U.new(a => $p).a.a, 3, 'user new, an object value';
is P.new(a => Int).a.^name, 'Int', 'default new, a type object value';
is U.new(a => Mu).a.^name, 'Mu', 'user new, a Mu value (not an Any)';
is P.new(a => Mu).a.^name, 'Mu', 'default new, a Mu value';

# A Junction value leaves the lane; the attribute still holds it.
isa-ok U.new(a => 1|2).a, Junction, 'user new, a Junction value';
isa-ok P.new(a => 1|2).a, Junction, 'default new, a Junction value';

# A Seq and a lazy list as values are reified by the lane, as by the chain.
my $seq = (1, 2, 3).map(* * 2);
is U.new(a => $seq).a.list, (2, 4, 6), 'user new, a deferred map Seq';
is P.new(a => (1, 2, 3).map(* + 1)).a.list, (2, 3, 4), 'default new, a deferred map Seq';
my $g = gather { take 1; take 2 };
is U.new(a => $g).a.list, (1, 2), 'user new, a gather Seq';
is P.new(a => gather { take 5 }).a.list, (5,), 'default new, a gather Seq';
my @lazy = lazy 1..*;
is U.new(a => @lazy).a[^3], (1, 2, 3), 'user new, a lazy array';

# A container argument and a non-string key.
my $x = 10;
is U.new(:a($x)).a, 10, 'user new, a variable value';
is P.new(:$x, :a(5)).a, 5, 'default new ignores an unknown named argument';

# A positional argument is outside the lane; the error is unchanged.
throws-like { P.new(1) }, X::Constructor::Positional, 'default new rejects a positional';
