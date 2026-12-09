use Test;

# ADR-11276 §9.249: `Mu.so` and `Mu.not` of an object whose class declares its
# own `Bool` ask that `Bool`, through a preemptive `Mu` row, on every call
# route: a temporary receiver, a named one, a dynamic name, a hot call site.

plan 14;

class F { method Bool { False } }
class T { method Bool { True } }
class S { method Bool { False }; method so { 'own-so' } }
class D is F { }
class P { }
class B { method Bool { die 'boom' } }

is F.new.so, False, 'so asks a declared Bool';
is F.new.not, True, 'not asks a declared Bool';
is T.new.so, True, 'a Bool that answers True';
is D.new.so, False, 'an inherited Bool';
is S.new.so, 'own-so', 'a class that declares so itself wins';
is P.new.so, True, 'a class with no Bool keeps the built-in truth';
is F.so, False, 'a type object asks its class Bool';

my $f = F.new;
is $f.so, False, 'a named receiver';
is $f.not, True, '... and not';
my $m = 'so';
is $f."$m"(), False, 'a dynamic name';

sub truth($x) { $x.so }
is (^3).map({ truth(F.new) }).List, (False, False, False), 'a hot call site';

dies-ok { B.new.so }, 'an error the Bool raises propagates';
my $b = B.new;
dies-ok { $b.not }, '... on a named receiver too';
is ?F.new, False, 'prefix ? agrees';
