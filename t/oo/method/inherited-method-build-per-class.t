use Test;

# A `method BUILD` (not a submethod) is inherited: rakudo's BUILDPLAN looks it
# up on every class of the MRO, so it runs once per class, and a class whose
# BUILD is found (even inherited) gets no default initialization of its
# attributes from the named arguments (#21182).

plan 8;

my @log;
class P { has $.a; method BUILD(:$!a) { @log.push: self.^name } }
class Q is P { has $.b; has $.c = 7 }

my $q = Q.new(a => 1, b => 2);
is-deeply @log, ['Q', 'Q'], 'the inherited method BUILD runs once per class';
is $q.a, 1, 'it binds the named argument';
nok $q.b.defined, 'the inheriting class attribute is not set from the named argument';
is $q.c, 7, 'an attribute default still applies';

@log = ();
class R is P { has $.d; submethod BUILD(:$!d) { @log.push: 'R-own' } }
my $r = R.new(a => 3, d => 4);
is-deeply @log, ['R', 'R-own'], 'a class with its own submethod BUILD runs that instead';
is "{$r.a} {$r.d}", '3 4', '... and both layers bind';

@log = ();
my $p = P.new(a => 5);
is-deeply @log, ['P'], 'the declaring class runs it once';
is $p.a, 5, '... and binds the named argument';
