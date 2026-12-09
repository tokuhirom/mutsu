use Test;

plan 3;

# A class the parse composes (ADR-19959) runs its declaration while the
# program is parsed; that run's topic is its own. The declaration's value
# leaked into the unit's `$_`, so a block ahead of it saw the class
# (roast/S02-types/nil.t, `$_ is by default Any`).

{ ok $_ === Any, 'a block sees the default topic' }
{ ok $/ === Nil, 'and the default match' }
{ my class TopicKeeper { has $!e; method set($a) { $!e = $a } } }
class OurTopicKeeper { has $.v }
ok $_ === Any, 'the unit topic after the declarations';
