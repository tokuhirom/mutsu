use Test;
use nqp;

# A metaobject's `archetypes` is one shared instance per kind, as in Rakudo:
# building a fresh one per call was ~6k instructions (#15688).

plan 7;

class Foo { }
class Bar { }
role R { }
subset S of Int;

ok nqp::eqaddr(Foo.HOW.archetypes, Foo.HOW.archetypes), 'the same class answers the same instance';
ok nqp::eqaddr(Foo.HOW.archetypes, Bar.HOW.archetypes), 'two classes share it';
nok nqp::eqaddr(S.HOW.archetypes, Foo.HOW.archetypes), 'a subset has its own';
ok Foo.HOW.archetypes.nominal, 'a class is nominal';
nok S.HOW.archetypes.nominal, 'a subset is not';
ok R.HOW.archetypes.composable, 'a role is composable';
nok Foo.HOW.archetypes.composable, 'and the shared class instance is not made composable by it';
