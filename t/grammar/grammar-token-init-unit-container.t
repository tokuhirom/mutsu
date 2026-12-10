use Test;

# An INIT or CHECK in a code block of a grammar's token or rule runs among the
# unit's INITs, before the mainline, and reaches the unit's own containers
# (#20864). Each expectation was checked against rakudo.

plan 9;

my @a;
@a.push(0);
grammar G1 { token TOP { a { INIT @a.push('init') } } }
BEGIN @a.push('begin');
is-deeply @a, ['begin', 'init', 0], 'a run-time statement before the grammar, a BEGIN after it';

my @b;
@b.push(0);
grammar G2 { token TOP { b { INIT @b.push('init') } } }
is-deeply @b, ['init', 0], 'the INIT runs before the mainline';

my @c;
grammar G3 { token TOP { c { INIT @c.push('init') } } }
BEGIN @c.push('begin');
is-deeply @c, ['begin', 'init'], 'no run-time statement before the grammar';

my @d;
grammar G4 { my $x = 5; token TOP { d { INIT @d.push($x // 'static') } } }
is-deeply @d, ['static'], 'the INIT sees a grammar lexical at its static value';

my @e;
grammar G5 { token TOP { e { @e.push(INIT 'v') } } }
ok G5.parse('e'), 'a value-form INIT in a code block still parses';
is-deeply @e, ['v'], 'the code block reads the INIT value';

my @f;
INIT @f.push(1);
grammar G6 { rule TOP { f { INIT @f.push(2) } } }
INIT @f.push(3);
is-deeply @f, [1, 2, 3], "a rule's INIT runs in source order among the unit's";

my @g;
grammar G7 { token TOP { g { CHECK @g.push('check'); INIT @g.push('init') } } }
is-deeply @g, ['check', 'init'], 'a CHECK runs ahead of an INIT';

my $slash;
grammar G8 { token TOP { h { INIT $slash = $/.defined } } }
is $slash, False, 'an INIT sees the match variable undefined';
