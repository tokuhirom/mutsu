use Test;

# A grammar written in expression position takes the same `is` / `does`
# clauses as a grammar statement (`my $g = grammar G does R { }`). It used to
# be a parse error ("Two terms in a row").

plan 7;

role R { token word { \w+ } }

my $g = grammar G does R { token TOP { <word> } };
is $g.^name, 'G', 'a named grammar expression with does';
is ~$g.parse('abc')<word>, 'abc', 'the composed role supplies its token';
ok $g ~~ Grammar, 'with only a does clause, Grammar is still the parent';

grammar Base { token TOP { \d+ } }
my $h = grammar H is Base { };
is ~$h.parse('42'), '42', 'an is clause names the parent grammar';
ok $h ~~ Base, 'and the grammar inherits it';

my $a = grammar :: does R { token TOP { <word> } };
is ~$a.parse('xy'), 'xy', 'an anonymous grammar expression with does';

my Grammar $typed = grammar TG does R { };
ok $typed ~~ R, 'assigned to a Grammar-typed variable';
