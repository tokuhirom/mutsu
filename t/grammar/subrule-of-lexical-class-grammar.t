use Test;

# `<Out::In::rule>` finds the `our grammar In` of a lexical class or package.

plan 3;

my class Out { our grammar In { token as { a+ } } }
ok 'aaa' ~~ /^ <Out::In::as> $/, 'in a my class';
nok 'bbb' ~~ /^ <Out::In::as> $/, 'the rule itself decides';

my package Pack { our grammar In { token bs { b+ } } }
ok 'bbb' ~~ /^ <Pack::In::bs> $/, 'in a my package';
