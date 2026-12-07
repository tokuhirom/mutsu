use Test;

plan 6;

# A mark-exact level is syntax. Compiled matcher state for a related pattern
# must not turn this level into an ignore-mark match (or the reverse).
ok 'á' ~~ /:m \x[E1]/, 'a codepoint escape keeps its exact mark';
nok 'a' ~~ /:m \x[E1]/, 'the exact escape does not match a bare base';
ok 'a' ~~ /:m a/, 'an ordinary atom still ignores marks';
nok 'á' ~~ /:m \x[61]/, 'a codepoint escape does not ignore a subject mark';
ok 'á' ~~ /:m [:!m á]/, 'a scoped exact level matches its marked text';
nok 'a' ~~ /:m [:!m á]/, 'a scoped exact level rejects unmarked text';
