use Test;

# A routine named like a statement prefix (`eager`, `lazy`, ...) is called
# where no whitespace follows the word, as a sigilless term of that name
# is (#19364): `say(eager)` calls `sub eager`. It was a parse error
# ("Confused").
# Checked against rakudo.

plan 3;

sub eager() { 7 }
is (eager), 7, 'a parenthesized bare call';
is-deeply [eager, 1], [7, 1], 'followed by a comma';
sub lazy { 3 }
is lazy.succ, 4, 'followed by a method call';
