use Test;

# #22971: a statement modifier opens no scope, so a term it declares (an
# enum's values, a sigilless variable) is visible for the rest of the
# enclosing statement list.

plan 3;

my enum E <a b> if 1;
is a, 'a', 'an enum declared under `if` declares its values';

my enum F <c d> if 0;
is d, 'd', 'even when the condition is false';

my \x = 5 if 1;
is x, 5, 'a sigilless variable under `if`';
