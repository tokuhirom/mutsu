use Test;

# Constants of one name in two routines are two constants (#25228, NCurses).

plan 7;

sub first-lib  { constant LIB = "p"; LIB }
sub second-lib { constant LIB = "m"; LIB }
is first-lib, 'p', 'the first routine\'s';
is second-lib, 'm', 'the second routine\'s';
is first-lib, 'p', 'the first\'s again';

my &a = { constant KEY = 1; KEY };
my &b = { constant KEY = 2; KEY };
is-deeply (b(), a(), b()), (2, 1, 2), 'the same for closures';

class C { method a { constant M = 1; M }; method b { constant M = 2; M } }
is-deeply (C.a, C.b, C.a), (1, 2, 1), 'and methods';

sub outer { sub inner { constant L = 1; L }; constant L = 2; L ~ inner }
is outer, '21', 'and a nested routine';
is outer, '21', 'on a second call too';
