use lib 't/lib';
use Test;

# A module whose packages declare their methods with a declarator slang and
# compose through a declarator HOW (Qwiratry's `Aggregate::Sum` and its
# `aggsub`) gives its importer working packages: each action ran for the
# module's own parse, before its package composed. Checked against rakudo
# (RakuAST frontend).

use DeclaratorSlangUser;

plan 4;

is Greeting.hello, 'hi', 'a slang-declared method runs';
is Greeting.HOW.collected.join(','), 'hello', 'its package collected only its own routine';
is Farewell.HOW.collected.join(','), 'bye', 'and so did the next package';
is Farewell.bye, 'bye', 'whose method runs too';
