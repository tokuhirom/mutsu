use Test;

# Which candidate a `uint` argument picks: no `int` parameter takes it, and an
# operation on it is an `Int` (#23866).

plan 13;

multi two(int $) { 'int' }
multi two(Int $) { 'Int' }
multi three(int $) { 'int' }
multi three(uint $) { 'uint' }
multi three(Int $) { 'Int' }

my uint $u = 3;
my uint @u = 1, 2;
my int $n = 2;

is two($u), 'Int', 'a uint variable beside int and Int';
is two($u + 1), 'Int', 'an operation on it';
is two(($u)), 'Int', 'in parentheses';
is two(@u[0]), 'Int', 'an element of a uint array';
is two($u = 4), 'Int', 'an assignment';
is two($n + 1), 'int', 'an operation on an int';
is two($n + $u), 'Int', 'int + uint';

is three($u), 'uint', 'a uint variable beside a uint candidate';
is three($u + 1), 'Int', 'an operation on it';
is three($n), 'int', 'an int variable';
is three($n + 1), 'int', 'an operation on an int';
is three($n = 3), 'int', 'an assignment to an int';
is three(5), 'Int', 'a literal';
