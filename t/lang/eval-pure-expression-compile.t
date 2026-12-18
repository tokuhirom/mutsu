use Test;
use MONKEY-SEE-NO-EVAL;
# A pure-expression EVAL unit compiles without the declaration pre-scans
# (ADR-22586 D6); debug builds compile it both ways and compare the ops.
plan 8;
sub postfix:<!>(Int $n) { [*] 1 .. $n }
sub infix:<avg>($a, $b) { ($a + $b) / 2 }
sub f($x) { $x * 10 }
is EVAL('1 + 2 * 3'), 7, 'operators';
is EVAL('(1 + 2) * 3'), 9, 'grouping';
is EVAL('3! + 4!'), 30, 'a user postfix';
is EVAL('2 avg 4'), 3, 'a user infix';
is EVAL('f(4) - 1'), 39, 'a routine call';
is EVAL("-5 + 2e0\n"), -3e0, 'a prefix minus and a trailing newline';
is EVAL('2 ** 10 div 3'), 341, 'power and integer division';
throws-like { EVAL('1 / 0').Str }, X::Numeric::DivideByZero, 'a failing value';
