use Test;

plan 5;

# `EVAL` of literal expressions and operators declared around it.
sub postfix:<!>(Int $n) { [*] 1 .. $n }
is EVAL('3!+4'), 10, 'a postfix operator';
is EVAL('34e0-5!'), -86, 'after a literal with an exponent';
is EVAL('7'), 7, 'a lone literal';
is EVAL('(* + 1) o (* * 2)')(5), 11, 'a composition of whatever code';
is EVAL('3 + (4 * 2) ** 2'), 67, 'nested groups';
