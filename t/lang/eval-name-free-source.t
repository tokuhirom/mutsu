use Test;
plan 7;
# An EVAL string with no name in it (only numbers and operators) skips the
# caller's name lookups and the undeclared-name checks (#22586).
sub postfix:<!>(UInt:D $n) { [*] 1..$n }
is EVAL('3!+4e0*2'), 14e0, 'numbers, operators and a user postfix';
is-approx EVAL('(1 + 2) * 3.5e-2'), 0.105e0, 'parens and a signed exponent';
throws-like { EVAL '4e0!' }, X::TypeCheck::Binding::Parameter, 'a typed operator still refuses its argument';
throws-like { EVAL '1 +' }, X::Comp, 'a syntax error is still reported';
$_ = 5;
is EVAL('$_ + 1'), 6, 'a source with a variable takes the full path';
sub foo { 42 }
is EVAL('foo() + 1'), 43, 'a bare word takes the full path';
is EVAL('2e0'), 2e0, 'an exponent literal alone';
