use Test;

plan 11;

# `k => v` in the argument list of a reduction is a named argument, which the
# reduction ignores (#23455, #23456).
is ([+] 1, 2, k => 3), 3, 'a fat-arrow pair is not summed';
is ([+] 1, 2, :k), 3, 'nor is a colon pair';
is ([+](1, 2, k => 3)), 3, 'nor one in parentheses';
is ([+] k => 3), 0, 'named arguments alone reduce nothing';
is ([+] (4, 5), k => 3), 2, 'one list beside them is one item';
my @d = 7, 8, 9;
is ([+] @d, k => 3), 3, 'and so is an array';
is-deeply ([,] 1, a => 2), (1,), '[,] drops them too';
is-deeply ([,] 1, (a => 2)), (1, :a(2)), 'a parenthesized pair is a value';
is-deeply ([\+] 1, 2, a => 2).List, (1, 3), 'a triangle reduction';

my @seen;
is ([+] 1, 2, k => @seen.push(3)), 3, 'a computed named argument';
is-deeply @seen, [3], 'is computed';
