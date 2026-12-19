use Test;

plan 9;

# `.map` checks its callback by looking at it in place (#22833), and `===`
# answers True for the same word before any structural comparison.
my &f = sub ($x) { $x * 2 } but role { method tag { 'r' } };
is-deeply (1, 2).map(&f).List, (2, 4), 'a role-mixed sub is a valid map callback';
is-deeply (1, 2).map(* + 1).List, (2, 3), 'a WhateverCode callback';
throws-like { (1, 2).map(42).eager }, X::Cannot::Map, 'a non-callable callback is refused';
throws-like { (1, 2).map(42).eager }, X::Cannot::Map,
    message => /'Cannot map a List using ' "'42'"/, 'with the value in the message';

ok NaN === NaN, 'NaN is identical to NaN';
my $n = NaN;
ok $n === $n, 'a variable is identical to itself';
nok 0e0 === -0e0, 'positive and negative zero are not identical';

my @a = 1, 2;
@a.map({ $_ + 1 }).eager;
is-deeply @a, [1, 2], 'a map that only reads its topic leaves the source alone';
my @b = 1, 2;
@b.map({ $_++ }).eager;
is-deeply @b, [2, 3], 'a map that writes its topic writes the source';
