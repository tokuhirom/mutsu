use Test;

# A WhateverCode and the left side of `xx` are no scopes: a variable
# declared there belongs to the block around (#24254).

plan 20;

{
    my $s = (* + (state $x = 5)).(2);
    is $s, 7, 'the value of the closure';
    is $x, 5, 'the block reads the variable';
}

my @sums = (1, 2, 3).map(* + (state $n += 2));
is-deeply @sums, [3, 6, 9], 'one variable for all calls';
is $n, 6, 'and for the scope around';

my @seen = (1, 2).map(* + (state $mine++));
is $mine, 2, 'an increment';

sub f { my $s = (* + (state $x = 5)).(2); $x++ }
f();
is f(), 6, 'the variable of a sub keeps its value';

my &g = * + (state $init = 5);
g(1); $init = 9;
is g(1), 10, 'the initializer runs once';

is-deeply ((state $r += 5) xx 3).List, (5, 10, 15), 'one variable for all repetitions';
is $r, 15, 'which the scope around reads';
is-deeply ((state $i = 5)++ xx 3).List, (5, 6, 7), 'with an initializer';
my $count = 3;
is-deeply ((++state $k) xx $count).List, (1, 2, 3), 'a count known at run time';
sub again { ((state $z += 5) xx 2).List }
again();
is-deeply again(), (15, 20), 'it keeps its value between calls';
is-deeply ((state @a).push(1).elems xx 3).List, (1, 2, 3), 'an array';

is-deeply ((my $summed += 5) xx $count).List, (5, 10, 15), 'a my variable is one for all repetitions too';
is $summed, 15, 'which the scope around reads';
my @arrays = (my @m = $++, 1) xx $count;
is-deeply @arrays, [[2, 1], [2, 1], [2, 1]], 'an array';
is-deeply ((my Int $typed = 4)++ xx $count).List, (4, 4, 4), 'a my variable is set each time';
is $typed, 5, 'and changed after that';
is-deeply ((my $lazy += 1) xx *)[^3], (1, 2, 3), 'in an endless list';
my @hashes = (my %h = a => $++) xx $count;
is-deeply @hashes, [{ a => 2 }, { a => 2 }, { a => 2 }], 'a hash';
