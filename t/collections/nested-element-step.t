use Test;

# `@a[$i][$j]++` and the like step the element in place when every row on the
# way is an ordinary array or hash; anything else takes the general form. The
# answers are the same either way.

plan 54;

# Arrays, hashes and both.
{
    my @a = [0, 0], [0, 5];
    for ^3 { @a[1][1]++ }
    is-deeply @a, [[0, 0], [0, 8]], 'array of arrays';
    is-deeply (^2).map({ @a[1][1]++ }).List, (8, 9), 'postfix answers the old value';
    is-deeply (^2).map({ ++@a[1][1] }).List, (11, 12), 'prefix answers the new value';
    is-deeply (^2).map({ @a[1][1]-- }).List, (12, 11), 'postfix --';
    is-deeply (^2).map({ --@a[1][1] }).List, (9, 8), 'prefix --';
    my %h = a => { x => 1 }, b => [1, 2];
    for ^2 { %h<a><x>++; %h<b>[1]--; ++%h<a><new> }
    is-deeply %h, %(a => { x => 3, new => 2 }, b => [1, 0]), 'hash of hashes and of arrays';
    my @m = { k => [0, [1, 2]] },;
    for ^3 { @m[0]<k>[1][0]++ }
    is-deeply @m[0]<k>, [0, [4, 2]], 'four levels';
    my ($i, $j, $k) = 1, 0, 'x';
    for ^2 { @a[$i][$j]++; %h<a>{$k}++; %h{$k}{$i}++ }
    is @a[1][0], 2, 'variable subscripts';
    is %h<a><x>, 5, 'variable key';
    is-deeply %h<x>, { 1 => 2 }, 'an Int as a key, made on the way';
}

# What is missing is made, as before.
{
    my @a;
    @a[2][1]++ for ^2;
    is @a[2][1], 2, 'a missing row';
    is @a.elems, 3, 'the array grows';
    my %h;
    %h<a><b><c>++ for ^2;
    is %h<a><b><c>, 2, 'missing hashes';
    my @b = [1],;
    @b[0][3]++;
    is-deeply @b[0][3], 1, 'past the end of a row';
    is @b[0].elems, 4, 'which grows';
    is-deeply @b[0][5]++, 0, 'and answers 0';
}

# Values that are no machine integer.
{
    my @a = [1.5, 'a9', True, 9223372036854775807, Int], ;
    @a[0][0]++; @a[0][1]++; @a[0][2]++; @a[0][3]++; @a[0][4]++;
    is-deeply @a[0], [2.5, 'b0', True, 9223372036854775808, 1], 'Rat, Str, Bool, big Int, undefined';
    @a[0][3]--;
    is @a[0][3], 9223372036854775807, 'back';
    my $o = class { method succ { 'next' } }.new;
    @a[0][0] = $o;
    @a[0][0]++;
    is @a[0][0], 'next', 'an object steps by its own succ';
}

# Rows with a type, a default or a shape of their own.
{
    my Int @t = 1, 2;
    my @a = @t, ;
    @a[0] := @t;
    @a[0][1]++ for ^2;
    is @t[1], 4, 'an Int row';
    subset Small of Int where * < 5;
    my Small @s = 3, 3;
    @a[0] := @s;
    my $died = 0;
    for ^3 { try { @a[0][0]++; 1 } // $died++ }
    is @s[0], 4, 'a subset row stops at its limit';
    is $died, 2, 'and refuses the rest';
    my @d is default(10);
    @a[0] := @d;
    @a[0][2]++;
    is @d[2], 11, 'a row with a default';
    my int @n = 5, 6;
    @a[0] := @n;
    @a[0][1]++;
    is @n[1], 7, 'a native row';
    my @shaped[2;2] = (1, 2), (3, 4);
    my @g = [@shaped,];
    @g[0] := @shaped;
    @g[0][1;1]++;
    is @shaped[1;1], 5, 'a shaped row';
    my %typed{Int} = 1 => 1;
    my @k = 0,;
    @k[0] := %typed;
    @k[0]{1}++;
    is-deeply %typed{1}, 2, 'a hash keyed by Int';
    is-deeply %typed.keys.List, (1,), 'keeps its Int key';
}

# Rows that cannot be changed.
{
    my @a = (1, 2), ;
    dies-ok { @a[0][1]++ }, 'an element of a List';
    is-deeply @a[0], (1, 2), 'is unchanged';
    my @b = [1, 2], ;
    @b[0][1] := 7;
    dies-ok { @b[0][1]++ }, 'an element bound to a value';
    is @b[0][1], 7, 'is unchanged';
    my $x = 3;
    @b[0][0] := $x;
    @b[0][0]++ for ^2;
    is $x, 5, 'an element bound to a variable steps the variable';
}

# Rows shared with a variable, copied rows.
{
    my @row = 1, 2;
    my @a = 0, 0;
    @a[0] = @row;
    @a[0][0]++;
    is-deeply @row, [2, 2], 'a row stored from a variable is that array';
    my @copy = @a[0].clone, ;
    @copy[0][0]++;
    is @row[0], 2, 'a cloned one is not';
    my $r := @a[0];
    @a[0][1]++;
    is $r[1], 3, 'seen through a bound name';
    @a[0] = [7, 7];
    @a[0][1]++;
    is-deeply @row, [2, 3], 'a replaced row leaves the old one alone';
}

# Roots that are no plain array variable.
{
    my $s = [[1, 2], { a => 1 }];
    $s[0][1]++ for ^2;
    $s[1]<a>++ for ^2;
    is-deeply $s, $[[1, 4], { a => 3 }], 'a scalar that holds the array';
    my $fetched = 0;
    my $p := Proxy.new(FETCH => -> $ { $fetched++; $s }, STORE => -> $, $v { die });
    $p[0][0]++;
    is $s[0][0], 2, 'a variable bound to a Proxy';
    class C {
        has @.g is rw = [1, 2], [3, 4];
        has %!h = a => { b => 1 };
        method step { @!g[1][0]++; %!h<a><b>++; ++@!g[1][1] }
        method h { %!h }
    }
    my $o = C.new;
    my $other = C.new;
    is-deeply (^3).map({ $o.step }).List, (5, 6, 7), 'attributes';
    is-deeply $o.g, [[1, 2], [6, 7]], 'stepped';
    is $o.h<a><b>, 4, 'the hash too';
    is-deeply $other.g, [[1, 2], [3, 4]], 'of that object only';
    $o.g[0][1]++ for ^2;
    is $o.g[0][1], 4, 'through an accessor';
    my @c = [0], ;
    my &f = { @c[0][0]++ };
    f() for ^3;
    is @c[0][0], 3, 'in a closure';
    sub rec($n) { @c[0][0]++; rec($n - 1) if $n }
    rec(4);
    is @c[0][0], 8, 'in a sub';
}

# Subscripts that are evaluated once, negative and WhateverCode ones.
{
    my @a = [0, 0, 0], ;
    my $n = 0;
    @a[0][$n++]++ for ^3;
    is-deeply @a[0], [1, 1, 1], 'a subscript with an effect runs once';
    @a[0][*-1]++;
    is @a[0][2], 2, '*-1';
    dies-ok { my $m = -1; @a[0][$m]++ }, 'a negative one';
    my $key = '1';
    @a[0][$key]++;
    is @a[0][1], 2, 'a Str index';
}

# A subscript operator of the program's own.
{
    my class Row { has @.v = 0, 0; method AT-POS($i) is raw { @!v[1 - $i] } }
    my @a = Row.new, ;
    @a[0][0]++ for ^2;
    is-deeply @a[0].v, [0, 2], 'AT-POS answers';
    my class H { has %.v; method AT-KEY($k) is raw { %!v{$k.uc} } }
    my @h = H.new, ;
    @h[0]<a>++ for ^2;
    is-deeply @h[0].v, { A => 2 }, 'AT-KEY answers';
}

# Several threads, each on a row of its own.
{
    my @a = (^4).map: { [0, 0] };
    await (^4).map: -> $i { start { my @r := @a; for ^500 { @r[$i][1]++ } } };
    is-deeply @a.map(*[1]).List, (500, 500, 500, 500), 'rows stepped by threads';
}

{
    my @a = [1, 2], ;
    my $sum = 0;
    for @a[0].list { $sum += $_; @a[0][1]++ if $_ == 1 }
    is $sum, 4, 'a step while the row is iterated';
    my @w = [0, 0], ;
    { @w[0][0]++ } while @w[0][0] < 5;
    is @w[0][0], 5, 'as a statement in a loop';
}
