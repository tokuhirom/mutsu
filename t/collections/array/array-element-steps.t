use Test;

plan 38;

# `@a[$i]++` and kin, alone and in loops: an Int element steps in place, every
# other element steps as its type does.

{
    my @c = 0 xx 4;
    for ^1000 -> $i { @c[$i % 4]++ }
    is @c.join(','), '250,250,250,250', 'counting in a loop';
    for ^1000 -> $i { --@c[$i % 3] }
    is @c.join(','), '-84,-83,-83,250', 'counting down';
    is @c[3]++, 250, 'postfix ++ answers the old value';
    is ++@c[3], 252, 'prefix ++ answers the new value';
    is @c[3]--, 252, 'postfix -- answers the old value';
    is --@c[3], 250, 'prefix -- answers the new value';
    my @d;
    for ^300 -> $i { @d[$i % 7]++ }
    is @d.join(','), '43,43,43,43,43,43,42', 'elements that did not exist count from 0';
    my @g = 1, 2, 3;
    @g[5]++;
    is @g.elems, 6, 'a step past the end grows the array';
    nok @g[4]:exists, '... leaving a gap';
    is @g[5], 1, '... and counts from 0';
    @g[4]++;
    is @g[4], 1, 'a gap counts from 0';
}

{
    my @m = 1, 2.5, 3e0, 'a9', 'Az', True;
    @m[$_]++ for ^5;
    is @m[0, 1, 2].join(','), '2,3.5,4', 'an Int, a Rat and a Num';
    is @m[3], 'b0', 'a Str steps by .succ';
    is @m[4], 'Ba', '... with a carry';
    my @big = 9223372036854775806, 0;
    for ^4 { @big[0]++ }
    is @big[0], 9223372036854775810, 'past the 64-bit range';
    my @low = -9223372036854775807, 0;
    for ^4 { @low[0]-- }
    is @low[0], -9223372036854775811, '... downwards too';
    class C { has $.n; method succ { C.new(n => $!n + 10) } }
    my @o = C.new(n => 1), 1;
    for ^3 { @o[0]++ }
    is @o[0].n, 31, 'an object steps by its own .succ';
}

{
    my int @i = 0 xx 3;
    for ^500 -> $i { @i[$i % 3]++ }
    is @i.join(','), '167,167,166', 'a native int array';
    my int8 @b = 120 xx 2;
    for ^10 { @b[0]++ }
    is @b[0], -126, 'int8 wraps';
    my Int @t = 0 xx 3;
    for ^500 -> $i { @t[1]++ }
    is @t[1], 500, 'an Int array';
    subset Small of Int where * < 5;
    my Small @s = 0 xx 2;
    dies-ok { for ^10 { @s[0]++ } }, 'a subset refuses';
    is @s[0], 4, '... at its limit';
    my $l = (1, 2, 3);
    dies-ok { $l[0]++ }, 'a List element is not a container';
}

{
    my @a = 1, 2, 3;
    my @b := @a;
    for ^300 { @b[0]++ }
    is @a[0], 301, 'through a bound name';
    my $x := @a[1];
    for ^300 { @a[1]++ }
    is $x, 302, 'an element something is bound to';
    for @a -> $v is rw { $v++ }
    for ^300 { @a[2]++ }
    is @a.join(','), '302,303,304', 'after a loop over the elements';
    my @n = 0 xx 3;
    my &count = -> $k { @n[$k]++ };
    count($_ % 3) for ^300;
    is @n.join(','), '100,100,100', 'in a closure';
    is count(1), 100, '... which answers the old value';
    class H { has @.h = 0 xx 3; method hit($k) { @!h[$k]++ } }
    my $h = H.new;
    $h.hit($_ % 3) for ^300;
    is $h.h.join(','), '100,100,100', 'in an attribute';
    my @r is default(5) = 1, 2;
    @r[4]++;
    is @r[4], 6, 'a default is where an absent element counts from';
}

{
    # An iteration that leaves the fast path half way is not counted twice.
    my @c = 0 xx 3;
    my @w = 1 xx 300;
    @w[$_ * 50] = 2.5 for ^6;
    my $sum = 0;
    for ^300 -> $i { @c[1]++; $sum += @w[$i]; @c[2]-- }
    is @c.join(','), '0,300,-300', 'every step once';
    is $sum, 309, '... beside the other sums';
    my @d = 0 xx 3;
    for ^300 -> $i { @d[1]++; @d[1] = @w[$i] if $i == 299; @d[2]++ }
    is @d.join(','), '0,1,300', 'a step and a store of one element';
    my @e = 0 xx 2;
    for ^300 -> $i { @e[0]++; @e[1] = @e[0] * 2 }
    is @e.join(','), '300,600', 'a step and a read of one array';
    my @f = 0 xx 2;
    for ^300 -> $i { @f[0]++ if @f[0] < 100 }
    is @f[0], 100, 'a step under a test of the element';
    my @p = 0 xx 12;
    my $k = 0;
    while $k < 300 { my $j = 0; while $j < 3 { @p[$k % 4 * 3 + $j]++; $j++ }; $k++ }
    is @p.join(','), (75 xx 12).join(','), 'in nested loops';
}

{
    my @a = 0 xx 4;
    await (^4).map: -> $t { start { for ^500 { @a[$t]++ } } };
    is @a.join(','), '500,500,500,500', 'four threads, an element each';
    my @s = 0 xx 2;
    my $lock = Lock.new;
    await (^4).map: { start { for ^200 { $lock.protect: { @s[0]++ } } } };
    is @s[0], 800, 'four threads, one element under a lock';
}
