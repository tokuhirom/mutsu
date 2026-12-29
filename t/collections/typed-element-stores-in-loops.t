use Test;

plan 46;

# A store into a typed or native array element from a loop: a value the element
# type takes unchanged is written directly, any other is checked, wrapped or
# refused.

{
    my int @a = 0 xx 5;
    for ^500 -> $i { @a[$i % 5] = $i }
    is @a.join(','), '495,496,497,498,499', 'int: stores from a loop';
    is @a.^name, 'array[int]', 'int: still native';
    my num @n = 0e0 xx 3;
    for ^500 -> $i { @n[$i % 3] = $i / 2e0 }
    is @n.join(','), '249,249.5,248.5', 'num: stores from a loop';
    isa-ok @n[0], Num, 'num: the element is a Num';
    my str @s = '' xx 3;
    for ^300 -> $i { @s[$i % 3] = "k$i" }
    is @s.join(','), 'k297,k298,k299', 'str: stores from a loop';
    my Int @t = 0 xx 3;
    for ^300 -> $i { @t[$i % 3] = $i * 10000000000000000000 }
    is @t[2], 299 * 10000000000000000000, 'Int: a big value';
    my Num @m = 0e0 xx 3;
    for ^300 -> $i { @m[$i % 3] = $i.Num }
    is @m.join(','), '297,298,299', 'Num: stores from a loop';
}

{
    my int8 @a = 0 xx 2;
    for ^300 -> $i { @a[0] = $i }
    is @a[0], 43, 'int8: a value out of range wraps';
    my uint8 @u = 0 xx 2;
    for ^300 -> $i { @u[0] = $i; @u[1] = -$i }
    is @u.join(','), '43,213', 'uint8: out of range and negative';
    my uint @w = 0 xx 2;
    for ^300 -> $i { @w[0] = $i; @w[1] = -1 - $i }
    is @w[0], 299, 'uint: in range';
    is @w[1], 18446744073709551316, 'uint: a negative value wraps';
    my num32 @f = 0e0 xx 1;
    for ^300 { @f[0] = 0.1e0 }
    isnt @f[0], 0.1e0, 'num32: the value is rounded';
    is-approx @f[0], 0.1e0, 1e-6, 'num32: to the nearest one';
}

{
    my int @a;
    for ^200 -> $i { @a[$i] = $i }
    is @a.elems, 200, 'int: grown one element at a time';
    is @a.sum, 19900, '... with every value';
    my int @g;
    for ^100 -> $i { @g[$i * 2] = 1 }
    is @g.elems, 199, 'int: grown over gaps';
    is @g[1], 0, '... which hold 0';
    my Int @h;
    for ^100 -> $i { @h[$i * 2] = 1 }
    is @h.elems, 199, 'Int: grown over gaps';
    nok @h[1].defined, '... which are undefined';
    ok @h[2]:exists, 'a stored element exists';
    nok @h[1]:exists, 'a gap does not';
    my int @p;
    for ^200 -> $i { @p.push($i) }
    is @p.sum, 19900, 'int: push from a loop';
    my int8 @q;
    for ^200 -> $i { @q.push($i) }
    is @q[199], -57, 'int8: a pushed value wraps';
}

{
    my Int @a = 0 xx 3;
    my $done = 0;
    throws-like { for ^300 -> $i { @a[0] = $i == 250 ?? 1.5 !! $i; $done = $i } },
        X::TypeCheck::Assignment, 'Int: a Rat is refused in mid-loop';
    is @a[0], 249, '... and the last good value stays';
    is $done, 249, '... at the iteration that failed';
    my int @i = 0 xx 3;
    throws-like { for ^300 -> $i { @i[1] = $i == 250 ?? 'x' !! $i } },
        X::TypeCheck, 'int: a Str is refused';
    is @i[1], 249, '... and the last good value stays';
    my num @n = 0e0 xx 3;
    throws-like { for ^300 -> $i { @n[1] = $i == 250 ?? 1 !! 2e0 } },
        X::TypeCheck, 'num: an Int is refused';
    is @n[1], 2, '... and the last good value stays';
    my Num @m = 0e0;
    throws-like { for ^300 -> $i { @m[0] = $i } }, X::TypeCheck::Assignment,
        'Num: an Int is refused';
}

{
    subset Even of Int where * %% 2;
    my Even @e = 0 xx 2;
    for ^100 -> $i { @e[0] = $i * 2 }
    is @e[0], 198, 'a subset takes what it accepts';
    dies-ok { for ^100 -> $i { @e[0] = $i } }, '... and refuses the rest';
    is @e[0], 0, '... at the first one';
    my Int() @c = 0 xx 2;
    for ^100 -> $i { @c[0] = "$i" }
    is @c[0], 99, 'a coercion type coerces';
    isa-ok @c[0], Int, '... to its type';
    my Int @d is default(7);
    for ^100 -> $i { @d[2] = $i }
    is @d[0], 7, 'a default fills the gaps';
    is @d[2], 99, '... beside the stored element';
}

{
    my int @a = 0 xx 4;
    my @b := @a;
    for ^300 -> $i { @b[1] = $i }
    is @a[1], 299, 'a store through a bound name';
    throws-like { for ^3 { @b[1] = 'x' } }, X::TypeCheck, '... keeps the element type';
    my int @c = 0 xx 4;
    my &put = -> $k, $v { @c[$k] = $v };
    put($_ % 4, $_) for ^300;
    is @c.join(','), '296,297,298,299', 'a store into a captured array';
    sub fill(@x) { for ^300 -> $i { @x[2] = $i } }
    fill(@c);
    is @c[2], 299, 'a store into a parameter';
    my int @s = 0 xx 4;
    my $sum = 0;
    for ^300 -> $i { @s[$i % 4] = $i; $sum += @s[$i % 4] }
    is $sum, 44850, 'store and read in one loop';
    my int @m = 1 xx 4;
    for ^100 { @m[1] += 2 }
    is @m[1], 201, 'an increment of a native element';
    is (@m[0] = 5), 5, 'the value of a store';
}

{
    my int @a = 0 xx 4;
    await (^4).map: -> $t { start { for ^500 -> $i { @a[$t] = $i } } };
    is @a.join(','), '499,499,499,499', 'stores from four threads';
}
