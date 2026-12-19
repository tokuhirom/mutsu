use v6.e.PREVIEW;
use Test;

# Variants of the #22656 constructs that rakudo 2026.11 parses and mutsu
# rejected (#22772). Each expectation is rakudo's.

plan 38;

# A statement prefix with a modifier as a `given` topic, then a pointy block.
{
    my $seen;
    given gather take 1 for 1 -> @c { $seen = @c }
    is-deeply $seen.List, (1,), '`given gather take 1 for 1 -> @c { }`';
    given do 1 for 1, 2 { $seen = $_ }
    is-deeply $seen.List, (1, 1), '`given do 1 for 1, 2 { }`';
}

# A control block whose signature has more than the one bound parameter.
{
    my @seen;
    my $i = 0;
    while $i < 3 -> $a, $b? { @seen.push: ($a, $b.raku); $i++; last if $i == 2 }
    is-deeply @seen, [(True, 'Mu'), (True, 'Mu')], '`while COND -> $a, $b?`';
    my $n = 0;
    until $n -> $a, $b? { @seen = $a; $n = 1 }
    is-deeply @seen, [0], '`until COND -> $a, $b?`';
    given 5 -> $x, $y = 7 { @seen = $x + $y }
    is-deeply @seen, [12], '`given TOPIC -> $x, $y = 7`';
}

# `for` signatures the general pointy-block parser already knew.
{
    my @seen;
    for ([[2],],) -> [[$b]] { @seen.push: $b }
    is-deeply @seen, [2], '`for ... -> [[$b]]`';
    @seen = ();
    for 1, 2 -> |c { @seen.push: c[0] }
    is-deeply @seen, [1, 2], '`for ... -> |c`';
}

# The `S` metaoperator over a sequence infix.
{
    is-deeply (1 S... 2), (1, 2).Seq, '`1 S... 2`';
    is-deeply (1 S...^ 4), (1, 2, 3).Seq, '`1 S...^ 4`';
    is-deeply (* S... 2)(1), (1, 2).Seq, '`* S... 2` primes the whole sequence';
    is (* S&& 2)(1), 2, '`* S&& 2` primes the whole expression';
}

# The negate metaoperator on word logicals, alone and under `X`/`Z`.
{
    is (1 !or 0), False, '`1 !or 0`';
    is (0 !or 0), True, '`0 !or 0`';
    is (1 !xor 0), False, '`1 !xor 0`';
    is (0 !and 1), True, '`0 !and 1`';
    is-deeply (1 X!and 2), (False,).Seq, '`1 X!and 2`';
    is-deeply (1 X!&& 2), (False,).Seq, '`1 X!&& 2`';
    is-deeply (1 X!or 0), (False,).Seq, '`1 X!or 0`';
    is-deeply ((1, 0) Z!|| (0, 0)), (False, True).Seq, '`Z!||`';
}

# `%%` as an assignment metaoperator and a reduction.
{
    my $a = 4;
    $a %%= 2;
    is $a, True, '`$a %%= 2`';
    my $b = 4;
    $b [%%]= 3;
    is $b, False, '`$b [%%]= 3`';
    my @c = 4, 5;
    @c[1] %%= 5;
    is-deeply @c, [4, True], '`@c[1] %%= 5`';
    is ([%%] 12, 4, 2), False, '`[%%]` folds to the left, it does not chain';
    is ([%%] 12, 5, 1), True, '`[%%] 12, 5, 1`';
}

# v6.e loop values: an array composer after `last` / `next`.
{
    is-deeply (for ^1 { last [9] }), ([9],), '`last [9]`';
    is-deeply (for ^1 { next [9] }), ([9],), '`next [9]`';
}

# `keys` / `values` / `pairs` take a listop argument.
{
    is-deeply (keys -> { }), (0,).Seq, '`keys -> { }`';
    is (values -> { }).elems, 1, '`values -> { }`';
}

# `react` in term position.
{
    is-deeply (react { }), Nil, '`(react { })`';
}

# A `with` / `orwith` / `else` pointy block with several parameters is called
# with the tested value (#22807).
{
    my @seen;
    with Nil { } orwith 1 -> $v, $w? { @seen.push: ($v, $w.raku) }
    is-deeply @seen, [(1, 'Mu'),], '`orwith 1 -> $v, $w?`';
    @seen = ();
    with 2 -> $v, $w? { @seen.push: $v }
    is-deeply @seen, [2], '`with 2 -> $v, $w?`';
    @seen = ();
    with Nil { } else -> $v, $w? { @seen.push: $v.raku }
    is-deeply @seen, ['Nil'], '`else -> $v, $w?`';
    throws-like { with Nil { } orwith 1 -> $v, $w { } }, X::AdHoc,
        message => /'Too few positionals'/, 'a required second parameter dies';
    is (with 2 -> $v, $w? { $v * 10 }), 20, 'its value';
    @seen = ();
    with Nil { } orwith 1 -> |c { @seen.push: c[0] }
    is-deeply @seen, [1], '`orwith 1 -> |c`';
}

# `.=method` at the start of a statement, then a symbolic logical infix (#22807).
{
    $_ = 1; .=succ && 1;
    is $_, 2, '`.=succ && 1`';
    $_ = 1; .=succ || 1;
    is $_, 2, '`.=succ || 1`';
    $_ = 1; .=succ // 1;
    is $_, 2, '`.=succ // 1`';
}
