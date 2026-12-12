use Test;

# `while COND -> %r` / `-> @a` binds a fresh parameter on every iteration, so a
# `take %r` / `push(%r)` keeps each iteration's value (#21365, DBIish's
# `allrows(:array-of-hash)`). Expected answers are rakudo 2026.11's.

plan 4;

{
    my @src = {a => 1}, {a => 2};
    my $i = 0;
    sub nx { $i < 2 ?? @src[$i++].clone !! % }
    my @x;
    while nx() -> %r { @x.push(%r) }
    is-deeply @x, [{a => 1}, {a => 2}], 'while -> %r keeps each iteration\'s hash';
}

{
    my @src = {a => 1}, {a => 2};
    my $i = 0;
    sub nx2 { $i < 2 ?? @src[$i++].clone !! % }
    my @g = gather { while nx2() -> %r { take %r } };
    is-deeply @g, [{a => 1}, {a => 2}], 'take %r in a while -> %r loop';
}

{
    my @s = [1, 2], [3];
    my $j = 0;
    sub ny { $j < 2 ?? @s[$j++] !! () }
    while ny() -> @a { @a.push(9) }
    is-deeply @s, [[1, 2, 9], [3, 9]], 'while -> @a still binds the condition\'s array';
}

{
    my $n = 0;
    my @seen;
    while $n < 3 && ($n++,) -> @a { @seen.push(@a.elems) }
    is-deeply @seen, [1, 1, 1], 'a list condition binds an @ parameter each time';
}
