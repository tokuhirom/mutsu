use Test;

# #22125: a `for @a` loop whose body assigns `@a` wholesale keeps iterating,
# and aliasing, the elements it started with, as rakudo's Array iterator does.
# Writes through the topic after the assignment reach the old elements, which
# nothing else holds, so the array keeps the assigned contents.

plan 14;

{
    my @b = 1, 2, 3, 4;
    for @b { if $_ == 1 { @b = 7, 8, 9, 6 }; $_ += 100 }
    is-deeply @b, [7, 8, 9, 6], 'assignment in the body: the new contents are untouched';
}

{
    my @c = 1, 2, 3;
    my @d = 4, 5, 6;
    for @c { if $_ == 1 { @c := @d }; $_ += 100 }
    is-deeply [@c, @d], [[4, 5, 6], [4, 5, 6]], 'rebinding in the body redirects nothing';
}

{
    my @e = 1, 2, 3;
    sub g() { @e = 5, 6, 7 }
    for @e { g() if $_ == 1; $_ *= 2 }
    is-deeply @e, [5, 6, 7], 'a callee assigning the array';
}

{
    my @b = 1, 2, 3, 4;
    my @seen;
    for @b { @seen.push($_); @b = 9 if $_ == 2 }
    is-deeply [@seen, @b], [[1, 2, 3, 4], [9]], 'the loop still sees every element it started with';
}

{
    my @b = 1, 2, 3;
    for @b -> $x is rw { @b = 7, 8, 9 if $x == 1; $x += 10 }
    is-deeply @b, [7, 8, 9], 'an is rw parameter';
}

{
    my @b = 1, 2, 3;
    for @b <-> $x { @b = 7, 8, 9 if $x == 1; $x += 10 }
    is-deeply @b, [7, 8, 9], 'a <-> parameter';
}

{
    my @b = 1, 2, 3;
    my @s;
    for @b { @s.push($_); if $_ == 1 { @b = 7, 8, 9; @b.push(10) } }
    is-deeply [@s, @b], [[1, 2, 3], [7, 8, 9, 10]], 'a push after the assignment is not seen';
}

{
    my @b = 1, 2;
    my @s;
    for @b { @s.push($_); @b.push(5) if $_ == 1 }
    is-deeply [@s, @b], [[1, 2, 5], [1, 2, 5]], 'a push alone is still seen';
}

{
    my @b = 1, 2, 3;
    my @s;
    for @b { @s.push($_); @b = () if $_ == 1 }
    is-deeply [@s, @b], [[1, 2, 3], []], 'emptying the array';
}

{
    my @b = 1, 2, 3;
    my @s;
    for @b -> $a { for @b -> $c { @s.push("$a$c"); @b = 4, 5, 6 if $a == 1 && $c == 1 } }
    is-deeply [@s.join(" "), @b], ["11 12 13 24 25 26 34 35 36", [4, 5, 6]],
        'nested loops: only the running ones keep the old elements';
}

{
    my @b = 1, 2, 3;
    my @s;
    for @b { @s.push($_); @b[2] = 30 if $_ == 1 }
    is-deeply [@s, @b], [[1, 2, 30], [1, 2, 30]], 'an element store is still seen';
}

{
    my @b = 1, 2, 3;
    my @s;
    for @b { @s.push($_); @b = 7, 8, 9 if $_ == 1; @b = 4, 5 if $_ == 2 }
    is-deeply [@s, @b], [[1, 2, 3], [4, 5]], 'a second assignment';
}

{
    my Int @b = 1, 2, 3;
    my @s;
    for @b { @s.push($_); @b = 7, 8, 9 if $_ == 1 }
    is-deeply [@s, @b.List], [[1, 2, 3], (7, 8, 9)], 'a typed array';
}

{
    sub f() { my @b = 1, 2, 3, 4; for @b { if $_ == 1 { @b = 7, 8, 9, 6 }; $_ += 100 }; @b.join(",") }
    my %r;
    %r{f()}++ for ^500;
    is-deeply %r, %("7,8,9,6" => 500), 'the same in a hot routine';
}
