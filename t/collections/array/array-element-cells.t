# `for @a { $_++ }`, `@a.kv`, a kept `@a.sort` and friends hand out the
# containers of the array's elements. Reads and stores afterwards, in short
# and in hot loops, keep meaning the same.
use Test;

plan 38;

# Nothing keeps the containers.
{
    my @a = 3, 1, 2;
    for @a { $_++ }
    my $s = 0;
    for ^3000 { $s += @a[0] + @a[2] }
    is $s, 21000, 'reads in a hot loop after a writing loop';
    for ^3000 -> $i { @a[1] = $i }
    is-deeply @a, [4, 2999, 3], 'stores in one';
    for @a <-> $x { $x += 1 }
    $s = 0;
    for ^300 { for @a -> $x { $s += $x } }
    is $s, 300 * 3009, 'a loop over it';
    for @a.kv -> $i, $x { $s = $x }
    for ^300 { for @a { $s += $_ } }
    is $s, 4 + 300 * 3009, 'a loop over it, by topic';
    @a.push(7);
    is @a.sum, 3016, 'grown';
}

# A variable bound to an element shares it, whichever loop writes.
{
    my @a = 1, 2, 3;
    my $x := @a[0];
    for @a { $_++ }
    my $s = 0;
    for ^3000 -> $i { @a[0] = $i; $s += $x }
    is $s, 4498500, 'the variable sees each store';
    $s = 0;
    for ^3000 -> $i { $x = $i; $s += @a[0] }
    is $s, 4498500, 'the element sees each store';
    for @a -> $y { $s = $y }
    $x = 50;
    is @a[0], 50, 'still bound after a reading loop';
    @a[0] = 51;
    is $x, 51, '... both ways';
}

# One in the middle, the others free.
{
    my @a = 1, 2, 3;
    my $x := @a[1];
    for @a { $_++ }
    for ^10 { for @a -> $y { } }
    $x = 9;
    is-deeply @a, [2, 9, 4], 'bound in the middle';
    my $s = 0;
    for ^2000 -> $i { @a[1] = $i; $s += $x }
    is $s, 1999000, '... in a hot loop';
}

# Kept elements.
{
    my @a = 3, 1, 2;
    my $sorted = @a.sort;
    my @pairs = @a.pairs;
    for ^10 { for @a -> $y { } }
    @a[0] = 10;
    is @pairs[0].value, 10, 'a kept Pair sees the store';
    @pairs[1].value = 11;
    is @a[1], 11, '... and stores';
    my @b := @a;
    for @b { $_++ }
    for @a -> $y { }
    is-deeply @b, [11, 12, 3], 'another name for the array';
    my @c = @a;
    for @a -> $y { }
    @c[0] = 0;
    is @a[0], 11, 'a copy has its own';
    is $sorted.elems, 3, 'the kept Seq';
}

# Two arrays sharing an element.
{
    my @a = 1, 2, 3;
    my @b = 4, 5, 6;
    @b[0] := @a[1];
    for @a { $_++ }
    my $s = 0;
    for ^2000 -> $i { @a[1] = $i; $s += @b[0] }
    is $s, 1999000, 'a store through one array is read through the other';
    @b[0] = 5;
    is @a[1], 5, 'and back';
}

# Two hashes, and a hash with a variable.
{
    my %h = 1 => 1, 2 => 2;
    my $x := %h<1>;
    my $s = 0;
    for ^3000 -> $i { %h{1} = $i; $s += $x }
    is $s, 4498500, 'a hash element and its variable';
    $s = 0;
    for ^3000 -> $i { $x = $i; $s += %h{1} }
    is $s, 4498500, '... the other way';
    my %k = k1 => 1, k2 => 2;
    my $y := %k<k1>;
    my $n = 1;
    $s = 0;
    for ^3000 -> $i { %k{"k$n"} = $i; $s += $y }
    is $s, 4498500, '... with a built key';
}

# Elements that are not plain numbers.
{
    my @a = 'a', 1.5, True, 2e0, 2 ** 70, [1, 2], { x => 1 }, Int, Any, (1, 2);
    my $before = @a.raku;
    for @a <-> $x { my $t = $x; $x = $t }
    for @a -> $y { }
    is @a.raku, $before, 'every kind survives';
    @a[5].push(3);
    is-deeply @a[5], [1, 2, 3], 'an array element is still itself';
    @a[7] = 4;
    is @a[7], 4, 'a type object replaced';
    @a[0] ~= 'b';
    is @a[0], 'ab', 'a string';
}

# Holes and deleted elements.
{
    my @a;
    @a[3] = 1;
    for @a.kv -> $i, $x { }
    for @a -> $y { }
    is @a[1]:exists, False, 'a hole stays one';
    @a[0] = 1;
    @a[0]:delete;
    for @a -> $y { }
    is @a[0]:exists, False, 'a deleted one too';
}

# Rules of the array or of the element stay in force.
{
    my Int @t = 1, 2;
    for @t { $_++ }
    for @t -> $y { }
    throws-like { @t[0] = 'x' }, X::TypeCheck::Assignment, 'typed';
    is-deeply @t.List, (2, 3), '... unchanged';
    my @d is default(7) = 1, 2;
    for @d { $_++ }
    for @d -> $y { }
    @d[0] = Nil;
    is @d[0], 7, 'is default';
    my @a = 1, 2;
    @a[0] := 5;
    for @a -> $y { }
    dies-ok { @a[0] = 6 }, 'a bound value is readonly';
    is @a[0], 5, '... and stays';
    my Int $typed = 1;
    my @c = 1, 2;
    @c[0] := $typed;
    for @c -> $y { }
    throws-like { @c[0] = 'x' }, X::TypeCheck::Assignment, 'a typed variable as element';
    my @l := (1, 2);
    for @l -> $y { }
    dies-ok { @l[0] = 2 }, 'a List stays immutable';
}

# A loop inside a loop over the same array.
{
    my @a = 1, 2, 3;
    for @a -> $x is rw { for @a -> $y { }; $x += 10 }
    is-deeply @a, [11, 12, 13], 'the outer loop still writes through';
    for @a { for @a -> $y { }; $_ += 10 }
    is-deeply @a, [21, 22, 23], '... by topic';
}

# In a routine and in a closure.
{
    sub bump(@x) { for @x { $_++ }; my $s = 0; for @x -> $y { $s += $y }; $s }
    my @a = 1, 2, 3;
    my $t = 0;
    $t += bump(@a) for ^20;
    is $t, 20 * 6 + 3 * 210, 'an array argument';
    my &f = { for @a -> $y { }; @a[0] = 1; @a[0]++; @a[0] };
    f() for ^20;
    is @a[0], 2, 'a captured array';
}
