use Test;

# A sigilless parameter of `while`, `until` and `repeat` is the value of the
# condition itself: not itemized, and writable when it is a container.

plan 16;

{
    my @a = 1, 2;
    while @a -> \x { is x.raku, '[1, 2]', 'an array is not itemized'; last }
}
{
    my %h = a => 1;
    while %h -> \x { is x.raku, '{:a(1)}', 'a hash is not itemized'; last }
}
while (1, 2) -> \x { is x.raku, '(1, 2)', 'a list is not itemized'; last }
{
    my @a = 1, 2;
    while @a -> \x { my @b = x; is @b.elems, 2, 'an assignment from it takes the elements'; last }
}
{
    my @a = 1, 2;
    while @a -> $x { is $x.raku, '$[1, 2]', 'a scalar parameter itemizes'; last }
}
{
    my $x = 1;
    while $x -> \y { y = 0 }
    is $x, 0, 'an assignment writes the variable of the condition';
}
{
    my @a = 1, 2;
    while @a -> \x { x = 5, 6, 7; last }
    is @a.elems, 3, 'an assignment writes the array of the condition';
}
throws-like { while 1 -> \y { y = 2; last } }, X::Assignment::RO, 'a value refuses an assignment';
{
    my @s;
    my $i = 3;
    while $i-- -> \y { @s.push: { y } }
    is @s.map({ $_() }).join(' '), '3 2 1', 'a closure keeps the value of its iteration';
}
{
    my @seen;
    my $i = 3;
    while $i -> \y {
        my $j = 2;
        while $j -> \y { @seen.push: y; $j = 0 }
        @seen.push: y;
        $i = 0;
    }
    is @seen.join(' '), '2 3', 'nested loops have a parameter each';
}
{
    my @a = 1, 2;
    my @seen;
    my $n = 0;
    repeat while @a -> \x { @seen.push: x.raku; last if $n++ }
    is @seen.join(' '), 'Mu [1, 2]', 'repeat: Mu first, then the array itself';
}
{
    my @a = 1, 2;
    my @seen;
    my $n = 0;
    repeat while @a -> $x { @seen.push: $x.raku; last if $n++ }
    is @seen.join(' '), 'Mu $[1, 2]', 'repeat: a scalar parameter itemizes';
}
{
    my @s;
    my $i = 0;
    repeat until $i++ > 2 -> \x { @s.push: { x } }
    is @s.map({ $_().raku }).join(' '), 'Mu Bool::False Bool::False Bool::False', 'repeat: closures';
}
{
    my \x = 9;
    my $n = 0;
    repeat while $n++ < 2 -> \x { }
    is x, 9, 'repeat: an outer sigilless of the same name is left alone';
}
{
    my $v = 5;
    my $n = 0;
    repeat while $v -> \x { x = 0 if $n++ }
    is $v, 0, 'repeat: an assignment writes the variable of the condition';
}
{
    my @a = 1, 2;
    my $n = 0;
    repeat while @a -> \x { x = () if $n++ }
    is @a.elems, 0, 'repeat: an assignment writes the array of the condition';
}
