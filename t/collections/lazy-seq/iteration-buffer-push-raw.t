use v6;
use Test;

# `IterationBuffer.push(Mu \value)` and `.unshift(Mu \value)` bind their
# argument raw: the buffer holds the caller's container, so a later
# assignment to the variable shows through (#17658).

plan 7;

{
    my $b := IterationBuffer.new;
    my $x = 5;
    $b.push($x);
    $x = 6;
    is $b.List, (6,), 'push binds a scalar variable raw';
}

{
    my $b := IterationBuffer.new;
    my $y = 1;
    $b.unshift($y);
    $y = 2;
    is $b.List, (2,), 'so does unshift';
}

{
    my $b = IterationBuffer.new;
    my $x = 5;
    $b.push($x);
    $x = 7;
    is $b.List, (7,), 'through a buffer held in a $ variable too';
}

{
    my $b := IterationBuffer.new;
    my $o = [1, 2];
    $b.push($o);
    $o = 0;
    is $b.List.raku, '(0,)', 'the container, whatever the variable held';
}

{
    my $b := IterationBuffer.new;
    $b.push(7);
    my @a = 1, 2;
    $b.push(@a);
    is $b.List.raku, '(7, [1, 2])', 'a literal and an array bind as themselves';
}

{
    my $b := IterationBuffer.new;
    my \t = 5;
    $b.push(t);
    is $b.List, (5,), 'a readonly term binds its value';
}

{
    my @a;
    my $v = 1;
    @a.push($v);
    $v = 2;
    is @a, [1], 'Array.push still copies into a fresh container';
}
