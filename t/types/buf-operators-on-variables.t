use Test;

# `$b[$i]`, `$b[$i] = $n`, `$b.push($n)`, `.pop` and `.shift` on a buffer in a
# variable, run often enough to take the short routes, and the shapes that must
# not take them.

plan 35;

{
    my $b = Buf.new;
    $b.push($_) for ^300;
    is $b.elems, 300, 'push in a loop';
    is $b[299], 43, 'a pushed value wraps to the element width';
    my $sum = 0;
    $sum += $b[$_] for ^300;
    is $sum, (^300).map(* % 256).sum, 'reads in a loop';
    $b[$_] = 255 - $_ for ^10;
    is $b[^3].join(','), '255,254,253', 'stores in a loop';
    my $last = 0;
    $last += $b.pop for ^44;
    is $last, (^44).sum, 'pop in a loop';
    is $b.shift, 255, 'shift';
    is $b.elems, 255, 'the length after pops and a shift';
}

{
    my $b = buf16.new(1, 2, 3);
    my $r = $b.push(70000);
    ok $r === $b, 'push answers the buffer itself';
    is $b[3], 4464, 'buf16 wraps at 16 bits';
    $b.append(9);
    is $b.elems, 5, 'append of one value';
    $b[7] = 5;
    is $b.list.join(','), '1,2,3,4464,9,0,0,5', 'a store past the end fills with zeros';
    is $b[100], 0, 'a read past the end of a Buf is 0';
}

{
    my $a = Buf.new(1, 2);
    my $same = $a;
    $same.push(3);
    $same[0] = 9;
    is $a.list.join(','), '9,2,3', 'an assigned variable holds the same buffer';
    my $copy = $a.clone;
    $copy.push(4);
    $copy[1] = 0;
    is $a.list.join(','), '9,2,3', 'a clone is separate';
    my $bound := $a;
    $bound[1] = 7;
    is $a[1], 7, 'a bound variable';
}

{
    my $blob = Blob.new(1, 2, 3);
    is $blob[1], 2, 'Blob read';
    dies-ok { $blob[0] = 5 }, 'Blob store dies';
    dies-ok { $blob.push(5) }, 'Blob push dies';
    is $blob.list.join(','), '1,2,3', 'the Blob is unchanged';
    is 'abc'.encode[2], 99, 'utf8 read';
}

{
    my $b = Buf.new(1, 2, 3);
    is $b['1'], 2, 'a Str index';
    is $b[1.9], 2, 'a Rat index';
    is $b[*-1], 3, 'a whatever index';
    is $b[0, 2].join(','), '1,3', 'a slice';
    my $i = -1;
    ok $b[$i] ~~ Failure, 'a negative index';
    dies-ok { $b.push('x') }, 'push of a Str dies';
    dies-ok { $b[0] = 'x' }, 'store of a Str dies';
    is $b.elems, 3, 'the refused values are not stored';
    $b.push(4, 5);
    is $b.elems, 5, 'push of two values';
    is ($b[0] = 8), 8, 'a store answers the value';
}

{
    my $e = Buf.new;
    dies-ok { $e.pop.sink }, 'pop of an empty buffer';
    dies-ok { $e.shift.sink }, 'shift of an empty buffer';
}

sub edits($b) { $b.push(1); $b[0] = 6; $b[0] + $b.elems }
is edits(Buf.new(2)), 8, 'a buffer in a read-only parameter';

{
    my $b = Buf.new(5);
    my &add = { $b.push($_) };
    add($_) for 1..3;
    is $b.list.join(','), '5,1,2,3', 'a captured variable';
}

{
    my $b = Buf.new(1, 2, 3);
    multi sub postcircumfix:<[ ]>(Buf:D $x, Int:D $i) { "own $i" }
    is $b[1], 'own 1', 'an own subscript operator';
}
