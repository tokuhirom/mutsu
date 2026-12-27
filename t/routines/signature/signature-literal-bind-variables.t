use v6;
use Test;

# What the variables of `:(...) := ...` are bound to.

plan 15;

{
    my ($a, $b, $x) = 1, 2, 3;
    :($a, $b) := \(4, $x);
    dies-ok { $a = 5 }, 'a variable bound to a value is readonly';
    dies-ok { $b = 5 }, 'and so is one bound to a variable';
    dies-ok { $a++ }, 'also for ++';
    is "$a $b $x", '4 3 3', 'nothing was written';
    $a := 7;
    is $a, 7, 'it can be bound again';
}
{
    my $a = 1;
    my &write = { $a = 9 };
    :($a) := \(4);
    dies-ok { write() }, 'a closure cannot write it either';
}
{
    my $a = 1;
    :($a is copy) := \(4);
    $a = 5;
    is $a, 5, 'a copy is writable';
}
{
    my ($a, $x) = 1, 3;
    :(:$a! is rw) := \(:a($x));
    $a = 5;
    is $x, 5, 'a named rw parameter binds the container';
    :(:$a) := \(:a($x));
    $x = 6;
    is $a, 5, 'a plain one binds the value';
    dies-ok { $a = 7 }, 'readonly';
}
{
    my ($a, $b, $c, @r);
    :($a, [$b, [$c]]) := \(1, [2, [3]]);
    is "$a $b $c", '1 2 3', 'variables of nested signatures';
    :([$a, *@r]) := \([4, 5, 6]);
    is $a, 4, 'an element';
    is @r, (5, 6), 'and the rest';
}
{
    my ($k, $v);
    :((:key($k), :value($v))) := \((a => 4));
    is "$k $v", 'a 4', 'the parts of a Pair';
}
{
    my ($a, $b);
    my $seen = '';
    for [1, 2], [3, 4] { :([$a, $b]) := \($_); $seen ~= "$a$b " }
    is $seen, '12 34 ', 'in a loop';
}
