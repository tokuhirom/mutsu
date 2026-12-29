use v6;
use Test;

# `my $t := p` in a routine with `\p` binds what the caller passed.

plan 9;

sub push-to(\p) { my $t := p; $t.push(3); $t[0] = 9; $t }
{
    my @a = 1, 2;
    is-deeply push-to(@a), [9, 2, 3], 'an Array is reached';
    is-deeply @a, [9, 2, 3], 'and it is the argument';
}

sub assign-to(\p) { my $t := p; $t = 5 }
{
    my $x = 1;
    assign-to($x);
    is $x, 5, 'a Scalar is assigned';
    my $a = [1, 2];
    assign-to($a);
    is $a, 5, 'also one that holds an Array';
    my $l = (1, 2);
    assign-to($l);
    is $l, 5, 'or a List';
    my @a = 1, 2;
    dies-ok { assign-to(@a) }, 'an Array is no Scalar';
    is-deeply @a, [1, 2], 'and keeps its elements';
}

sub items(\p) { my $t := p; my $n = 0; $n++ for $t; $n }
{
    my @a = 1, 2;
    is items(@a), 2, 'an Array is iterated';
    my $a = [1, 2];
    is items($a), 1, 'a Scalar with an Array is one item';
}
