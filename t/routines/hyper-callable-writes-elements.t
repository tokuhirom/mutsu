use v6;
use Test;

# `>>.&code` hands `code` the containers of the elements it may write.

plan 24;

{
    my @a = 1, 2;
    is @a>>.&{ $_++ }, (1, 2), 'the answer holds the old values';
    is @a, (2, 3), 'a block that writes its topic';
    @a>>.&{ $_ = 'a' };
    @a>>.&{ .=uc };
    is @a, <A A>, '.= in the block';
    @a>>.&{ s/A/b/ };
    is @a, <b b>, 's///';
}
{
    my @a = 1, 2;
    sub inc($x is rw, $by = 1) { $x += $by }
    @a>>.&inc;
    is @a, (2, 3), 'an rw routine';
    @a>>.&inc(5);
    is @a, (7, 8), 'with an argument';
    @a>>.&{ inc($_) };
    is @a, (8, 9), 'a block that passes the topic on';
    my &term = -> \x { x = 0 };
    @a>>.&term;
    is @a, (0, 0), 'a term parameter';
    my &star = *++;
    @a>>.&star;
    is @a, (1, 1), 'a WhateverCode';
    my $method = method (\s:) { s-- };
    @a>>.$method;
    is @a, (0, 0), 'a method with a raw invocant';
}
{
    multi f(Int $x is rw) { $x++ }
    multi f(Str $x is rw) { $x ~= 'q' }
    my @a = 1, 'a';
    @a>>.&f;
    is @a, (2, 'aq'), 'a multi';
}
{
    my @a = [1, 2], [3];
    @a>>.&{ $_++ };
    is-deeply @a, [[2, 3], [4]], 'nested arrays';
    my %h = a => [1, 2], b => { c => 3 };
    %h>>.&{ $_++ };
    is-deeply %h, { a => [2, 3], b => { c => 4 } }, 'a hash';
}
{
    my @a = 1, 2, 3;
    @a[0, 1]>>.&{ $_ = 0 };
    is @a, (0, 0, 3), 'a slice';
    my %h = a => 1, b => 2;
    %h<a b>>>.&{ $_++ };
    is %h<a b>, (2, 3), 'a hash slice';
}
{
    my ($x, $y) = 1, 2;
    ($x, $y)>>.&{ $_++ };
    is "$x $y", '2 3', 'a list of variables';
}
{
    my Int @a = 1, 2;
    throws-like { @a>>.&{ $_ = 'x' } }, X::TypeCheck::Assignment, 'the element type is checked';
}
{
    my @a = 1, 2;
    my @b := @a;
    @b>>.&{ $_ = Nil };
    is-deeply @a, [Any, Any], 'Nil resets an element';
}
throws-like { (1, 2)>>.&{ $_ = 0 } }, Exception,
    message => /'immutable value'/, 'a List of values refuses the write';
{
    my $m = Map.new('a', 1);
    dies-ok { $m>>.&{ $_++ } }, 'so does a Map';
    is $m<a>, 1, 'which keeps its value';
}
{
    my @a = 1, 2;
    my @r = @a>>.&{ $_ += 5; $_ };
    @a[0] = 0;
    is @r, (6, 7), 'the answer has values of its own';
    is @a>>.&{ $_ * 2 }, (0, 14), 'a block that only reads';
}

{
    my @a[2;2] = (1, 2), (3, 4);
    @a>>.&{ $_ * 2 };
    is-deeply @a.shape, (2, 2), 'a shaped array keeps its shape';
}
