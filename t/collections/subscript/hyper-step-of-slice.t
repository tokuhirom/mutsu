use v6;
use Test;

# `»++` and `»--` over a subscript step the containers the subscript names, and
# evaluate the subscript once.

plan 32;

{
    my $n = 0;
    sub f($x) { $n++; $x }
    my @a = [1, 2],;
    @a[f 0]»++;
    is $n, 1, 'the subscript runs once';
    is-deeply @a, [[2, 3],], 'the elements of the element are stepped';
}
{
    my @a = [1], [2];
    my $i = 0;
    @a[$i++]»++;
    is-deeply @a, [[2], [2]], 'a subscript with a side effect names one element';
    is $i, 1, '... and has its effect once';
}
{
    my @a = 1, 2, 3;
    my $old = @a[0, 1]»++;
    is-deeply $old, (1, 2), 'a slice answers a List of the old values';
    is-deeply @a, [2, 3, 3], '... and is stepped';
    is-deeply @a[*]»--, (2, 3, 3), 'the same for @a[*]';
    is-deeply @a[1..*]»--, (2, 2), 'the same for a Range';
    is-deeply @a, [1, 1, 1], '... stepped as well';
}
{
    my @a = [1, 2],;
    is-deeply @a[0]»++, [1, 2], 'an element that is an Array answers an Array';
    my %h = a => [1, 2];
    is-deeply %h<a>»++, [1, 2], 'the same in a hash';
    is-deeply %h, %(a => [2, 3]), '... stepped';
    my %n = a => { b => 1 };
    is-deeply %n<a>»++, %(b => 1), 'an element that is a Hash answers a Hash';
    is-deeply %n, %(a => { b => 2 }), '... stepped';
}
{
    my %h = a => { b => 1 };
    is-deeply %h<a><b c>»++, (1, 0), 'a missing element steps from 0';
    is-deeply %h, %(a => { b => 2, c => 1 }), '... and is created';
}
{
    my @a = [1, 2], [3, 4];
    my @old = @a[0, 1]»++;
    is-deeply @old, [[1, 2], [3, 4]], 'a slice of Arrays';
    is-deeply @a, [[2, 3], [4, 5]], '... steps their elements';
    is-deeply @a[*;0]»++, (2, 4), 'a slice along a dimension';
    is-deeply @a, [[3, 3], [5, 5]], '... stepped';
    @a.map({ $_ })»--;
    is-deeply @a, [[2, 2], [4, 4]], 'the Arrays a map hands out';
}
{
    my @a = 1, 2;
    @a[0, 0]»++;
    is-deeply @a, [3, 2], 'an element named twice is stepped twice';
}
{
    my @a = 1, 2;
    dies-ok { @a[0]»++ }, 'one plain value has no container to step';
    is-deeply @a, [1, 2], '... and stays';
    my $x = 5;
    dies-ok { $x»++ }, 'the same for a variable that holds one';
}
{
    my @a = { a => 1 }, { a => 2 };
    is-deeply @a[0, 1]»++.List, (%(a => 1), %(a => 2)), 'a slice of Hashes';
    is-deeply @a, [%(a => 2), %(a => 3)], '... steps their values';
    @a»++;
    is-deeply @a, [%(a => 3), %(a => 4)], 'the same for the whole Array';
}
{
    my %h = a => { b => 1 };
    %h<a>»++;
    is %h.raku, '{:a(${:b(2)})}', 'an element that is a Hash stays in its Scalar';
    my %other = %h<a>;
    %other»++;
    is-deeply %h<a>, %(b => 2), 'a copy of a Hash is stepped alone';
    my $map = Map.new: (a => 1);
    dies-ok { $map»++ }, 'the values of a Map have no container to step';
    is $map<a>, 1, '... and stay';
}
