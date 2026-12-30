use v6;
use Test;

plan 15;

# %h.append adds the elements of the value; %h.push adds the value.

{
    my %h = a => [1];
    %h.append: (a => 1..3);
    is-deeply %h<a>, [1, 1, 2, 3], 'the numbers of a Range, behind an Array';
}
{
    my %h = a => 1;
    %h.append: (a => 2..3);
    is-deeply %h<a>, [1, 2, 3], '... behind a value';
}
{
    my %h;
    %h.append: (a => 1..3);
    is-deeply %h<a>, 1..3, 'the first value of a key is kept as it is';
    %h.append: (a => 4..5);
    is-deeply %h<a>, [1, 2, 3, 4, 5], 'the second one flattens both';
}
{
    my %h = a => 1;
    %h.append: (a => (2, 3).Seq);
    is-deeply %h<a>, [1, 2, 3], 'the elements of a Seq';
}
{
    my %h;
    %h.append: (a => %(x => 1));
    %h.append: (a => %(y => 1));
    is-deeply %h<a>, [:x(1), :y(1)], 'the pairs of a hash';
}
{
    my %h = a => 1;
    %h.append: (a => set(5));
    is-deeply %h<a>, [1, 5 => True], 'the pairs of a Set';
}
{
    my %h = a => 1;
    %h.push: (a => 1..3);
    is-deeply %h<a>, [1, 1..3], '.push adds a Range as one element';
}
{
    my %h;
    %h.push: (a => slip(1, 2));
    %h.push: (a => slip(3, 4));
    is-deeply %h<a>, [1, 2, 3, 4], 'Slips are flattened by .push';
}
{
    my %h;
    %h.push: (a => slip(1, 2));
    %h.append: (a => 3);
    is-deeply %h<a>, [1, 2, 3], '... and by .append';
}
{
    my $s = 5;
    my %h = a => [1];
    %h.append: (a => ($s, 6));
    %h<a>[1]++;
    is $s, 5, 'the Array has containers of its own';
    is-deeply %h<a>, [1, 6, 6], '... which are written';
}
{
    my Array[Int] %h;
    %h.push: (a => 1);
    %h.append: (a => 2..3);
    is-deeply %h<a>.List, (1, 2, 3), 'a typed Array takes the numbers of a Range';
    dies-ok { %h.append: (a => ("x",)) }, '... and refuses a string';
    is %h<a>.elems, 3, '... which leaves it alone';
}
