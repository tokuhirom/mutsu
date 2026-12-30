use Test;

plan 20;

# `%h.push: (key => value)` onto a key that holds an Array pushes into that
# Array, which every other holder of it sees.
{
    my @a = 1, 2;
    my %h;
    %h<a> = @a;
    %h.push: (a => 4);
    is-deeply @a, [1, 2, 4], 'push reaches the variable';
    %h.append: (a => [5, 6]);
    is-deeply @a, [1, 2, 4, 5, 6], 'append reaches the variable';
    @a.push: 7;
    is-deeply %h<a>, $[1, 2, 4, 5, 6, 7], 'and the two still share the Array';
}
{
    my @a = 1, 2;
    my %h;
    %h<a> := @a;
    %h.push: (a => 4);
    is-deeply @a, [1, 2, 4], 'a bound entry';
}
{
    my %h = a => [1, 2];
    my $r = %h<a>;
    my %g = %h;
    my @v = %h.values;
    %h.push: (a => 4);
    is-deeply $r, $[1, 2, 4], 'a scalar that holds the entry';
    is-deeply %g<a>, $[1, 2, 4], 'a copy of the hash';
    is-deeply @v[0], $[1, 2, 4], 'a list of the values';
}
{
    my @a = 1, 2;
    my %h{Any};
    %h<a> = @a;
    %h.push: (a => 4);
    is-deeply @a, [1, 2, 4], 'an object hash';
    my $h = {};
    $h<a> = @a;
    $h.push: (a => 5);
    is-deeply @a, [1, 2, 4, 5], 'a hash in a scalar';
}
{
    my @a = 1, 2;
    my %h;
    %h<a> = @a;
    %h.append: (a => @a);
    is-deeply @a, [1, 2, 1, 2], 'an Array appended to itself';
}
{
    my $l = (1, 2);
    my %h;
    %h<a> = $l;
    %h.push: (a => 4);
    is-deeply $l, $(1, 2), 'a List is not extended';
    is-deeply %h<a>, $[(1, 2), 4], '... but becomes the first item';
}
{
    my %h = a => 1;
    my $r := %h<a>;
    %h.push: (a => 4);
    is-deeply $r, $[1, 4], 'a new stack goes into the container of the entry';
    $r = 5;
    is-deeply %h, {a => 5}, '... and the name stays bound';
}
{
    my Int @a = 1, 2;
    my %h;
    %h<a> = @a;
    dies-ok { %h.push: (a => "x") }, 'a typed Array refuses a value of another type';
    is @a.elems, 2, '... and keeps its elements';
    %h.push: (a => 3);
    is @a.join(','), '1,2,3', '... and takes one of its own';
}
{
    my %h;
    %h<a> = array[int].new(1, 2);
    %h.push: (a => 3);
    is %h<a>.elems, 2, 'a native array is the first item of a new Array';
}
{
    my @a[2] = 1, 2;
    my %h;
    %h<a> = @a;
    throws-like { %h.push: (a => 4) }, X::IllegalOnFixedDimensionArray, 'a shaped array';
}
{
    my Array[Int] %h;
    my Int @a = 1, 2;
    %h<a> = @a;
    %h.push: (a => 4);
    is @a.join(','), '1,2,4', 'a hash of typed Arrays';
}
