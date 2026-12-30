use Test;

# A name bound to an element that does not exist yet stands for the element once
# an Array or a Hash is assigned to it.

plan 17;

{
    my %h; my $q := %h<n>; my @v = 1, 2;
    $q = @v;
    is-deeply %h, {n => [1, 2]}, 'an Array assigned through `:=`';
    $q.push(5);
    is-deeply @v, [1, 2, 5], 'the entry shares the Array';
    $q = 1;
    is-deeply %h, {n => 1}, 'a later store writes the entry';
    is-deeply @v, [1, 2, 5], 'and not the Array';
}
{
    my %h; my $q := %h<n>; my %v = a => 1;
    $q = %v;
    is-deeply %h, {n => {a => 1}}, 'a Hash';
}
{
    my %h; my $q := %h<n><m>; my @v = 1, 2;
    $q = @v;
    is-deeply %h, {n => {m => [1, 2]}}, 'two levels';
}
{
    my @a; my $q := @a[1]; my @v = 1, 2;
    $q = @v;
    is @a.elems, 2, 'an element of an Array';
    is-deeply @a[1], [1, 2], 'holds the Array';
}
{
    my %h; my \q = %h<n>; my @v = 1, 2;
    q = @v;
    is-deeply %h, {n => [1, 2]}, 'a sigilless name';
}
{
    my %h;
    sub raw(\q) { my @v = 1, 2; q = @v }
    sub rw($q is rw) { my @v = 1, 2; $q = @v }
    raw(%h<a>);
    rw(%h<b>);
    raw(%h<c><d>);
    is-deeply %h<a>, [1, 2], 'a raw parameter';
    is-deeply %h<b>, [1, 2], 'an `is rw` parameter';
    is-deeply %h<c>, {d => [1, 2]}, 'a nested entry';
}
{
    my %h; my $q := %h<n>; my @v = 1, 2;
    my &f = { $q = @v };
    f();
    is-deeply %h, {n => [1, 2]}, 'in a closure';
}
{
    my %h; my @v = 1, 2;
    given %h<a> { $_ = @v }
    for %h<b> { $_ = @v }
    is-deeply %h, {a => [1, 2], b => [1, 2]}, 'a topic';
}

# An element read into a missing nested element is a copy.
{
    my %h; my @a = 1, 2;
    %h<n><m> = @a.head;
    %h<n><k> = @a.first;
    my @b;
    @b[1][1] = @a.head;
    @a[0]++;
    is %h<n><m>, 1, '`.head`';
    is %h<n><k>, 1, '`.first`';
    is @b[1][1], 1, 'in an Array';
}
