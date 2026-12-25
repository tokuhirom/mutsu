use Test;

# `:delete` together with `:k`, `:v`, `:kv` or `:p` removes the elements also
# when the subscript is not on an `@` variable (#23716).

plan 24;

{
    my $a = [1, 2, 3];
    is-deeply ($a[1]:delete:p), (1 => 2), 'a scalar holding an array';
    is-deeply $a[1]:exists, False, 'its element is gone';
    is $a.elems, 3, 'the array keeps its length';
    is-deeply ($a[1, 2]:delete:kv), (2, 3), 'a slice skips the empty slot';
    is-deeply $a, [1], 'and trims the end';
}
{
    my %h = x => [1, 2, 3];
    is-deeply (%h<x>[2]:delete:v), 3, 'an array in a hash';
    is-deeply %h<x>, [1, 2], 'its element is gone';
    is-deeply (%h<x>[5]:delete:p), (), 'a missing element';
    is-deeply %h<x>, [1, 2], 'changes nothing';
}
{
    sub f(\a, $i) { a[$i]:delete:kv }
    my @a = 1, 2;
    is-deeply f(@a, 1), (1, 2), 'a sigilless parameter';
    is-deeply @a[1]:exists, False, 'deletes from the argument';
}
{
    class A { has @.a = 1, 2, 3; method f { @!a[2]:delete:p } }
    my $o = A.new;
    is-deeply $o.f, (2 => 3), 'an attribute';
    is-deeply $o.a, [1, 2], 'its element is gone';
    is-deeply ($o.a[1]:delete:k), 1, 'an accessor';
    is-deeply $o.a, [1], 'its element is gone';
}
{
    my @a = 1, 2, 3;
    given @a { is-deeply (.[2]:delete:v), 3, 'the topic' }
    is-deeply @a[2]:exists, False, 'its element is gone';
}
{
    my $a = [1, 2, 3];
    is-deeply ($a[*]:delete:k), (0, 1, 2), 'every element';
    is-deeply $a, [], 'leaves an empty array';
}
{
    my @s[2] = 1, 2;
    my $x = @s;
    $x[1]:delete:p;
    is $x.elems, 2, 'a shaped array keeps its size';
}
my $l = (1, 2, 3);
throws-like { ($l[1]:delete:p).Str }, Exception, message => 'Can not remove elements from a List', 'a List';
throws-like { ((1..3)[1]:delete:p).Str }, Exception, message => 'Can not remove elements from a Range', 'a Range';
{
    my int @n = 1, 2;
    my $n = @n;
    throws-like { $n[1]:delete:p }, Exception, message => /'Cannot delete from a native'/, 'a native array';
    is $n.elems, 2, 'stays as it was';
}
