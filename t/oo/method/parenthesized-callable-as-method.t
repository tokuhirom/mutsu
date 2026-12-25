use Test;

# `$x.&({ ... })` calls the block in the parentheses with `$x`'s own container.
plan 5;

{
    my $n = 1;
    $n.&(-> $x is rw { $x++ });
    is $n, 2, 'a block literal in the parentheses writes the invocant';
    my @a = 1, 2;
    @a[1].&({ $_ = 3 });
    is @a, (1, 3), 'and an element is written in place';
}
{
    class Point {
        has $.v = 3;
        method plus($a = 0) { $!v + $a }
    }
    my $m = Point.^lookup('plus');
    is Point.new.&($m), 3, 'a method object takes the invocant as self';
    is Point.new.&($m)(4), 7, 'and further arguments after it';
}
throws-like { 4.&("abs") }, X::Method::NotFound, 'a string is not a callable';
