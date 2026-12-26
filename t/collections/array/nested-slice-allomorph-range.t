use Test;

# A slice store below another subscript takes a range whose end is no plain
# Int: an allomorph or a non-integer number (issue #24547).

{
    my @a;
    my $c = <1>;
    @a[0][$c..^3] = 'a', 'b';
    is @a[0].gist, '[(Any) a b]', 'a range that starts at an IntStr';
}
{
    my @a;
    @a[0][0..<1>] = 'a', 'b';
    is @a[0].gist, '[a b]', 'a range that ends at an IntStr';
}
{
    my @a;
    my $c = <1>;
    @a[0][$c^..^4] = 'a', 'b';
    is @a[0].gist, '[(Any) (Any) a b]', 'both ends excluded';
}
{
    my %h;
    my $c = <1>;
    %h<x>[$c..^3] = 'a', 'b';
    is %h<x>.gist, '[(Any) a b]', 'below a hash element';
}
{
    my @a;
    @a[0][1.5..2.5] = 'a', 'b';
    is @a[0].gist, '[(Any) a b]', 'a range between two Rats';
}
{
    my $o = [[1, 2, 3],];
    my $c = <1>;
    $o[0][$c..2] = 8, 9;
    is $o[0].gist, '[1 8 9]', 'elements that exist, through a scalar';
}
{
    my @a = [1, 2, 3],;
    my $c = <1>;
    @a[0][$c..2] := (8, 9);
    is @a[0].gist, '[1 8 9]', 'a bind';
}
{
    my @a = [1, 2, 3],;
    @a[0][1..2] := (8, 9);
    is @a[0].gist, '[1 8 9]', 'a bind through a range of Ints';
}

done-testing;
