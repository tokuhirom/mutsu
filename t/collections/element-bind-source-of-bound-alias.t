use Test;

# An element `:=` whose source is itself a `:=` alias (of an element or of
# another scalar) shares that alias's container: a later write through either
# name reaches the original. The alias's slot alone held the container, so
# the element bind promoted a fresh cell and detached it (#22443, BinaryHeap).

plan 7;

{
    my @a = 5, 1;
    my $n := @a[0];
    my @d;
    @d[0] := $n;
    $n = 7;
    is-deeply @a, [7, 1], 'element := alias of an element keeps the alias on it';
    is-deeply @d, [7], 'and the bound element sees the write';
}

{
    my @a = 5, 1;
    my $i = 0;
    my $n := @a[$i];
    my @d;
    @d.BIND-POS(0, $n);
    $n = 7;
    is-deeply @a, [7, 1], 'BIND-POS of an alias of a computed element';
}

{
    my @a = 5, 1;
    my $n := @a[0];
    my %d;
    %d.BIND-KEY('k', $n);
    $n = 7;
    is-deeply @a, [7, 1], 'BIND-KEY of an alias of an element';
}

{
    my %h = a => 5;
    my $n := %h<a>;
    my %d;
    %d<x> := $n;
    $n = 7;
    is-deeply %h, {a => 7}, 'hash element := alias of a hash element';
}

{
    my $y = 5;
    my $n := $y;
    my @d;
    @d[0] := $n;
    $n = 7;
    is $y, 7, 'element := alias of a scalar';
}

# BinaryHeap's sift-down: walk a path of bound elements, shifting values up.
{
    my @a = 5, 1, 3;
    my @d;
    my $node := @a[0];
    @d.BIND-POS(0, $node);
    @d.BIND-POS(1, @a[1]);
    my $value = $node;
    my int $pos = 0;
    while $pos < 1 {
        my \child = @d[++$pos];
        $node  = child;
        $node := child;
    }
    $node = $value;
    is-deeply @a, [1, 5, 3], 'sift-down through bound aliases';
}
