use Test;

# `%h = @l.map({ KEY => $_ })`: the hash copies each Pair's value, so the block
# need not put the topic in a container for the Pair (#23857). Whatever can
# still reach a Pair, or change the topic after the Pair is made, must see the
# container.

plan 21;

my @l = (1, 'a'), (2, 'b');

{
    my %h = @l.map({ $_[0] => $_ });
    is-deeply %h<2>.List, (2, 'b'), 'a list element is the value';
    isa-ok %h<1>.VAR, Scalar, 'in an element of the hash';
    %h<1> = 5;
    is-deeply @l[0], (1, 'a'), 'a store in the hash does not reach the source';
}

{
    my @i = 1, 2;
    my %h = @i.map({ "k$_" => $_ });
    @i[0] = 9;
    %h<k2>++;
    is-deeply %h, { k1 => 1, k2 => 3 }, 'the hash and the source are apart';
}

{
    my @i = 1, 2;
    my %h = @i.map({ $_++; "k$_" => $_ });
    is-deeply %h, { k2 => 2, k3 => 3 }, 'a topic changed before the Pair is made';
    is-deeply @i, [2, 3], 'and the source sees the change';
}

{
    my @i = 1, 2;
    my %h = @i.map({ LEAVE { $_ = 5 }; "k$_" => $_ });
    is-deeply %h, { k1 => 5, k2 => 5 }, 'a topic changed by LEAVE';
}

{
    my @i = 1, 2;
    my %h = @i.map({ my $p = ("k$_" => $_); $p.value = 7; $p });
    is-deeply %h, { k1 => 7, k2 => 7 }, 'a Pair written before the block returns it';
}

{
    my @i = 1, 2;
    my @keep;
    my %h = @i.map({ @keep.push: (z => $_); "k$_" => $_ });
    @keep[0].value = 8;
    is @keep[0].value, 8, 'a Pair kept elsewhere is writable';
    is-deeply %h, { k1 => 1, k2 => 2 }, 'and the hash does not follow it';
}

{
    my @i = 1, 2;
    my $s = @i.map({ "k$_" => $_ }).cache;
    my %h = $s;
    my $p = $s[0];
    $p.value = 6;
    is $p.value, 6, 'a Pair of a cached Seq is writable after the assignment';
    is-deeply %h, { k1 => 1, k2 => 2 }, 'and the hash does not follow it';
}

{
    my @i = 1, 2;
    my @p = @i.map({ "k$_" => $_ });
    lives-ok { @p[0].value = 6 }, 'a Pair stored in an array is writable';
}

{
    # The block called by itself, while a hash is being filled by it.
    my @i = 1, 2;
    my @keep;
    my $calls = 0;
    my &b;
    &b = {
        if $calls++ == 0 {
            my $y = 7;
            my $p = b($y);
            $p.value = 8;
            @keep.push: $y, $p.value;
        }
        "k$_" => $_
    };
    my %h = @i.map(&b);
    is-deeply %h, { k1 => 1, k2 => 2 }, 'a block that calls itself';
    is-deeply @keep, [8, 8], 'makes a Pair of the argument there';
}

{
    # A nested fill by the same block.
    sub fill($n) {
        my %h = (^$n).map({ my %g = fill($n - 1); "$_" => $_ });
        %h
    }
    is-deeply fill(3), %('0' => 0, '1' => 1, '2' => 2), 'a recursive fill';
}

{
    my Int %t = (1, 2).map({ "k$_" => $_ });
    is %t<k2>, 2, 'a typed hash';
    throws-like { my Str %s = (1, 2).map({ "k$_" => $_ }) },
        X::TypeCheck::Assignment, 'which checks the value';
    my %o{Int} = (1, 2).map({ $_ => $_ });
    is-deeply %o.keys.sort.List, (1, 2), 'an object hash';
}

{
    my %h = (Int, 3.5, 1..2, [1, 2]).map({ .raku => $_ });
    is-deeply %h.values.map(*.raku).sort.List,
        ('$[1, 2]', '1..2', '3.5', 'Int'), 'values of other kinds';
    my $r = (%h = (3, 4).map({ "k$_" => $_ }));
    is-deeply $r.sort.List, (k3 => 3, k4 => 4), 'an assignment used as an expression';
}
