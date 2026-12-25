use Test;

# `@l.map({ KEY => $_ })`: a Pair's value is the topic's container, made for
# each element (#23857).

plan 16;

{
    my @w = (1, 'a'), (2, 'b');
    my %h = @w.map({ $_[0] => $_ });
    is %h.keys.sort.join(','), '1,2', 'the keys';
    is-deeply %h<1>.List, (1, 'a'), 'an aggregate element is the value';
    %h<1> = 5;
    is-deeply @w[0], (1, 'a'), 'storing in the hash does not reach the array';
}

{
    my @p = (1, 2, 3).Array.map({ "k$_" => $_ });
    is @p.map(*.value).join(','), '1,2,3', 'each Pair has its own container';
    @p[0].value = 9;
    is @p.map(*.value).join(','), '9,2,3', 'which takes an assignment';
    isa-ok @p[1].value.VAR, Scalar, 'and is a Scalar';
}

{
    $_ = 5;
    my $p = (z => $_);
    $_ = 6;
    is $p.value, 6, 'the Pair follows the topic';
    $p.value = 7;
    is $_, 7, 'and the topic follows the Pair';
    my $q = (y => $_);
    $q.value = 8;
    is $p.value, 8, 'two Pairs of one topic share its container';
}

{
    my @i = 1, 2;
    my @p;
    for @i { @p.push: (a => $_); $_ += 10 }
    is @p.map(*.value).join(','), '11,12', 'in a `for`, the element';
    is @i.join(','), '11,12', 'which is the array element';
}

{
    my $s = 3;
    my $p;
    given $s { $p = (a => $_) }
    $p.value = 4;
    is $s, 4, 'in a `given`, the variable';
    given 42 { $p = (a => $_) }
    dies-ok { $p.value = 1 }, 'a literal topic has no container';
}

{
    my %h = <a b>.map({ $_ => $_ });
    is-deeply %h, { a => 'a', b => 'b' }, 'the topic as key and value';
    my %o{Any} = (1, 2).map({ $_ => $_ });
    is-deeply %o.keys.sort.List, (1, 2), 'in an object hash';
    my %j = (1,).map({ any(<x y>) => $_ });
    is %j.keys.sort.join(','), 'x,y', 'a Junction key threads';
}
