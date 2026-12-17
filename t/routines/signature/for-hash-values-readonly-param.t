use Test;

# `for %h.values -> $v` with a readonly `$v` reads the values without making
# every hash element a shared container first. The loop must still see the
# same values, and the parameter's other forms must keep their meaning.

plan 7;

my %h = (1..100).map({ "k$_" => $_ });

{
    my $sum = 0;
    for %h.values -> $v { $sum += $v }
    is $sum, 5050, 'a readonly parameter sees every value';
}

{
    my %count;
    for %h.values -> $v { %count{$v % 2}++ }
    is-deeply %count, %(0 => 50, 1 => 50), 'a store into another hash in the body';
}

{
    my $sum = 0;
    for %h.values -> Int $v { $sum += $v }
    is $sum, 5050, 'a typed readonly parameter';
}

{
    for %h.values -> $v is copy { $v *= 2 }
    is %h<k3>, 3, '`is copy` changes only the copy';
}

{
    my %g = a => 1, b => 2;
    for %g.values <-> $v { $v *= 10 }
    is-deeply %g, %(a => 10, b => 20), '`<->` still writes through to the hash';
}

{
    my %g = a => 1, b => 2;
    for %g.values -> $v is rw { $v += 1 }
    is-deeply %g, %(a => 2, b => 3), '`is rw` still writes through to the hash';
}

{
    my %g = a => 1;
    dies-ok { for %g.values -> $v { $v = 5 } },
        'a readonly parameter still refuses an assignment';
}
