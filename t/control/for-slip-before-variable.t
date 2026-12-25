use Test;

# A loop over a list that names variables behind a Slip leaves those alone.

plan 12;

{
    my $p = 7;
    my @l = 1, 2;
    my @r;
    @r.push($_) for |@l, $p;
    is $p, 7, 'a statement modifier loop leaves the variable behind a slip';
    is @r, [1, 2, 7], '... and sees every item';
}

{
    sub items($list, $last) {
        my @r;
        for |$list, $last { @r.push($_) }
        $last
    }
    is items((5, 6, 8), 7), 7, 'so does a block loop, for a parameter';
}

{
    my $slip = slip(5, 6);
    my $a = 1;
    my @r;
    for $slip, $a { @r.push($_) }
    is $a, 1, 'a variable that holds a Slip';
    is @r, [5, 6, 1], '... gives its items';
}

{
    sub two { slip(5, 6) }
    my $a = 1;
    my @r;
    for two(), $a { @r.push($_) }
    is $a, 1, 'a call that returns a Slip';
}

{
    my ($a, $b) = 1, 2;
    my @r;
    for |(3, 4), $a, |(), $b -> $x, $y { @r.push($x + $y) }
    is-deeply ($a, $b, @r), (1, 2, [7, 3]), 'several parameters';
}

# Writes still reach the variables.

{
    my ($p, $q) = 7, 8;
    my @l = 1, 2;
    for |@l, $p, $q { $_++ }
    is-deeply ($p, $q, @l), (8, 9, [2, 3]), 'a write behind a slip';
}

{
    my ($p, $q) = 7, 8;
    my @l = 1, 2;
    for $p, |@l, $q -> $x is rw, $y is rw { $x++; $y++ }
    is-deeply ($p, $q, @l), (8, 9, [2, 3]), 'a write through rw parameters';
}

{
    my ($a, $b);
    for |(), $a, $b { .push(5) }
    is-deeply ($a, $b), ([5], [5]), 'an array made by .push, behind an empty slip';
}

{
    my ($a, $b);
    for $a, $b { .push(5) }
    is-deeply ($a, $b), ([5], [5]), '... and without one';
}

{
    my ($l, $p) = ((-5, -5), (a => 1));
    my $c = Channel.new;
    $c.send($_) for |$l, $p;
    $c.close;
    is-deeply (supply { .emit for |$l, $p }).Capture, \(-5, -5, :a(1)),
        'a second loop over the same list';
}
