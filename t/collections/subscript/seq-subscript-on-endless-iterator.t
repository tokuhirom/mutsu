use Test;

# Reads of a Seq over an iterator nothing has pulled yet (#24074).

plan 21;

{
    my $endless = Seq.new((1..*).iterator);
    is $endless[2], 3, 'an element of an endless iterator';
    is $endless[0], 1, 'an earlier one';
    is-deeply $endless[^3], (1, 2, 3), 'a range of them';
    is-deeply $endless[5, 1], (6, 2), 'a list of them';
    my @a = Seq.new((1..*).iterator),;
    is @a[0][2], 3, 'held in an array';
}

my class Counting does Iterator {
    has $.pulled = 0;
    method pull-one { $!pulled < 5 ?? ++$!pulled !! IterationEnd }
}
{
    my $iterator = Counting.new;
    my $seq = Seq.new($iterator);
    is $seq[1], 2, 'the second element';
    is $iterator.pulled, 2, 'pulls two';
    is $seq[0], 1, 'the first one after it';
    is $iterator.pulled, 2, 'pulls no more';
    is $seq.elems, 5, 'the number of them all';
    is $seq[*- 1], 5, 'the last one';
}
{
    my $iterator = Counting.new;
    my $seq = Seq.new($iterator);
    ok $seq[1]:exists, ':exists of an element not read yet';
    nok $seq[7]:exists, 'and of none';
}
{
    my $calls = 0;
    my $mapped = (1..5).map({ $calls++; $_ });
    ok $mapped[1]:exists, ':exists on a .map';
    is $calls, 2, 'runs the block up to the index';
}
{
    my $seq = Seq.new((1..3).iterator);
    my $first = $seq[0];
    is-deeply $seq.List, (1, 2, 3), 'the elements after a subscript';
}
{
    my $seq = Seq.new((1..3).iterator);
    my @shown;
    for $seq { @shown.push("$_", .Str, ~$_, .gist) }
    is @shown[0], '1 2 3', 'interpolated in a loop over the item';
    is @shown[2], '1 2 3', 'with ~';
    is @shown[3], '(1 2 3)', 'its .gist';
}
ok Seq.new((1..3).iterator) ~~ (1, 2, 3), 'matches a list of the same elements';
nok Seq.new((1..3).iterator) ~~ (1, 2), 'and no other';
