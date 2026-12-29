use Test;

# A comma list takes the iterator of a slipped Seq immediately, but reads
# only as far as the requested position (#24307).
plan 26;
{
    my $n = 0;
    my $s = (1..4).map({ $n++; $_ });
    nok $s.is-lazy, 'a finite Seq knows its laziness';
    is $n, 0, 'asking the Seq did not run the map';
    my $l = (0, |$s, 9);
    nok $l.is-lazy, 'a list checks for a lazy tail';
    is $n, 4, 'checking the list read the finite source';
}
{
    my $n = 0;
    my $s = (1..4).map({ $n++; $_ });
    my $l = (0, |$s, 9);
    is $n, 0, 'constructing the list reads nothing';
    is $l.^name, 'List', 'the result is a List';
    throws-like { $s.List }, X::Seq::Consumed, 'the list owns the iterator';
    is $l.head, 0, 'the prefix comes first';
    is $n, 0, 'the prefix does not touch the map';
    is $l[2], 2, 'index into the slipped source';
    is $n, 2, 'only two items produced';
    is $l[1], 1, 'an earlier item is cached';
    is $n, 2, 'reading it again has no effect';
    is $l.join(','), '0,1,2,3,4,9', 'the suffix follows the map';
    is $n, 4, 'the map ran once per element';
    nok $l.is-lazy, 'a finite list is not lazy';
    my @one = $l;
    is @one.elems, 1, 'a scalar holding the list remains one item';
}
{
    my @seen;
    my $l = (|(1..4).grep({ @seen.push($_); $_ %% 2 }), 5,
             |(6..7).map({ @seen.push($_); $_ }), 8);
    is +@seen, 0, 'neither source has run';
    is $l[0], 2, 'a grep skips its first input';
    is @seen.join, '12', 'the second source is still untouched';
    is $l[2], 5, 'ordinary items separate the sources';
    is @seen.join, '1234', 'producing the separator finished only the grep';
    is $l.join, '245678', 'both sources and both suffixes';
    is @seen.join, '123467', 'the sources ran in order';
}
{
    my $n = 0;
    my @a = 0, |(1..3).map({ $n++; $_ }), 4;
    is $n, 3, 'an Array store still reads the entire finite list';
    is-deeply @a, [0,1,2,3,4], 'all items reached the Array';
}
