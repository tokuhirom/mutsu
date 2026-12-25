use Test;

# What a Seq says about its number of elements, and which reads keep them
# (#24060).

plan 16;

is +(1, 2, 3).hyper, 3, 'a HyperSeq as a number';
is +(1, 2, 3).race, 3, 'a RaceSeq as a number';
is (1, 2, 3).hyper + 1, 4, 'a HyperSeq in a sum';
is +(1, 2, 3).hyper.map(* + 1), 3, 'after .map';

is +permutations(12), 479001600, 'permutations are counted, not made';
is +(^12).permutations, 479001600, 'as a method';
ok so permutations(12), 'and there are some';
{
    my $p = permutations(12);
    is +$p, 479001600, 'counted first';
    is-deeply $p[1], (0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 11, 10), 'read afterwards';
}

{
    my $s = Seq.new((^3).iterator);
    is-deeply @$s.List, (0, 1, 2), '@$s of a Seq over an iterator';
    is-deeply @$s.List, (0, 1, 2), 'a second time';
    is-deeply $s.list.List, (0, 1, 2), '.list reads it once more';
}
{
    my $s = Seq.new((^3).iterator);
    $s.list.elems;
    throws-like { $s.list.elems }, X::Seq::Consumed, '.list uses it up';
}
{
    my $s = Seq.new((^3).iterator);
    my @a = $s;
    is @a.gist, '[(0 1 2)]', 'the elements of a Seq in an array are shown';
    my %h = a => Seq.new((^3).iterator);
    is %h.gist, '{a => (0 1 2)}', 'and of one in a hash';
    my @endless = Seq.new((1..*).iterator),;
    is @endless.gist, '[(...)]', 'not of an endless one';
}
