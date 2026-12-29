use Test;

# The pairs that a BagHash, a MixHash or a SetHash lists as write its weights
# through .value, however the list is made.

plan 11;

sub counts() { BagHash.new("a", "a", "b") }

{ my $b = counts(); .value-- for $b.list;              is-deeply $b, BagHash.new("a"), '.list' }
{ my $b = counts(); .value-- for $b.List;              is-deeply $b, BagHash.new("a"), '.List' }
{ my $b = counts(); .value-- for @$b;                  is-deeply $b, BagHash.new("a"), '@$b' }
{ my $b = counts(); .value-- for |$b;                  is-deeply $b, BagHash.new("a"), '|$b' }
{ my $b = counts(); $b.map({ .value-- }).sink;         is-deeply $b, BagHash.new("a"), '.map' }
{ my $b = counts(); .value-- for $b.map({ $_ });       is-deeply $b, BagHash.new("a"), 'the answer of .map' }
{ my $b = counts(); .value-- for $b.grep(*.value > 1); is-deeply $b, BagHash.new("a", "b"), '.grep' }
{
    my %b is BagHash = "a", "a";
    for %b -> $p { $p.value = 5 }
    is %b<a>, 5, 'a loop over a variable that is a BagHash';
}
{
    my $s = SetHash.new("a", "b");
    .value = False for $s.list;
    is $s.elems, 0, 'a SetHash loses the elements set to False';
}
{
    my $m = MixHash.new("a");
    .value += .5 for $m.list;
    is $m<a>, 1.5, 'a MixHash';
}
{
    my $b = Bag.new("a");
    dies-ok { .value = 5 for $b.list }, 'a Bag stays as it is';
}
