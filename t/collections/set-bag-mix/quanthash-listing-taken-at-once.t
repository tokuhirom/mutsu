use Test;

# The pairs of a BagHash or a MixHash write its weights while the listing is
# read one item at a time. What takes the whole listing at once holds plain
# pairs; those of a SetHash are always linked.

plan 26;

sub counts() { <a a>.BagHash }

{
    my $b = counts; my @p = $b.list; $b<a> = 9;
    is @p[0].value, 2, 'an array assigned from .list';
}
{
    my $b = counts; my @p = $b.pairs; $b<a> = 9;
    is @p[0].value, 2, 'an array assigned from .pairs';
}
{
    my $b = counts; my @p = @$b; $b<a> = 9;
    is @p[0].value, 2, 'an array assigned from @$b';
}
{
    my %b is BagHash = <a a>; my @p = %b; %b<a> = 9;
    is @p[0].value, 2, 'an array assigned from a %-variable';
}
{
    my $b = counts; my $p = [$b.list]; $b<a> = 9;
    is $p[0].value, 2, 'an array composer';
}
{
    my $b = counts; my $p = $b.Array; $b<a> = 9;
    is $p[0].value, 2, '.Array';
}
{
    my $b = counts; my @p; @p.append($b.list); $b<a> = 9;
    is @p[0].value, 2, '.append';
}
{
    my $b = counts; my $p = $b.list.sort; $b<a> = 9;
    is $p[0].value, 2, '.sort';
}
{
    my $b = <a a b>.BagHash; my @p = $b.pairs.sort(-*.value); $b<a> = 9;
    is @p[0].value, 2, '.sort with a key';
}
{
    my $b = counts; my $p = $b.list.reverse; $b<a> = 9;
    is $p[0].value, 2, '.reverse';
}
{
    my $b = counts; my @p = $b.list;
    dies-ok { @p[0].value = 7 }, 'the pair in the array is read-only';
    is $b<a>, 2, '... and the weight is as it was';
}
{
    my $b = <a b>.MixHash; my @p = $b.list; $b<a> = 7;
    is @p.map(*.value).sort, (1, 1), 'the pairs of a MixHash';
}
{
    my $b = <a b>.SetHash; my @p = $b.list; $b<a>:delete;
    is @p.map(*.value).sort, (False, True), 'the pairs of a SetHash stay linked';
}
{
    my $b = counts; my @p = $b.map({ $_ }); $b<a> = 9;
    is @p[0].value, 9, '.map reads one item at a time: linked';
}
{
    my $b = counts; my $q = $b.pairs.head; my @p = $q, 1; $b<a> = 9;
    is @p[0].value, 9, 'one pair among other items: linked';
}
{
    my $b = counts; my $l = $b.list; $b<a> = 9;
    is $l[0].value, 9, 'an item of the listing: linked';
}
{
    my $b = counts; my @p = ($b.list[0],); $b<a> = 9;
    is @p[0].value, 9, 'a list made of the only pair is no listing: linked';
}
{
    my $b = counts; my $l = $b.list; $b<c>++; my @p = $l.list; $b<a> = 9;
    is @p.first(*.key eq 'a').value, 2, 'a listing taken before a key was added';
}
{
    my $b = counts; my $p = $b.list.rotate; $b<a> = 9;
    is $p[0].value, 2, '.rotate';
}
{
    my $b = counts; my @p = $b.pairs.List; $b<a> = 9;
    is @p[0].value, 2, 'the List of .pairs';
}
{
    my $b = counts; my $p = $b.pairs.Array; $b<a> = 9;
    is $p[0].value, 2, 'the Array of .pairs';
}
{
    my $s = <a b>.SetHash; my @p = $s.sort; $s<a>:delete;
    is @p[0].value, False, '.sort of a SetHash: linked';
}

{
    my $b = <a b>.BagHash;
    my @from-list = $b.list.Seq;
    my @from-bag = $b.Seq;
    $b<a> = 9;
    $b<b> = 9;
    is @from-list>>.value.List, (1, 1), 'the Seq of a listing gives plain pairs too';
    is @from-bag>>.value.List, (1, 1), '... and so does .Seq of the bag';
    .value = 5 for $b.list.Seq;
    is $b<a b>, (5, 5), '... which reads linked pairs one at a time';
}
