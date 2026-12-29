use Test;

# An undefined value assigned to an element of a BagHash or MixHash counts as
# 0, with a warning, and a Failure throws.

plan 21;

sub warned(&code) {
    my @messages;
    {
        code();
        CONTROL { when CX::Warn { @messages.push(.message); .resume } }
    }
    @messages
}

{
    my $b = <a b a>.BagHash;
    is-deeply warned({ $b<a> = Nil }), ['Use of Nil in numeric context'], 'BagHash: Nil warns';
    is-deeply $b, <b>.BagHash, '... and removes the element';
    my $c = <a b a>.BagHash;
    is warned({ $c<a> = Any }).elems, 1, 'BagHash: Any warns';
    is-deeply $c, <b>.BagHash, '... and removes the element';
    my $d = <a b c>.BagHash;
    is warned({ $d<a b> = Nil }).elems, 2, 'BagHash: a slice warns for each key';
    is-deeply $d, <c>.BagHash, '... and removes them';
}
{
    my %b is BagHash = <a b a>;
    is warned({ %b<a> = Any }).elems, 1, 'a % variable: Any warns';
    is-deeply %b.keys.list, ('b',), '... and removes the element';
    is warned({ .value = Any for %b.pairs }).elems, 1, 'through a pair';
    is %b.elems, 0, '... too';
    throws-like { %b<a> = Int }, X::Numeric::Uninitialized, 'Int.Int is no count';
}
{
    my $m = (a => 1.5, b => 1).MixHash;
    is-deeply warned({ $m<a> = Nil }), ['Use of Nil in numeric context'], 'MixHash: Nil warns';
    is $m.elems, 1, '... and removes the element';
    is warned({ $m<b> = Int }).elems, 1, 'MixHash: Int warns';
    is $m.elems, 0, '... and removes the element';
}
{
    my $b = <a b a>.BagHash;
    throws-like { $b<a> = Failure.new('boo') }, X::AdHoc, message => 'boo', 'BagHash: a Failure throws';
    is $b<a>, 2, '... and the count stays';
    my $y := $b<a>;
    throws-like { $y = Failure.new('boo') }, X::AdHoc, message => 'boo', '... also through an alias';
    my $m = <a b a>.MixHash;
    throws-like { $m<a> = Failure.new('boo') }, X::AdHoc, message => 'boo', 'MixHash: a Failure throws';
    is $m<a>, 2, '... and the weight stays';
    my $s = <a b>.SetHash;
    $s<a> = Nil;
    is-deeply $s, <b>.SetHash, 'SetHash: Nil removes the member';
}
