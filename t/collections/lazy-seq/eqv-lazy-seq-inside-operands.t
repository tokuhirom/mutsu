use v6;
use Test;

# `eqv` iterates the Seqs its operands hold, at any depth, also those that have
# not run yet (#24367).

plan 34;

sub mapped(*@x) { @x.map({ $_ }) }

ok  (mapped('a'), 1) eqv (('a',).Seq, 1), 'a .map in a List';
ok  (('a',).Seq, 1) eqv (mapped('a'), 1), '... on the right';
nok (mapped('a'), 1) eqv (('b',).Seq, 1), '... with another value';
nok (mapped('a'), 1) eqv (mapped('b'), 1), 'two of them with different values';
nok (mapped('a', 'b'), 1) eqv (mapped('a'), 1), '... of different lengths';
ok  (mapped('a'), 1) eqv (mapped('a'), 1), '... with the same';
ok  [mapped('a'),] eqv [('a',).Seq,], 'in an Array';
ok  (('a',).grep({ $_ }), 1) eqv (('a',).Seq, 1), 'a .grep';
ok  (gather { take 1 }, 1) eqv ((1,).Seq, 1), 'a gather';
nok (gather { take 1 }, 1) eqv (gather { take 2 }, 1), 'two gathers with different values';
ok  {k => mapped('a')} eqv {k => ('a',).Seq}, 'in a Hash';
ok  (k => mapped('a')) eqv (k => ('a',).Seq), 'in a Pair';
ok  \(mapped('a')) eqv \(('a',).Seq), 'in a Capture';
ok  \(:k(mapped('a'))) eqv \(:k(('a',).Seq)), '... named';
ok  (1, 2).map({ [$_].map({ $_ }) }) eqv ((1,).Seq, (2,).Seq).Seq, 'in a Seq';
ok  (1, 2).map({ [$_].map({ $_ }) }) eqv mapped(1, 2).map({ ($_,).Seq }), '... both not run';
is-deeply (1, 2).map({ [$_].map(* + 1) }), ((2,).Seq, (3,).Seq).Seq, 'is-deeply';

nok (mapped('a'), 1) eqv (('a',), 1), 'a List is no Seq';
nok (mapped('a'), 1) eqv (['a'], 1), 'nor is an Array';

{
    my $list = (mapped('a'), 1);
    nok $list eqv (('a',), 1), 'comparing with another type';
    ok  $list eqv $list, 'or with itself';
    is-deeply $list[0].List, ('a',), '... leaves the Seq usable';
}
{
    my $list = (mapped('a'), 1);
    ok $list eqv (('a',).Seq, 1), 'comparing with a Seq';
    throws-like { $list[0].List }, X::Seq::Consumed, '... uses it up';
}
{
    class Holder { has $.items }
    my $holder = Holder.new(items => mapped('a'));
    ok $holder eqv Holder.new(items => ('a',).Seq), 'an attribute';
    is-deeply $holder.items.List, ('a',), '... keeps its Seq';
}
throws-like { (('a',).map({ die 'in the block' }), 1) eqv (('a',).Seq, 1) }, X::AdHoc,
    message => 'in the block', 'what the block throws comes out';

# A finite list marked `lazy` is not iterated either.
throws-like { (1, 2).lazy eqv (1, 2).lazy }, X::Cannot::Lazy, 'two finite lists marked lazy';
throws-like { (lazy ^2) eqv (lazy ^3) }, X::Cannot::Lazy, '... of different lengths';
throws-like { ((1, 2).lazy, 1) eqv ((1, 2).lazy, 1) }, X::Cannot::Lazy, '... inside lists';
is-deeply (lazy ^2) eqv (^2).Seq, False, 'a lazy one is not eqv one that is not lazy';
is-deeply (0, 1) eqv (^2).lazy.List, False, '... in either order';
{
    my $a = lazy ^2;
    my $b = lazy ^2;
    $a[5];
    $b[5];
    is-deeply $a eqv $b, True, 'one read to its end is no longer lazy';
}
{
    my class Holder { has $.list }
    is-deeply Holder.new(list => (lazy ^2)) eqv Holder.new(list => (lazy ^2)), True,
        'attribute values are compared by their .raku';
}
