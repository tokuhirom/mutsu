use Test;

# ADR-21132 D3: every method whose row a `Seq` resolves to carries
# `CONSUMES` takes the Seq's iterator, so a second consuming call raises
# `X::Seq::Consumed`, whichever row answered the first one; `.cache` makes
# them repeatable.
my @calls =
    'iterator'     => \(),
    'List'         => \(),
    'Array'        => \(),
    'eager'        => \(),
    'flat'         => \(),
    'flat'         => \(1),
    'sort'         => \(),
    'reverse'      => \(),
    'join'         => \(),
    'join'         => \(','),
    'head'         => \(),
    'head'         => \(2),
    'tail'         => \(),
    'tail'         => \(2),
    'first'        => \(),
    'sum'          => \(),
    'min'          => \(),
    'max'          => \(),
    'minmax'       => \(),
    'map'          => \(* + 1),
    'grep'         => \(* > 1),
    'pick'         => \(),
    'pick'         => \(2),
    'roll'         => \(),
    'roll'         => \(2),
    'unique'       => \(),
    'repeated'     => \(),
    'squish'       => \(),
    'kv'           => \(),
    'pairs'        => \(),
    'antipairs'    => \(),
    'values'       => \(),
    'keys'         => \(),
    'Slip'         => \(),
    'Set'          => \(),
    'SetHash'      => \(),
    'Bag'          => \(),
    'BagHash'      => \(),
    'Mix'          => \(),
    'MixHash'      => \(),
    'hyper'        => \(),
    'race'         => \(),
    'lazy'         => \(),
    'classify'     => \(* %% 2),
    'categorize'   => \(* %% 2),
    'produce'      => \(&infix:<+>),
    'rotor'        => \(2),
    'batch'        => \(2),
    'reduce'       => \(&infix:<+>),
    'combinations' => \(),
    'combinations' => \(2),
    'permutations' => \(),
    'skip'         => \(),
    'skip'         => \(1);

plan 2 * @calls + 3;

for @calls -> (:key($method), :value($args)) {
    my $seq = (3, 1, 2).map({ $_ });
    $seq."$method"(|$args);
    throws-like { $seq."$method"(|$args) }, X::Seq::Consumed,
        "a second .$method\($args.raku.substr(2, *-1)) on a Seq is X::Seq::Consumed";
    my $cached = (3, 1, 2).map({ $_ });
    $cached.cache;
    $cached."$method"(|$args);
    lives-ok { $cached."$method"(|$args) },
        "a cached Seq answers .$method\($args.raku.substr(2, *-1)) twice";
}

# A non-consuming method leaves the Seq usable.
my $seq = (3, 1, 2).map({ $_ });
$seq.elems;
$seq.is-lazy;
is $seq.List, (3, 1, 2), '.elems and .is-lazy do not consume a Seq';

# `.head` and `.Bool` on an infinite source answer without reifying it.
is (1..Inf).map(* * 2).head(3), (2, 4, 6), '.head on an infinite Seq';
ok (gather { take 1; loop { take 2 } }).Bool, '.Bool on an endless gather';
