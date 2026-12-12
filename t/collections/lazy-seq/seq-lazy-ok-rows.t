use Test;

# ADR-21132 D3: a row flagged `LAZY_OK` answers a `Seq` from its type, its
# identity or a flag, so the call pulls nothing from the Seq's iterator.
class Counting does Iterator {
    has $.pulled is rw = 0;
    method pull-one() { ++$!pulled > 3 ?? IterationEnd !! $!pulled }
}

my @calls =
    'WHICH'    => \(),
    'WHERE'    => \(),
    'defined'  => \(),
    'DEFINITE' => \(),
    'isa'      => \(Seq),
    'does'     => \(Iterable),
    'is-lazy'  => \(),
    'cache'    => \(),
    'Seq'      => \(),
    'WHAT'     => \(),
    'HOW'      => \();

plan @calls + 2;

for @calls -> (:key($method), :value($args)) {
    my $it = Counting.new;
    my $seq = Seq.new($it);
    my $answer = $seq."$method"(|$args);
    is $it.pulled, 0, ".$method\($args.raku.substr(2, *-1)) pulls nothing from a Seq";
}

# The Seq is still whole afterwards.
my $it = Counting.new;
my $seq = Seq.new($it);
$seq.WHICH;
$seq.isa(Seq);
$seq.is-lazy;
is $seq.List, (1, 2, 3), 'the Seq answers its elements after the identity methods';
is $it.pulled, 4, 'and only that read pulls the iterator';
