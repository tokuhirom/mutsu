use Test;

# A Pair becomes a named argument of `.Capture` also when the list holds the
# variable it is in (#24249).

plan 8;

my $pair = :a(1);
is-deeply (1, $pair).Capture, \(1, :a(1)), 'a List';
is-deeply ($pair,).Capture, \(:a(1)), 'a List of one';
is-deeply (1, $pair).Seq.Capture, \(1, :a(1)), 'a Seq';
is-deeply [1, $pair].Capture, \(1, :a(1)), 'an Array';
my @pairs = :b(2), 3;
is-deeply @pairs.Seq.Capture, \(3, :b(2)), "the Seq of an array's containers";
my $number = Pair.new(3, 1);
is-deeply (1, $number).Capture, \(1, |%(3 => 1)), 'a key that is not a string';

my $channel = Channel.new;
$channel.send($_) for 1, $pair;
$channel.close;
is-deeply $channel.Capture, \(1, :a(1)), 'a Channel';
is-deeply (supply { emit 1; emit $pair }).Capture, \(1, :a(1)), 'a Supply';
