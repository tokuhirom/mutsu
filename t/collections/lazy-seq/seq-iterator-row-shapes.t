use Test;

# `.Seq` and `.iterator` are answered by their rows (and the `Seq` lazy
# pull) alone, over the shapes the VM's former name-matching checks took
# (ADR-11276 §9.208).

plan 14;

my @a = 1, 2, 3;
isa-ok @a.Seq, Seq, '.Seq of an Array';
for @a.Seq { $_ *= 10 }
is-deeply @a, [10, 20, 30], 'an Array .Seq yields its element containers';
is-deeply (1, 2, 3).Seq, (1, 2, 3).Seq, '.Seq of a List';
is-deeply (1..3).Seq.List, (1, 2, 3), '.Seq of a Range';
is-deeply 42.Seq.List, (42,), 'a scalar becomes a one-element Seq';
my %h = a => 1;
is-deeply %h.Seq.List, (a => 1,), 'a Hash .Seq is its Pairs';
ok (1, 2, 3).lazy.Seq.is-lazy, 'a .lazy list stays lazy through .Seq';
is (1, 2, 3).lazy.Seq.raku, '(1, 2, 3).lazy.Seq', '... and renders so';
ok (1..*).map(* + 0).Seq.is-lazy, 'an infinite pipe stays lazy';

my $it = (1, 2, 3).iterator;
is $it.pull-one, 1, '.iterator of a List';
is (1..3).iterator.pull-one, 1, '.iterator of a Range';
is [4, 5].iterator.pull-one, 4, '.iterator of an Array';
is set(7).iterator.pull-one, (7 => True), '.iterator of a Set yields Pairs';
is 42.iterator.pull-one, 42, '.iterator of a scalar';
