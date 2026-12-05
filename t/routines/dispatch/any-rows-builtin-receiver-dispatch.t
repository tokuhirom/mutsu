use Test;

# `Any`'s owner-only rows answer a plain built-in receiver straight from the
# VM's native entry, over the catalogued MRO of its type, rather than through
# the by-name dispatcher (#20296). The answers are unchanged
# (any-rows-augmented-builtin.t covers an `augment`ed type).

plan 10;

my @a = 3, 1, 2, 2;
is-deeply @a.Set, set(1, 2, 3), 'Array.Set';
is-deeply @a.Bag, bag(3, 1, 2, 2), 'Array.Bag';
is @a.Mix.total, 4, 'Array.Mix';
isa-ok @a.SetHash, SetHash, 'Array.SetHash';
is-deeply (1, 2, 2).Bag, bag(1, 2, 2), 'List.Bag';
my %h = a => 1, b => 2;
is-deeply %h.Set, set(<a b>), 'Hash.Set';
is @a.min, 1, 'Array.min';
is @a.first(* > 2), 3, 'Array.first';
is-deeply 42.Set, set(42), 'Int.Set';

my $s = (1, 2).map(* + 1);
my $it = $s.iterator;
throws-like { $s.iterator }, X::Seq::Consumed, 'a Seq is still consumed once';
