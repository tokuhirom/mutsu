use Test;

# A loop kernel's `%h{$k}++` / `%h{$k} = $v` / `%h{$k}` reads the hash in
# place, whether the slot holds the hash itself or a closure has captured it.

plan 5;

my %counts;
for 1 .. 100_000 { %counts{$_ % 1_000}++ }
is %counts.elems, 1000, 'every key created';
is %counts{7}, 100, 'each key counted';

my %down = (1 => 10);
for 1 .. 5000 { %down{$_ % 3}-- }
is %down.sort.map({ "{.key}={.value}" }).join(','), '0=-1666,1=-1657,2=-1667', 'decrement, existing and new keys';

my %seen;
my &peek = { %seen.elems };
for 1 .. 5000 { %seen{$_ % 10} = $_ }
is peek(), 10, 'a captured hash is stored into';
is %seen{3}, 4993, 'the last store wins';
