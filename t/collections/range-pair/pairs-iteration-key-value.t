use Test;

# `.key` / `.value` on a Pair held in a variable (the topic of a `for` over a
# hash's pairs, as JSON::Fast's encoder reads them) answer from the Pair's own
# row without the mutable dispatch chain. Every answer must stay the chain's:
# a hash value written through `.value`, a Bag weight read live, a Failure, a
# user augment of Pair and an `Enum` pair keep their own behaviour.

plan 11;

my %h = a => 1, b => 2;
my @k; my @v;
for %h.pairs.sort(*.key) { @k.push: .key; @v.push: .value }
is @k.join(','), 'a,b', '.key of each pair';
is @v.join(','), '1,2', '.value of each pair';

my $p = x => 42;
is $p.key, 'x', '.key on a pair variable';
is $p.value, 42, '.value on a pair variable';

# A hash pair's value is its element: assigning through it writes the hash.
for %h.pairs { .value = 10 if .key eq 'a' }
is %h<a>, 10, '.value of a hash pair is writable and reaches the hash';

# A mutable Bag's pairs read the live weight.
my $bag = BagHash.new(<a a b>);
for $bag.pairs { if .key eq 'a' { .value++ } }
is $bag<a>, 3, 'a BagHash weight through .value';

my $vp = 1 => 'one';
is $vp.key, 1, 'a non-Str key';
is $vp.value, 'one', 'and its value';

my $e = Order::Less;
is $e.key, 'Less', '.key of an enum value';

my $pv = (a => 1);
is $pv.kv.join(','), 'a,1', 'another Pair method still dispatches';

class P2 is Pair { method value { 'overridden' } }
my $p2 = P2.new(key => 'k', value => 'v');
is $p2.value, 'overridden', 'a Pair subclass keeps its own method';
