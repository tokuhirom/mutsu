use Test;

plan 7;

sub replace(\item) { item = 5 }

my %hash-list = a => [1, 2];
replace(%hash-list.list[0].value);
is-deeply %hash-list, {a => 5}, 'a raw parameter aliases a hash .list Pair value';

my %hash-List = e => [10, 11];
replace(%hash-List.List[0].value);
is-deeply %hash-List, {e => 5}, 'a raw parameter aliases a hash .List Pair value';

my %hash-pairs = b => [3, 4];
replace(%hash-pairs.pairs[0].value);
is-deeply %hash-pairs, {b => 5}, 'a raw parameter aliases a hash .pairs value';

my $source = [6, 7];
my $pair = 'c' => $source;
replace($pair.value);
is $source, 5, 'a raw parameter aliases a scalar-backed Pair value';
is $pair.value, 5, 'the Pair reads the replaced value';

my $new-source = [8, 9];
my $new-pair = Pair.new('d', $new-source);
replace($new-pair.value);
is $new-source, 5, 'a raw parameter aliases a Pair.new scalar-backed value';
is $new-pair.value, 5, 'the Pair.new value reads the replacement';
