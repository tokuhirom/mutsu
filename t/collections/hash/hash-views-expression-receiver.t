use Test;

# `.values` / `.kv` / `.pairs` on a Hash or Array an expression produced (an
# accessor's value) hand out the receiver's element containers, as they do
# on a variable, so an aliasing loop writes the attribute (#22596).

plan 12;

class T {
    has %.h;
    has @.a;
}

my $t = T.new(h => (a => 1, b => 2), a => [1, 2]);

for $t.h.values { $_++ }
is-deeply $t.h.sort.List, (a => 2, b => 3), 'Hash .values aliases the values';

for $t.h.kv -> $k, $v is rw { $v *= 10 }
is-deeply $t.h.sort.List, (a => 20, b => 30), 'Hash .kv aliases the values';

for $t.h.pairs { .value++ }
is-deeply $t.h.sort.List, (a => 21, b => 31), 'Hash .pairs values are writable';

for $t.a.values { $_++ }
is-deeply $t.a, [2, 3], 'Array .values aliases the elements';

for $t.a.kv -> $k, $v is rw { $v *= 10 }
is-deeply $t.a, [20, 30], 'Array .kv aliases the elements';

for $t.a.pairs { .value++ }
is-deeply $t.a, [21, 31], 'Array .pairs values are writable';

my $sum = 0;
for $t.h.values { $sum += $_ }
is $sum, 52, 'a read-only loop over Hash .values';

my %seen;
for $t.h.kv -> $k, $v { %seen{$k} = $v }
is-deeply %seen, {a => 21, b => 31}, 'a read-only loop over Hash .kv';

is $t.h.kv.elems, 4, 'Hash .kv has a key and a value per pair';
is $t.a.values.sum, 52, 'Array .values as a value';

my %h = x => 1;
my $p = (%h, 1)[0];
for $p.values { $_ = 5 }
is %h<x>, 5, 'a Hash taken from a List still aliases its values';

throws-like { for (a => 1, b => 2).Map.values { $_++ } }, Exception,
    'an immutable Map keeps its values read-only';
