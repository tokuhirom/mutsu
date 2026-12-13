use Test;

# ADR-21132 D1: a mutable QuantHash's `.pairs` pair carries its weight's
# container, so `Pair.value` reads the live weight from every entry, not only
# from a `CallMethodMut` site.

plan 7;

my $b = BagHash.new(<a a b>);
for $b.pairs -> $p { $p.value++ if $p.key eq 'a' }
is $b<a>, 3, 'incrementing .value through a pair writes the weight';

my @p = $b.pairs.grep(*.key eq 'b');
is @p[0].value, 1, '.value reads the weight';
@p[0].value = 7;
is $b<b>, 7, 'assigning .value writes the weight';
is @p[0].value, 7, '.value reads the written weight';

my $q = $b.pairs.first(*.key eq 'a');
$b<a> = 5;
is $q.value, 5, '.value reads a weight written after the pair was made';
is $q.^find_method('value')($q), 5, '.^find_method reads the live weight';
my $name = 'value';
is $q."$name"(), 5, 'a quoted method name reads the live weight';
