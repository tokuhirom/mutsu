use Test;
use lib 't/lib';
use SpecTierExportedNode;

# ADR-22739: a specialized body reads an exported class by name
# (`SpecTierNode.new(...)` in the module's own methods).

plan 3;

my $m = SpecTierMaker.new;
for ^300 { $m.store($_) }
isa-ok $m.last, SpecTierNode, 'the exported class, by name';
is $m.last.value, 299, 'its value';
my @made;
for ^300 { @made.push: $m.make($_) }
is @made[299].value, 299, 'a constructor call returned from a method';
