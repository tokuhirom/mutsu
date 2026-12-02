unit module RoutineArrayShadow;

my @parts = 1, 2;
@parts.push(3);

my @rows;
for ^2 -> $i { my @row = $i, $i * 10; @rows.push(@row.elems) }

sub own-parts() is export { my @parts = 7, 8, 9, 10, 11; @parts.push(12); @parts.elems }
sub unit-parts() is export { @parts.elems }
sub unit-rows() is export { @rows.join(",") }
