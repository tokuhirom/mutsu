unit module ListedNamesakes;
our @v = 3; our %hv = b => 2;
sub no-args is export { @v.raku }
sub with-args($x) is export { @v.raku }
sub own-my is export { my $l = 1; @v.raku }
sub edits is export { @v.push(9); @v.elems }
sub hash-read is export { %hv.raku }
sub hash-edit($x) is export { %hv<z> = 1; %hv.raku }
class Reader is export { method m { @v.raku } }
