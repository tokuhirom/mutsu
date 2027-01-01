# No package declaration: the `our` variables are of GLOBAL.
our $v is export = 1;
our @a is export = 1, 2;
our %h is export = k => 1;
our $o is export = {k => 1};

sub reset is export { $v = 1; @a = 1, 2; %h = k => 1; $o = {k => 1} }
sub seen is export { "$v @a[] {%h.raku} {$o<k>}" }
sub temps is export { temp $v = 3; temp @a = 9, 9; temp %h = z => 1; seen }
sub temps-and-dies is export { temp $v = 3; temp @a = 9; die "x" }
sub temp-changes is export { temp $v; $v = 4; temp @a; @a.push: 5; seen }
sub temp-twice is export { temp $v = 3; { temp $v = 4; }; my $s = $v; $s }
sub temp-elements is export { temp @a[0] = 9; temp %h<k> = 8; seen }
sub lets is export { let $v = 5; let @a = 7; Nil }
sub lets-stay is export { let $v = 5; 1 }
sub elements is export { @a[0] = 9; %h<k> = 8; $o<k> = 7; seen }
sub slices is export { @a[0, 1] = 8, 9; %h<p q> = 1, 2; %h<p>:delete; %h<k>:delete; seen }
sub increments is export { $v++; $v += 2; @a[1]++; %h<k> += 4; seen }
sub appends is export { $v ~= 2; seen }
