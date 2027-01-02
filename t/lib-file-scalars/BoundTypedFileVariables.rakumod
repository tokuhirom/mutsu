unit module BoundTypedFileVariables;

# Each sub has a variable of the file to itself.
my @a := Array[Int].new(5);
sub assign-after-a-loop is export { for 1 { my @a := Array[Int].new(68) }; try { @a = "q", 1 }; @a.raku }
my @b := Array[Int].new(5);
sub assign-other is export { try { @b = "q", 1 }; @b.raku }
my @c := Array[Int].new(5);
sub assign-same is export { for 1 { my Str @c = "a" }; try { @c = 7, 8 }; @c.raku }
my @d := Array[Int].new(5);
sub assign-in-a-closure is export { my &in = { @d = "q", 3 }; try { in() }; @d.raku }
my @e := Array[Int].new(5);
sub assign-after-a-bind is export { @e := ["t"]; @e = "u", 2; @e.raku }
my %f := Hash[Int].new((a => 5));
sub assign-hash is export { for 1 { my %f := Hash[Int].new }; try { %f = q => "q" }; %f.raku }
my %g := Hash[Int, Str].new((a => 5));
sub assign-keyed-hash is export { try { %g = q => 7 }; try { %g = r => "r" }; %g.raku }
our @h := Array[Int].new(5);
sub assign-our is export { try { @h = "q", 1 }; @h.raku }
my Int @i = 5;
sub our-in-a-block is export { my $seen; if 1 { our @i := Array[Str].new("s"); @i = "a", "b"; $seen = @i.raku }; $seen ~ @i.raku }
my @j := [5];
sub assign-untyped is export { for 1 { my Int @j = 1 }; @j = "q", 1; @j.raku }
