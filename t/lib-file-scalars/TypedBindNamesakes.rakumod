unit module TypedBindNamesakes;
my Int @v = 1, 2; my Int %h = a => 1;
my %u = o => 1; my @u = 7, 8; my &c = { 1 };
sub array-bind is export { my @v := ["x", 2]; @v.raku }
sub hash-bind is export { my %h := {a => "x"}; %h.raku }
sub array-bind-in-a-block is export { { my @v := ["x"]; @v.raku } }
sub hash-bind-in-a-block is export { { my %h := {b => "x"}; %h.raku } }
sub bind-in-a-nested-sub is export { sub inner { my @v := ["x"]; @v.raku }; inner() }
sub files-array-after-a-loop is export { my @o = "x", 9; for 1 { my @v := Array[Int].new(5) }; @v := @o; @v.raku }
sub files-hash-after-a-loop is export { my %o = a => "x"; for 1 { my %h := Hash[Int].new }; %h := %o; %h.raku }
sub own-type is export { my Str @v := Array[Str].new("x"); @v.raku }
sub own-type-refuses is export { my Str @v := ["x"]; @v.raku }
sub bound-again is export { my @v := ["x"]; @v := [5]; @v.raku }
sub declared-then-bound is export { my @v; @v := ["x"]; @v.raku }
sub hash-declared-then-bound is export { my %h; %h := {a => "x"}; %h.raku }
sub files-array-refuses is export { @v := [83, 1]; @v.raku }
sub files-hash-refuses is export { %h := {a => 1}; %h.raku }
sub block-hash is export { { my %u := {a => 1}; }; %u.raku }
sub loop-hash is export { for 1..2 { my %u := {a => $_}; }; %u.raku }
sub if-hash is export { if 1 { my %u := {a => 1}; }; %u.raku }
sub block-array is export { { my @u := [1]; }; @u.raku }
sub block-code is export { { my &c := { 5 }; }; c() }
sub own-hash-in-a-closure is export { my %u := {q => 1}; my &d = { %u<r> = 2; %u.elems }; d() ~ %u.elems }
sub files is export { "%u.raku() @u.raku() {c()}" }
