class TypedOurNamesake {}
our Int @v = 1, 2; our Int %h = a => 1;
sub array-bind is export { my @v := ["x", 2]; @v.raku }
sub hash-bind is export { my %h := {a => "x"}; %h.raku }
sub array-bind-in-a-block is export { { my @v := ["x"]; @v.raku } }
sub hash-bind-in-a-block is export { { my %h := {b => "x"}; %h.raku } }
sub bind-in-a-nested-sub is export { sub inner { my @v := ["x"]; @v.raku }; inner() }
sub own-type is export { my Str @v := Array[Str].new("x"); @v.raku }
sub own-type-refuses is export { my Str @v := ["x"]; @v.raku }
sub bound-again is export { my @v := ["x"]; @v := [5]; @v.raku }
sub declared-then-bound is export { my @v; @v := ["x"]; @v.raku }
sub hash-declared-then-bound is export { my %h; %h := {a => "x"}; %h.raku }
sub files-array-refuses is export { @v := [83, 1]; @v.raku }
sub files-hash-refuses is export { %h := {a => 1}; %h.raku }
