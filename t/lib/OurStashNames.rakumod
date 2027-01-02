unit module OurStashNames;
our @v = 1, 2;
our %h = z => 1;
sub osn-array is export { @OUR::v.raku }
sub osn-hash is export { %OUR::h.raku }
sub osn-push is export { @OUR::v.push: 3; @v.raku }
sub osn-loop is export { my @r; for @OUR::v { @r.push: $_ }; @r.raku }
sub osn-text is export { "@OUR::v[]" }
sub osn-symbolic is export { ::('@OUR::v').raku ~ ::('%OUR::h').raku }
sub osn-eval is export { EVAL '@OUR::v.raku' }
