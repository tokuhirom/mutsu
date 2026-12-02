# Fixture for t/routines/routine-own-decl-shadows-unit-lexical.t (#19887):
# each routine declares its own variable named like a unit-level one.
unit module ShadowDecl;
my @parts = 1, 2;
my %h = a => 1;
our @shared = 1;
sub typed-array() is export { my Int @parts = 6, 7, 8, 9; @parts.elems }
sub unit-parts() is export { @parts.elems }
sub typed-hash() is export { my Str %h = b => 'x', c => 'y'; %h.elems }
sub unit-hash() is export { %h.elems }
sub default-array() is export { my @parts is default(0) = 5, 6, 7; @parts.elems }
sub shaped-array() is export { my @parts[3] = 4, 5, 6; @parts.elems }
sub nil-list() is export { my @parts = 4, Nil, 6; @parts.elems }
sub our-decl() is export { our @shared = 3, 4, 5; @shared.elems }
sub our-read() is export { @ShadowDecl::shared.elems }
sub unit-write() is export { @parts = 9, 9, 9; @parts.elems }
