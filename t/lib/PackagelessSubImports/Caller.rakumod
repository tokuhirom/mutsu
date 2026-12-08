# Declares a `Style` of its own and calls the package-less subs
# (Getopt::Advance::Utils's `class Style`, #20523).
unit module PackagelessSubImports::Caller;
use PackagelessSubImports::Table;

class Style is export { enum < LONG SHORT > }

sub call-default() is export { table-style() }
sub call-body() is export { body-style() }
sub own-member() is export { Style::SHORT.Int }
