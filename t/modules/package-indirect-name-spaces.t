use Test;

# Whitespace is allowed inside an indirect name lookup's parentheses:
# `&::( $name )` (ProcStats, found by the REA-only ecosystem sweep).

plan 4;

sub handler { 42 }
my $name = 'handler';
is &::( $name )(), 42, '&::( $name )';
our $pkg-var = 5;
is $::( 'pkg-var' ), 5, '$::( "name" )';
our @pkg-arr = 1, 2;
is @::( 'pkg-arr' ).elems, 2, '@::( "name" )';
module M { our sub f { 7 } }
is &::( 'M' )::f(), 7, '&::( "Pkg" )::name';
