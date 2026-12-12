use Test;

# A constant of colon pairs names export tags in an `is export(...)` trait
# also when the parse ran its initializer and put the value in its place: the
# tags are read from the colon pairs as written. In the program the constant
# always ran at parse; in a module it does since a module's value-position
# `BEGIN` runs at its parse (ADR-21056). The output was checked against rakudo.

plan 3;

my $code = q:to/CODE/;
    constant TAGS = |( :resolve, :verbose );
    constant LIST = ( :alpha, :beta );
    sub p() is export( :P, TAGS ) { 42 }
    sub q() is export( LIST ) { 7 }
    say p() + q();
    say EXPORT::resolve::.keys.sort.join(',');
    say EXPORT::beta::.keys.sort.join(',');
    CODE

my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
my @lines = $proc.out.slurp(:close).lines;
is @lines[0], '49', 'the routines declare';
is @lines[1], '&p', 'a slipped list of colon pairs names tags';
is @lines[2], '&q', 'so does a plain list of them';
