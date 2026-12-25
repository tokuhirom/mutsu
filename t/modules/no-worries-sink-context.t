use Test;

# `no worries` drops the "Useless use ... in sink context" worries of its
# scope; the state the scope ends with counts, as for `use fatal` (#24016).

plan 16;

sub worries(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close).comb(/'Useless use of ' <( .*? )> ' in sink context'/).join('|')
}

is worries('no worries; 1; 2+3; say 4'), '', 'the mainline';
is worries('no worries; sub f($x) { $x+1; 3 }; f(1)'), '', 'a routine under it';
is worries('no worries; for 1..2 { "a" }; if 1 { 5; 6 }'), '', 'blocks under it';
is worries('no worries; class A { method m { 5; 6 } }'), '', 'a method under it';
is worries('no worries; my &c = { 1; 2 }; say (do { 1; 2 })'), '', 'closures under it';
is worries('no worries; my $s = 5; $s if 1; $s for 1..2;'), '', 'modified statements';
is worries('sub f($x) { no worries; $x+1; 3 }; f(1)'), '', 'inside a routine';
is worries('sub f($x) { $x+1; no worries; 3 }; f(1)'), '', 'written after the statement';
is worries('{ no worries; 1; Nil }; 2; Nil'), 'constant integer 2', 'it ends with its block';
is worries('no worries; { use worries; 1; Nil }; 2; Nil'), 'constant integer 1',
    'use worries in an inner block';
is worries('1; no worries; 2; use worries; 3; Nil').comb(/\d/).join, '123',
    'use worries at the end of the scope';
is worries('no worries; EVAL q[my $x = 3; $x + 1; 1]'), '$x + 1', 'an EVAL has its own';
is worries('no worries "foo"; 1; Nil'), '', 'with an argument';

my $proc = run $*EXECUTABLE, '-e', 'use fatal; no worries; 1; say 3', :out, :err;
is $proc.out.slurp(:close), '', 'use fatal wins';
$proc.err.slurp(:close);

# A statement with a modifier is named by its expression, and pointed at.
is worries('my $s = 5; $s + 1 while $s++ < 7;'),  '$s + 1', 'the expression alone is named';
$proc = run $*EXECUTABLE, '-e', 'my $s = 5; $s if 1; say 5', :out, :err;
$proc.out.slurp(:close);
like $proc.err.slurp(:close), /'------>' .*? 'my $s = 5; ' .*? '$s if 1; say 5'/,
    'and the report points at it';
