use v6;
use Test;

# ADR-20414 B1 (#20166): under `no strict`, an undeclared variable is a package
# variable that rakudo auto-declares where it is first used. A BEGIN that
# writes one runs when the parse reaches it, at the top level and in a
# routine. The program then reads the same package variable. Every
# expectation is what rakudo prints.

plan 9;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close) ~ $proc.err.slurp(:close).lines.grep(/'not declared'/).join("\n")
}

is run-code('no strict; BEGIN { $a1 = 1 }; BEGIN say "parse $a1"; 1 +;'), "parse 1\n",
    'a top-level BEGIN that writes an auto-declared variable runs at parse time';
is run-code('sub f { no strict; BEGIN { $a2 = 2 } }; { no strict; BEGIN say "parse $a2" }; 1 +;'),
    "parse 2\n", 'so does one in a routine, and a later BEGIN reads what it left';
like run-code('{ no strict; { use strict; BEGIN { $a3 = 1 } } }'), /'not declared'/,
    'a `use strict` in a scope inside turns the pragma back on';

no strict;
BEGIN { $scalar = 1 }
BEGIN { $scalar++ }
is $scalar, 2, 'a later BEGIN starts from what an earlier one left';
$scalar = 7;
is $GLOBAL::scalar, 7, 'the unit writes the same package variable';

BEGIN { @list = 1, 2 }
BEGIN { @list.push(3) }
is @list.join(','), '1,2,3', 'an array';

BEGIN { %hash<a> = 1 }
BEGIN { $seen = %hash<a> }
is $seen, 1, 'an autovivifying element store is kept for a later BEGIN';
is %hash<a>, 1, 'and for the program';

sub reads-it { BEGIN { $shared = 1 }; $shared }
$shared = 5;
is reads-it(), 5, 'a routine and the unit share the package variable';
