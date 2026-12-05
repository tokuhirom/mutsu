use v6;
use Test;

# ADR-20166 (#20166): a top-level `BEGIN` that runs at parse time and leaves a
# routine in a variable (`BEGIN my $q = sub { ... }`) is replayed with that
# routine object. The RakuAST conversion of the unit carries it as it is,
# rather than trying to read it back as a routine the parser built, which
# failed the whole unit. Every expectation is what rakudo prints.

plan 4;

BEGIN my $q = sub ($x) { $x * 2 };
is $q(21), 42, 'a declared variable keeps the routine the BEGIN made';

my $r;
BEGIN $r = -> $x { $x + 1 };
is $r(41), 42, 'an assigned variable keeps the pointy block the BEGIN made';

BEGIN my $p = do { use Test; &pass };
is $p.name, 'pass', 'a routine a BEGIN fetched from a module it used';

my $begin-value = BEGIN sub { 'made at BEGIN time' };
is $begin-value(), 'made at BEGIN time', 'a value-form BEGIN that gives a routine';
