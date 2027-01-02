use Test;
use lib 't/lib';

# What a `use` in the block of a `.map`, an `if` or a `given` brings in ends
# with the block: neither the code after it nor an EVAL there sees it.

plan 14;

my $n = 75;
sub pk { 86 }

is (1,).map({ use BlockImportOverOuter; pk }).eager.join, '506', 'the block of a .map calls its import';
is pk, 86, 'the sub of the file after it';
is (1,).map({ use BlockImportOverOuter; $n }).eager.join, '501', 'the block of a .map reads its import';
is $n, 75, 'the variable of the file after it';
is EVAL(q{$n}), 75, 'an EVAL after it';

if 1 { use BlockImportOverOuter; is $n, 501, 'the block of an if' }
is EVAL(q{$n}), 75, 'an EVAL after an if';
given 1 { use BlockImportOverOuter; is $n, 501, 'the block of a given' }
is EVAL(q{$n}), 75, 'an EVAL after a given';

my $z = do given 1 { use BlockImportOverOuter; $n };
is $z, 501, 'the value of a given';
is EVAL(q{$n}), 75, 'an EVAL after its value';

my @outer = 53, 1;
sub g { (1,).map({ use BlockImportOverOuter; EVAL(q{$n.raku}) }).eager.join }
is g(), '501', 'an EVAL in the block of a .map of a routine';
is (1, 2).grep({ use BlockImportOverOuter; pk() > 100 }).join(' '), '1 2', 'the block of a .grep';
is pk, 86, 'the sub of the file after that';
