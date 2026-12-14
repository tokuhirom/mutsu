use Test;

# Inside a `try`, an undeclared dynamic variable's read is fatalized like a
# call result: it throws, unless it is the operand of a truth or
# definedness test (Operator::feq's `try { require ::($*FEQLIB || 'Default') }`).
# Checked against rakudo.

plan 8;

my $r;
try { $r = $*NOT-DECLARED-FEQ || 'dflt' }
is $r, 'dflt', '|| operand is not fatalized';

$r = Nil;
try { $r = $*NOT-DECLARED-FEQ // 'dor' }
is $r, 'dor', '// operand is not fatalized';

$r = Nil;
try { if $*NOT-DECLARED-FEQ { $r = 'yes' } else { $r = 'no' } }
is $r, 'no', 'if condition is not fatalized';

$r = Nil;
try { $r = ?$*NOT-DECLARED-FEQ }
is $r, False, 'prefix ? operand is not fatalized';

$r = Nil;
try { $r = ::($*NOT-DECLARED-FEQ || 'Int').^name }
is $r, 'Int', 'inside an indirect name lookup';

$r = 'unset';
try { $r = $*NOT-DECLARED-FEQ }
is $r, 'unset', 'a plain read still throws';
is $!.^name, 'X::Dynamic::NotFound', 'with X::Dynamic::NotFound';

my @a;
try { @a = @*NOT-DECLARED-FEQ-ARRAY || (1, 2) }
is-deeply @a, [1, 2], 'an @-sigil dynamic as a || operand';
