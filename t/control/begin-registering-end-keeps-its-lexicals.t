use v6;
use Test;

# An `END` a `BEGIN` block registers reads that `BEGIN`'s lexicals when the
# program ends, and an `END` of an ordinary block reads its own (#20316).
# Such a `BEGIN` waits for the BEGIN-time prologue rather than running at
# parse time, which does not keep the lexicals for the END run. Every
# expectation is what rakudo prints.

plan 1;

my $code = q:to/CODE/;
    { { my $a = 42; END { say "block: $a" } } }
    { BEGIN { my $a = 43; END { say "begin: $a" } } }
    CODE

my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
is $proc.out.slurp(:close), "begin: 43\nblock: 42\n",
    'each END reads the lexicals of the block it was declared in';
