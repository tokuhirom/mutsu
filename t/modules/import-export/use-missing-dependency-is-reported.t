use Test;

# A module whose dependency is missing reports the missing module, not a
# redeclaration of what the module had declared before it failed (#23205).

plan 5;

use lib 't/lib';

for 'use MissingDepOuter; ff(1)', '{ use MissingDepOuter; ff(1) }' -> $code {
    my $err;
    try { EVAL $code; CATCH { default { $err = $_ } } }
    like $err.message, /'Could not find NoSuchModuleAtAll'/, "$code names the missing module";
    unlike $err.message, /Redeclaration/, "$code reports no redeclaration";
}

my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', 'use MissingDepOuter; say ff(1)', :out, :err;
like $proc.err.slurp(:close), /'===SORRY!===' .* 'Could not find NoSuchModuleAtAll'/,
    'a program reports it as a compile error';
