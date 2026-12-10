use v6;
use lib 't/lib-imported-proto-core-name';
use Test;

# An imported `proto` named like a core routine that mutsu answers through its
# core-code-ref table (`combinations`, `pick`, ...) shadows the core routine:
# the call dispatches to the module's candidates (List::Utils' `combinations`).

plan 5;

use ImportedCombos;

is combinations(<a b c>, 2), 'mine 2', 'a two-argument call reaches the module candidate';
is combinations(<a b c>), 'mine all', 'so does a one-argument call';
is pick('x'), 'picked x', 'another core-code-ref name dispatches to the module too';
my &c = &combinations;
is c(<a b>, 1), 'mine 1', 'through the code value as well';
is (1, 2, 3).combinations(2).elems, 3, 'the core method is untouched';
