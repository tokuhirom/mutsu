use Test;

# What a program's top-level `use` imports is lexical to the program: the code
# of a module never sees it, whichever of the two loaded first. The program's
# parse-time `use` imports at parse time (ADR-17558 §7.19), and that import
# once aliased the routines into the shared routine registry, where a grammar
# action's core `make` in another module found the imported `make` instead.

plan 5;

use lib 't/lib';
use ImportInvisibleActions;
use ImportInvisibleMake;

is make(1), 'imported make: 1', 'the program calls the routine it imported';
is imported-only(), 'imported-only', 'the program sees every routine it imported';
is import-invisible-parse('abc'), 'abc!',
    "a module's grammar action calls the core make, not the program's import";
throws-like { import-invisible-lookup() }, X::Undeclared::Symbols,
    "a module's code does not find a routine only the program imported";

my $later = run $*EXECUTABLE, '-It/lib', '-e',
    'use ImportInvisibleMake; use ImportInvisibleActions; print import-invisible-parse("xyz")',
    :out, :err;
is $later.out.slurp(:close), 'xyz!',
    'a module loaded after the import does not see it either';
