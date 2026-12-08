use Test;
use lib $*PROGRAM.parent(3).add($*SPEC.catdir(<lib>));
use ExportStashMod;

# Source spelling wrappers in a retained main-unit parse must not hide a
# statically folded use-lib path from the following compile-time import.
plan 1;
is greet(), 'hi', 'the module resolves through the computed use-lib path';
