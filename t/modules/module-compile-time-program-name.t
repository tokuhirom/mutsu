use lib 't/lib';
use Test;

# A module's compile-time code (a `constant`, a BEGIN) sees the module's own
# file as `$*PROGRAM-NAME` / `$*PROGRAM`, as in rakudo, where a module compiles
# in its precompilation process, whoever imports it; its mainline and its
# routines see the importing program's. A value baked from the importer's name
# made FindBin's IS-INTERACTIVE depend on which program loaded it first (#21922).
use CompileTimeProgramName;

plan 8;

ok compile-time-name().ends-with('t/lib/CompileTimeProgramName.rakumod'),
    'a constant sees the module file as $*PROGRAM-NAME';
is compile-time-name(), compile-time-name().IO.absolute, 'as an absolute path';
isa-ok compile-time-program(), IO::Path, '$*PROGRAM is an IO::Path';
is compile-time-program().Str, compile-time-name(), 'naming the same file';
nok interactive(), 'a test of the program name at compile time is about the module';
is begin-name(), compile-time-name(), 'a BEGIN sees it too';
is run-time-name(), $*PROGRAM-NAME, "a routine called at run time sees the importer's";
is mainline-name(), $*PROGRAM-NAME, "the module's mainline sees the importer's";
