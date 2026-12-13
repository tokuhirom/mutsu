unit module CompileTimeProgramName;
# Compile-time code of a module sees the module's own file as the program
# (#21922); its mainline and its routines see the importer's.
constant NAME = $*PROGRAM-NAME;
constant PROGRAM = $*PROGRAM;
constant INTERACTIVE = $*PROGRAM-NAME eq '-e' | '-' | 'interactive';
my $begin-name;
BEGIN $begin-name = $*PROGRAM-NAME;
my $mainline-name = $*PROGRAM-NAME;
sub compile-time-name is export { NAME }
sub compile-time-program is export { PROGRAM }
sub interactive is export { so INTERACTIVE }
sub begin-name is export { $begin-name }
sub mainline-name is export { $mainline-name }
sub run-time-name is export { $*PROGRAM-NAME }
