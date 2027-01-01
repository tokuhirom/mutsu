# Exported variables that the module's own routines change and read.
unit module ReadsAndWritesItsExports;

our $plain is export = 1;
our Int $typed is export = 1;
our $unset is export;

sub change-exports() is export { $plain = 5; $typed = 6; $unset = 'set'; True }
sub exports-inside() is export { ($plain, $typed, $unset).join(',') }
