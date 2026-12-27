# Exports for t/routines/own-routines-hide-imported-ones.t.
unit module ImportHidingRoutines;

sub tick is export { 'imported' }
multi sub pick-one(Int $x) is export { 'imported Int' }
multi sub pick-one(Str $x) is export { 'imported Str' }
class ImportHidingThing is export { method area { 'imported' } }
enum ImportHidingSide is export <Left Right>;
