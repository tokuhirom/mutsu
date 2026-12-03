unit module ImportInvisibleMake;

# Exported routines an importer's import of must not reach the code of another
# module: one named like a core routine (`make`), one no other code declares.
sub make(Mu $value) is export { "imported make: $value" }
sub imported-only() is export { 'imported-only' }
