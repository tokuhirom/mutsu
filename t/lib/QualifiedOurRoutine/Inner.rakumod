unit module QualifiedOurRoutine::Inner;

# Loaded by QualifiedOurRoutine, not by the test file itself.
our $seen = '';

our sub g(|c) { $seen = c.list.elems ~ '/' ~ c.hash.keys.sort.join(','); 'r' }
