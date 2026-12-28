unit module QualifiedOurRoutine;

# Loaded for t/routines/listop-qualified-our-routine.t: `our` routines that
# are called by their package-qualified name without parentheses.
use QualifiedOurRoutine::Inner;

our $seen = '';

our sub f(|c) { $seen = c.list.elems ~ '/' ~ c.hash.keys.sort.join(','); 'r' }

our sub e(|c) is export { $seen = 'e' ~ c.list.elems; 'r' }

our proto p(|) {*}
multi p(|c) { $seen = 'p' ~ c.list.elems; 'r' }

our constant limit = 3;

package Nested {
    our sub h(|c) { $QualifiedOurRoutine::seen = 'h' ~ c.list.elems; 'r' }
}
