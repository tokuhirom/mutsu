use Test;

plan 6;

# Package-scoped names written after earlier lookups are still found, in the
# package that declares them and through a qualified name.
package P1 { our $shared = 'p1'; our sub who { 'p1' } }
package P2 { our $shared = 'p2'; our sub who { 'p2' } }

is $P1::shared ~ $P2::shared, 'p1p2', 'same-named package variables in two packages';
is P1::who() ~ P2::who(), 'p1p2', 'same-named package routines in two packages';

$P1::shared = 'again';
is $P1::shared, 'again', 'a rewritten package variable reads back';

$P2::late = 'late';
is $P2::late, 'late', 'a name a package gains later is found';
nok $P1::late.defined, 'and the other package does not have it';

package P3 { our $shared = 'p3' }
is $P3::shared, 'p3', 'a package declared after the lookups is found';
