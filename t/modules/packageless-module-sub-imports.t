use Test;

# A sub of a package-less module file reads `Style::Default::ASCII`, which its
# own file imported, also when the caller's module declares a `Style` of its
# own (#20523).

plan 3;

use lib 't/lib';
use PackagelessSubImports::Caller;

is call-default(), 'ASCII d:ASCII', 'a parameter default of the package-less sub';
is call-body(), 'SINGLE', 'the package-less sub\'s body';
is own-member(), 1, 'the caller\'s own Style is still its own';
