use Test;

# Two leftovers of #22294 (#22295), expected values from rakudo 2026.11:
# a class body's sigilless `my \k` is that class's own static, and a constant
# exported from a package block of a module imports with its value.
plan 4;

my \k = "o";
class A { my \k = "a"; method t { k } }
class B { my \k = "b"; method t { k } }
is A.t ~ B.t ~ k, 'abo', 'each class reads its own sigilless static';

package P { class C { my \j = "c"; method t { j } }; class D { my \j = "d"; method t { j } } }
is P::C.t ~ P::D.t, 'cd', 'also for classes in one package block';

use lib 't/lib-export-constant-package-block';
use PkgBlockConst;
is CC, 5, 'a constant exported from a package block imports its value';
is $pbv, 7, 'so does an exported our variable';
