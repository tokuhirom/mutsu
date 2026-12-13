use Test;
use lib 't/lib';

# The head of a compound class name is a package rakudo vivifies (`B` of
# `class B::C {}`), including after a `use` of a module that declares one
# (#21601). mutsu read a one-letter head, and any head a module declared, as
# the bare word's string. Checked against raku 2026.11.

plan 9;

class B::C { }
is B.^name, 'B', 'a one-letter head is the package';
is B.WHAT.raku, 'B', 'its type object';
is B.HOW.^name, 'Perl6::Metamodel::PackageHOW', 'it is a package';
nok B.defined, 'a type object is undefined';
is B::C.^name, 'B::C', 'the class itself is unchanged';

class Bb::C { }
is Bb.^name, 'Bb', 'a longer head is the package too';

use HeadPkgViv::Leaf;
is HeadPkgViv.^name, 'HeadPkgViv', 'a head a loaded module declared is the package';
is HeadPkgViv.HOW.^name, 'Perl6::Metamodel::PackageHOW', 'that head is a package';
is HeadPkgViv::Leaf.hello, 'leaf', 'the module class still resolves';
