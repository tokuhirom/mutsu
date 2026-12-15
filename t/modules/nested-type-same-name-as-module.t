use Test;

# A class or role declared inside a `module`/`package` block of the same name is
# a nested `Dn::Dn`, as it is inside a same-named class. It used to be taken for
# the package itself, so `Dn::Dn` did not exist and a three-part bareword
# `Dn::Dn::C` died with "Could not find symbol '&C'" (#22311).
plan 7;

module Dn { class Dn { method m { 'inner' } }; class Dn::C {} }
is Dn::Dn.^name, 'Dn::Dn', 'the class is nested in the module';
is Dn::Dn.m, 'inner', 'its methods are reachable';
is Dn::Dn.WHO.keys.sort.join(','), 'C', 'the compound declaration lands in its stash';
is Dn::Dn::C.^name, 'Dn::Dn::C', 'a three-part bareword names it';
is ::('Dn::Dn::C').^name, 'Dn::Dn::C', 'so does the indirect lookup';

package P { class P {}; our $n = P.^name }
is $P::n, 'P::P', 'inside the package the short name is the nested class';

module R { role R { method m { 'rm' } } }
class K does R::R {}
is K.m, 'rm', 'a same-named role is nested too';
