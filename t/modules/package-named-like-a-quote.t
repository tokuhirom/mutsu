use Test;

# #23495: a package named like a quote language is a term wherever a comma or
# another delimiter follows it, as such a class is.

plan 8;

is qx,echo a,.trim, 'a', 'without a declaration it is a quote';

{ package Q {}; is (Q, 1, 2).elems, 3, 'package Q' }
{ package qq {}; is (qq, 1).elems, 2, 'package qq' }
{ module q { our sub list { (q, 1, 2).elems } }; is q::list(), 3, 'inside module q' }
{ package qw { our $x = (qw, 1, 2).elems }; is $qw::x, 3, 'inside package qw' }
{ class qqw::R {}; is (qqw, 1, 2).elems, 3, 'the package of class qqw::R' }
{ package qww::R {}; is (qww, 1, 2).elems, 3, 'the package of package qww::R' }
{ class qqww {}; is (qqww, 1, 2).elems, 3, 'class qqww' }
