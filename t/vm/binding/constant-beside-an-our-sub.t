use Test;
plan 12;

module M {
    constant O = 3;
    our sub O { 4 }
}
is M::O, 3, 'package term';
is &M::O(), 4, 'explicit routine call';
throws-like { M::O() }, X::Method::NotFound, method => 'CALL-ME',
    'parentheses apply to the constant (#24254)';
dies-ok { M::O(); 1 }, 'a sunk call also applies to the constant';

module N {
    our sub action($x) { $x - 2 }
    constant action = -> $x, :$add = 2 { $x + $add };
    our sub other { 11 }
}
is N::action(5), 7, 'callable constant declared after the sub';
is N::action(5, :add(6)), 11, 'named arguments reach the callable';
is &N::action(5), 3, 'the sub remains callable';
is N::other(), 11, 'ordinary qualified calls are unchanged';
sub nested { N::action(6) }
is nested(), 8, 'the enclosing scope supplies the term';
module Outer { module Inner { constant O = 3; our sub O { 4 } } }
dies-ok { Outer::Inner::O() }, 'nested package constant';
class C { constant O = 3; our sub O { 4 } }
dies-ok { C::O() }, 'class constant';
module Hidden { my constant O = 3; our sub O { 4 } }
is Hidden::O(), 4, 'a private constant does not hide the public sub';
