use Test;

# `.?name` answers Nil only for its own receiver's miss. A miss of the same
# name inside the method the receiver did find propagates, even when the
# inner invocant's type is a parent of the receiver's (#22258).

plan 6;

class C { method close { Any.close } }
throws-like { C.new.?close }, X::Method::NotFound,
    'an inner Any.close miss inside C.close propagates through .?';

class P { }
class K is P { method go { P.new.go } }
throws-like { K.new.?go }, X::Method::NotFound,
    'an inner miss on a parent-class instance propagates too';

class D { method x { 1 } }
is-deeply D.new.?nosuch, Nil, 'the receiver own miss is still Nil';
is-deeply C.?nosuch, Nil, 'a type object receiver own miss is Nil';

class E is Array { }
is-deeply E.new.?nosuch, Nil, 'a core-parent subclass own miss is Nil';

class F { method close { 42 } }
is F.new.?close, 42, 'a found method still answers';
