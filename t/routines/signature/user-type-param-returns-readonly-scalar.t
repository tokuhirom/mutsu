use Test;

# A plain parameter returned bare is its read-only Scalar when its nominal type
# could hold an Iterable (#17094). For a user type that is a run-time question
# (#20065): a subset answers for its refinee, a class or role that does
# Iterable (or inherits an Iterable CORE class) itemizes, any other user type
# does not. Every answer is rakudo's; checked against it.

plan 11;

subset AnyS of Any where True;
is (-> AnyS $k { $k })(1).VAR.^name, 'Scalar', 'a subset of Any itemizes';

subset SS of AnyS where True;
is (-> SS $k { $k })(1).VAR.^name, 'Scalar', 'a subset of a subset of Any';

subset IntS of Int where * > 0;
is (-> IntS $k { $k })(3).VAR.^name, 'Int', 'a subset of Int does not';

class It does Iterable { method iterator { (1, 2).iterator } }
is (-> It $k { $k })(It.new).VAR.^name, 'Scalar', 'a class doing Iterable itemizes';

class L is List { }
is (-> L $k { $k })(L.new).VAR.^name, 'Scalar', 'a class inheriting List itemizes';

class C { }
is (-> C $k { $k })(C.new).VAR.^name, 'C', 'a plain user class does not';

role R { }
class D does R { }
is (-> R $k { $k })(D.new).VAR.^name, 'D', 'a plain user role does not';

sub f(AnyS $k) { $k }
is f(5).VAR.^name, 'Scalar', 'a sub tail';

sub g(C $k) { return $k }
is g(C.new).VAR.^name, 'C', 'a sub return of a non-itemizing type';

my @r = gather for (-> AnyS $k { $k })((1, 2)) { take $_ };
is @r.elems, 1, 'an itemized list return iterates as one item';

my @s = gather for (-> IntS $k { $k })(4) { take $_ };
is-deeply @s, [4], 'a non-itemizing return is the bare value';
