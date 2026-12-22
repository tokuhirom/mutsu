use Test;

# The argument of `is default(...)` on an attribute a role declares is
# evaluated once, at the role's declaration, and every class composing the role
# shares the value (#23061). One that names something only composition binds
# still means that thing in each class.

plan 11;

my $calls = 0;
sub counted() { ++$calls; 7 }
role Counted { has $.a is default(counted()) }
class C1 does Counted { }
class C2 does Counted { }
C1.new for ^3;
is C1.new.a + C2.new.a, 14, 'instances start with the default';
cmp-ok $calls, '<=', 1, 'constructing instances does not evaluate the argument again';

role Shared { has $.a is rw is default([]) }
class S1 does Shared { }
class S2 does Shared { }
ok S1.new.a === S1.new.a, 'instances of a class share the default object';
ok S1.new.a === S2.new.a, 'so do two classes composing the role';
my $s = S1.new(a => 3);
$s.a = Nil;
ok $s.a === S2.new.a, 'assigning Nil restores the same object';

role Outer does Shared { }
class S3 does Outer { }
ok S3.new.a === S1.new.a, 'also through another role';

role Param[::T] { has $.a is default([]) }
class P1 does Param[Int] { }
class P2 does Param[Str] { }
ok P1.new.a === P2.new.a, 'a parameterized role shares it too';

role Typed[::T] { has $.a is default(T); has $.b is default(Array[T]) }
class T1 does Typed[Int] { }
class T2 does Typed[Str] { }
is-deeply (T1.new.a, T2.new.a), (Int, Str), 'a type parameter is each composition\'s own';
is-deeply (T1.new.b, T2.new.b), (Array[Int], Array[Str]), 'inside another type too';

role Self { has $.a is default(::?CLASS) }
class K1 does Self { }
class K2 does Self { }
is-deeply (K1.new.a, K2.new.a), (K1, K2), '::?CLASS is the composing class';

role Inner { my class In { }; has $.a is default(In) }
class I1 does Inner { }
is I1.new.a.^name, 'Inner::In', 'a type declared in the role body resolves';
