use Test;

# A parameter typed with a user class or role and `:D` binds on the light call
# path like the bare type does (ADR-22584). Every answer here is rakudo's.

plan 33;

role R { }
class C does R { has $.v }
class D is C { }
class E { }

# A plain sub.
sub by-class(C:D $x) { $x.v }
sub by-role(R:D $x) { $x.^name }
for ^3 {
    is by-class(C.new(v => $_)), $_, "class instance binds ($_)";
}
is by-class(D.new(v => 5)), 5, 'subclass instance binds';
is by-role(D.new), 'D', 'role doer binds';
throws-like { by-class(C) }, X::Parameter::InvalidConcreteness,
    'the type object is refused after instances were admitted';
throws-like { by-role(C) }, X::Parameter::InvalidConcreteness,
    'the type object is refused for a role too';
throws-like { by-class(E.new) }, X::TypeCheck::Binding::Parameter,
    'another class is refused';
is by-class(C.new(v => 9)), 9, 'an instance binds after the refusals';

# A multi whose candidates differ in the class.
multi kind(D:D $o, Int:D $n) { "D$n" }
multi kind(C:D $o, Int:D $n) { "C$n" }
multi kind(E:D $o, Int:D $n) { "E$n" }
multi kind(Any $o, Int:D $n) { "any$n" }
my @seen;
for ^3 -> $i {
    @seen.push: kind($_, $i) for D.new, C.new, E.new, C, 'x';
}
is @seen.join(' '),
    'D0 C0 E0 any0 any0 D1 C1 E1 any1 any1 D2 C2 E2 any2 any2',
    'every call takes the narrowest candidate';

# Definite and undefined candidates of one type.
multi du(C:D $o) { 'defined' }
multi du(C:U $o) { 'undefined' }
is (du($_) for C.new, C, D.new, D, C.new).join(' '),
    'defined undefined defined undefined defined', ':D beside :U';

# Beside a value-dependent parameter.
multi vd(C:D $o, UInt:D $n) { "u$n" }
multi vd(C:D $o, Int:D $n) { "i$n" }
is (vd(C.new, $_) for 1, -1, 2, -2).join(' '), 'u1 i-1 u2 i-2',
    'a subset beside the user type';

# Redispatch still sees the wider candidate and the original arguments.
multi re(D:D $o, $n) { 'D>' ~ callsame }
multi re(C:D $o, $n) { "C$n" }
is (re(D.new, $_) for ^3).join(' '), 'D>C0 D>C1 D>C2', 'callsame';

# No match at all.
multi nm(C:D $o) { 1 }
multi nm(D:D $o) { 2 }
is nm(C.new), 1, 'a match first';
throws-like { nm(C) }, X::Multi::NoMatch, 'no candidate takes the type object';
throws-like { nm(E.new) }, X::Multi::NoMatch, 'no candidate takes another class';
is nm(D.new), 2, 'a match after the failures';

# The parameter is readonly, `is copy` is not.
sub ro(C:D $x) { $x = 1 }
throws-like { ro(C.new) }, Exception, 'the parameter is readonly' for ^2;
sub cp(C:D $x is copy) { $x = C.new(v => 7); $x.v }
is cp(C.new(v => 1)), 7, 'an `is copy` parameter is assignable' for ^2;

# A subset and an enum are not nominal types of their own.
subset Big of C where { .v > 10 };
sub big(Big:D $x) { $x.v }
is big(C.new(v => 11)), 11, 'a definite subset accepts';
throws-like { big(C.new(v => 1)) }, X::TypeCheck::Binding::Parameter,
    'a definite subset runs its predicate';
is big(C.new(v => 12)), 12, 'and accepts again';
enum Color <Red Green>;
sub col(Color:D $c) { $c.key }
is (col($_) for Red, Green, Red).join(' '), 'Red Green Red', 'a definite enum';

# An Iterable user type is not itemized by the bind, another is.
class It does Iterable { method iterator { (1, 2, 3).iterator } }
sub els(It:D $x) { my $n = 0; $n++ for $x<>; $n }
is els(It.new), 3, 'an Iterable user type iterates' for ^2;

# A lexical class of the same name in the caller is not the callee's type.
{
    my class C { has $.v = 'inner' }
    dies-ok { by-class(C.new) }, "the caller's lexical C is not the callee's C";
}
{
    my class L { has $.n = 5 }
    sub uses-lexical(L:D $l) { $l.n }
    is uses-lexical(L.new), 5, 'a lexical class binds' for ^2;
}

# A mixin answers by its composition.
my $m = E.new but R;
is by-role($m), $m.^name, 'a runtime mixin of the role binds';

# The bound object is the caller's own.
sub ident(C:D $x) { $x }
my $c = C.new(v => 3);
ok ident($c) === $c, 'identity is kept' for ^2;
