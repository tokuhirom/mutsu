use Test;
use lib 't/lib-package-enum-type-param';
use PETP;

# A package-scoped enum used as a type argument is the enum itself when
# `.of` / `.keyof` read it back, though the parameterized type is named by
# the enum's declared name (#22170, Protocol::Postgres's
# `map-type(Hash[Str, ErrorField].keyof)`). Checked against rakudo.

plan 7;

module M {
    our enum E2 (:B(1));
    our sub keyof() { Hash[Int, E2].keyof }
    our sub of() { Array[E2].of }
}

ok M::keyof() === M::E2, 'Hash[V,E].keyof is the enum';
ok M::of() === M::E2, 'Array[E].of is the enum';
is M::of().HOW.^name, 'Perl6::Metamodel::EnumHOW', 'with the enum metaclass';
ok M::E2::B ~~ M::of(), 'its value matches it';
is Array[M::E2].^name, 'Array[E2]', 'the parameterized name keeps the declared name';

ok PETP::keyof-is-field(), 'in a module file too';
is PETP::key-kind(), 'field', 'a role body dispatches on the read-back enum';

