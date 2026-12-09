use Test;

# ADR-11276 §9.222: `Mu.Stringy` is a row that asks the receiver's own `Str`
# (Rakudo: `method Stringy() { self.Str }`), so `$o.Mu::Stringy` of a class
# with a `Str` answers it and a user `Stringy` that defers ends there.
# Expectations are rakudo 2026.11's.

plan 6;

class A {
    method Str { 'A-str' }
    method raku { 'A-raku' }
}

is A.new.Mu::Stringy, 'A-str', "Mu::Stringy asks the receiver's own Str";
is A.Mu::Stringy, 'A-str', 'the same for the type object';
is A.new.Mu::perl, 'A-raku', "Mu::perl asks the receiver's own raku";

class B {
    method Str { 'B' }
    method Stringy { 's:' ~ callsame }
}
is B.new.Stringy, 's:B', "callsame from a user Stringy reaches Mu's";

class C { has $.x = 3 }
like C.new.Mu::Stringy, /^ 'C<' \d+ '>' $/, 'a class with no Str gets Mu.Str';
isa-ok C.new.Mu::Stringy, Str, 'Mu::Stringy is a Str';
