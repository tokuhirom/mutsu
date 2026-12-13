# A type object's `.raku` with only `multi` `perl` candidates

Rakudo's `Mu.perl` is a proto, so a class's `multi method perl(...)` joins
it. A type object's `Mu.raku` checks whether `perl` is still Mu's method and,
for such a class, answers the type name without calling the user `perl`; a
type object's `.perl` that no user candidate accepts (a
`multi method perl(::?CLASS:D:)`) reaches Mu's catch-all, which is
`self.raku`.

mutsu sent a type object's `.raku` to any user `perl`, so `Duo.raku` died with
`Cannot resolve caller perl(Duo:U: )` when the class only had a defined-only
multi. `isa-ok` renders its type argument, so every `isa-ok $x, Duo` failed.
Duo, Hash::MultiValue and JsonC hit this.
