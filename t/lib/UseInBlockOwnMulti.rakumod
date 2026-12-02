unit module UseInBlockOwnMulti;

# A multi family exported without a proto, and a user operator family.
multi sub uibo-g(Int $a) is export { "imported-int" }
multi sub infix:<+&+>(Int $a, Int $b) is export { "imported-op-int" }
