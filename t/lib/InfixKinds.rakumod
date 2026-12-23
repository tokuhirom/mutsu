unit module InfixKinds;

# Operators whose operand types this same file declares: the routines are
# registered before the types.
class Vec is export {
    has $.x;
}
subset Small is export of Int where * < 3;
role Tagged is export { }

multi sub infix:<+>(Vec:D $a, Vec:D $b) is export { Vec.new(x => $a.x + $b.x) }
multi sub infix:<->(Small $a, Small $b) is export { "small" }
multi sub infix:<*>(Tagged $a, Tagged $b) is export { "tagged" }
