unit module CLOpVec;
class V is export { has $.x }
multi infix:<==>(V:D $a, V:D $b --> Bool) is export { $a.x == $b.x }
