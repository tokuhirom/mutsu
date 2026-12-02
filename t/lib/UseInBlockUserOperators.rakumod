unit module UseInBlockUserOperators;

# User operators that are no built-in ones, exported as multi families.
multi sub infix:<+/+>(Int $a, Str $b) is export { "op-int-str $a $b" }
multi sub infix:<+/+>(Str $a, Int $b) is export { "op-str-int $a $b" }
multi sub prefix:<¬>(Int $a) is export { "neg-int $a" }
multi sub prefix:<¬>(Str $a) is export { "neg-str $a" }
