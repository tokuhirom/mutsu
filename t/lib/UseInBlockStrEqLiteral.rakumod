unit module UseInBlockStrEqLiteral;

# A user `eq` candidate whose right operand is a plain Str, for
# t/modules/import-export/use-in-block-str-eq-literal.t
class Tag is export {
    has $.s;
}
multi sub infix:<eq>(Tag $a, Str $b) is export { "tag-eq:{$a.s}:$b" }
multi sub infix:<ne>(Tag $a, Str $b) is export { "tag-ne:{$a.s}:$b" }
