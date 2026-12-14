use Test;

plan 20;

# Candidates typed with core types: the narrowest-first scan compares their
# declared types on every call, so the second round reuses remembered answers.
multi sub kind(Str $)        { "Str" }
multi sub kind(Positional $) { "Positional" }
multi sub kind(Bool $)       { "Bool" }
multi sub kind(Rat $)        { "Rat" }
multi sub kind(Int $)        { "Int" }
multi sub kind(Numeric $)    { "Numeric" }
multi sub kind(Any $)        { "Any" }

for ^2 {
    is kind("a"), "Str", "a Str";
    is kind([1]), "Positional", "an Array";
    is kind(True), "Bool", "a Bool";
    is kind(1.5), "Rat", "a Rat";
    is kind(3), "Int", "an Int";
    is kind(1e0), "Numeric", "a Num";
    is kind((a => 1)), "Any", "a Pair";
}

# A class declared later that does a core role takes part in the same ranking.
class Box does Positional { }
is kind(Box.new), "Positional", "a user class doing Positional";

multi sub pick-num(Real $)    { "Real" }
multi sub pick-num(Numeric $) { "Numeric" }
multi sub pick-num(Cool $)    { "Cool" }
is pick-num(1/3), "Real", "Rat is Real before Numeric";
is pick-num(1i), "Numeric", "Complex is Numeric, not Real";
is pick-num(1i), "Numeric", "again";
is pick-num("x"), "Cool", "a Str is only Cool";
is pick-num(2), "Real", "an Int is Real";
