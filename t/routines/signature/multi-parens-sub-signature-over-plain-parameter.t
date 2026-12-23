use Test;

# `($a, $b)` is one positional parameter that takes its argument apart, so a
# candidate with one ranks over a candidate that takes the same argument whole
# (#23279).

plan 10;

{
    multi f(($a, $b)) { "sub" }
    multi f($x) { "whole" }
    is f([1, 2]), "sub", 'over a plain $ parameter';
}
{
    multi f($x) { "whole" }
    multi f(($a, $b)) { "sub" }
    is f([1, 2]), "sub", 'whichever is declared first';
}
{
    multi f(Any $x) { "whole" }
    multi f(($a, $b)) { "sub" }
    is f([1, 2]), "sub", 'over an Any parameter';
}
{
    multi f(($a, $b)) { "sub" }
    multi f(@x) { "whole" }
    is f([1, 2]), "whole", 'an @ parameter is a narrower type';
}
{
    multi f(@ ($a, $b)) { "sub" }
    multi f(@x) { "whole" }
    is f([1, 2]), "sub", '@ ($a, $b) over an @ parameter';
}
{
    multi f(($a, $b), $c) { "sub" }
    multi f($x, $c) { "whole" }
    is f([1, 2], 3), "sub", 'beside another parameter';
}
{
    multi f((Int $a, $b)) { "Int" }
    multi f((Str $a, $b)) { "Str" }
    is f(["a", 2]), "Str", 'the inner types select the candidate';
}
{
    multi f(($a, $b)) { "any" }
    multi f((Int $a, $b)) { "Int" }
    is f([1, 2]), "any", 'two sub-signatures that both match run the first declared';
}
{
    multi f(($a)) { "sub" }
    multi f(Int $x) { "Int" }
    is f(3), "Int", 'a nominal type is narrower than a sub-signature';
}
{
    my class C {
        multi method f($x) { "whole" }
        multi method f(($a, $b)) { "sub" }
    }
    is C.f([1, 2]), "sub", 'in a multi method';
}
