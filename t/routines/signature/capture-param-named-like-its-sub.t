use Test;

# In the `where` of a capture parameter the parameter's name is the capture,
# also when the sub has that name. Rakudo agrees with every answer here.

plan 6;

{
    my sub c(|c where { c.elems == 2 }) { c.elems }
    is c(1, 2), 2, 'a capture named like its sub';
    dies-ok { c(1) }, '... whose where refuses';
}
{
    my sub c(|c ($a, $b) where { c.elems == 2 }) { $a }
    is c(8, 2), 8, 'a capture with a sub-signature';
}
{
    my sub c(\c where { c == 2 }) { 5 }
    is c(2), 5, 'a sigilless parameter';
}
{
    sub elems(|elems where { elems.hash<x> }) { elems.hash<x> }
    is elems(:x(3)), 3, 'a capture named like a built-in';
    is (try elems(1)), Nil, '... whose where refuses';
}
