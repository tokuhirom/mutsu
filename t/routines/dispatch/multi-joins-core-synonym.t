use Test;

# A `multi` declared on a synonym of a core routine joins it (#24012).

plan 8;

{
    constant &magnitude = &abs;
    multi sub magnitude(Str $a) { "text $a" }
    is magnitude("a"), 'text a', 'the new candidate';
    is magnitude(-3), 3, 'the core candidates';
    is &magnitude("b"), 'text b', 'through the code object';
    is-deeply (-1, -2).map(&magnitude).List, (1, 2), 'as a callback';
    is <c d>.map(&magnitude).join(','), 'text c,text d', 'as a callback of the new candidate';
}
{
    constant &joined = &join;
    multi sub joined(Int $a) { "one $a" }
    is joined(3), 'one 3', 'ahead of a core candidate that takes anything';
    is joined('-', 1, 2), '1-2', 'which still takes the rest';
}
throws-like 'constant &other = &abs; sub other(Str $a) { 2 }', X::Redeclaration,
    'a plain sub does not join';
