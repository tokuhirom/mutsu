use Test;

plan 5;

{
    sub prefix:<!> (Int $x) is tighter(&infix:<**>) { 3 * $x }
    is !1**2, 9, 'a redeclared core prefix tighter than ** takes one term';
    is !1**2 + 1, 10, 'the rest of the expression still parses';
    is !2**2**1, 36, '** stays right-associative after the prefix';
}

{
    sub prefix:<foo> (Int $x) is tighter(&infix:<**>) { 2 * $x }
    is foo 3**2, 36, 'a new word prefix tighter than **';
}

{
    sub prefix:<bar> (Int $x) { 2 * $x }
    is bar 3**2, 18, 'a default prefix is looser than **';
}
