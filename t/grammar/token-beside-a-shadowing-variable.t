use Test;

# A `my token` closes over the variables in scope where it is declared, not
# over a same-named one of another block of the routine.

plan 19;

{
    my $b = "x";
    my token t { a $b }
    { my $b = "y"; is $b, 'y', 'the inner variable'; }
    is $b, 'x', 'a block with its own $b leaves the outer one alone';
    ok "ax" ~~ /<t>/, '... and the token';
    $b = "z";
    ok "az" ~~ /<t>/, 'the token reads the current value';
}
{
    my $b = "x";
    my regex t { a $b }
    if 1 { my $b = "y" }
    is $b, 'x', 'the block of an if';
    for ^2 { my $b = "y" }
    is $b, 'x', 'the block of a for';
    { { my $b = "y" } }
    is $b, 'x', 'a nested block';
}
{
    my $b = "x";
    my token t { a $b }
    { my $b; }
    is $b, 'x', 'an inner variable without a value';
}
{
    my $b = "x";
    my token t { a { $b = "n" } }
    { my $b = "y" }
    is $b, 'x', 'a token with code';
    "a" ~~ /<t>/;
    is $b, 'n', '... which writes to the outer variable';
}
{
    sub f { my $b = "x"; my token t { a $b }; { my $b = "y" }; ($b, ~("ax" ~~ /<t>/)) }
    is f(), ('x', 'ax'), 'in a sub';
}
{
    my $b = "x";
    {
        my $b = "y";
        my token t { a $b }
        ok "ay" ~~ /<t>/, 'a token of the inner block reads the inner variable';
        $b = "w";
        ok "aw" ~~ /<t>/, '... with its current value';
    }
    is $b, 'x', '... and the outer one is untouched';
    my token u { a $b }
    ok "ax" ~~ /<u>/, 'a token behind that block reads the outer one';
}
{
    my $b-c = "x";
    my token t { a $b-c }
    { my $b-c = "y" }
    is $b-c, 'x', 'a kebab-case name';
}
{
    my &b = /x/;
    my token t { a <&b> }
    { my &b = /y/; }
    ok &b.defined, 'a code variable';
    ok "ax" ~~ /<t>/, '... and its token';
}
{
    my @r;
    for "p", "q" -> $b { my token t { a $b }; { my $b = "y" }; @r.push: $b, ?("a$b" ~~ /<t>/) }
    is @r, ["p", True, "q", True], 'a loop variable';
}
