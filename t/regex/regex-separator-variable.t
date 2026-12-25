use Test;

# The separator of `%` / `%%` may be a variable: a lexical read at match time
# (`% $sep`), or a dynamic variable whose value the interpolation pre-pass
# splices in (`% $*S`). Either is one atom, however long its value
# (#17891). Expectations were measured against rakudo 2026.09.

plan 21;

{
    my $sep = ",";
    is ~("a,b,c" ~~ /[\w+]+ % $sep/), 'a,b,c', 'a lexical separator';
    ok "a,b,c" ~~ /^ [\w+]+ % $sep $/, 'followed by the end anchor';
}
{
    my $*S = ";";
    is ~("a;b;c" ~~ /[\w]+ % $*S/), 'a;b;c', 'a dynamic separator';
    is ~("a;b;c" ~~ /\w+ % $*S /), 'a;b;c', 'with whitespace after it';
    is ~("a;b;" ~~ /\w+ %% $*S/), 'a;b;', 'with %%';
}
{
    my $*T = "--";
    is ~("a--b--c" ~~ /\w+ % $*T/), 'a--b--c', 'a multi-character dynamic separator';
}
{
    my $long = "::";
    is ~("x::y::z" ~~ /\w+ % $long/), 'x::y::z', 'a multi-character lexical separator';
}

# --- a quantified atom of one character (#23872)
{
    my $x = "x";
    is ~("axaxa" ~~ /a+ % $x/), 'axaxa', 'after a+';
    is ~("axaxa" ~~ /a* % $x/), 'axaxa', 'after a*';
    ok "axaxa" ~~ /^ a+ % $x $/, 'followed by the end anchor';
    is ~("axaxa" ~~ /a ** 2..3 % $x/), 'axaxa', 'after a counted quantifier';
}

# --- an array: any of its elements
{
    my @s = <x y>;
    is ~("axaya" ~~ /a+ % @s/), 'axaya', 'an array separator';
    is ~("axaya" ~~ /a+ %% @s/), 'axaya', 'with %%';
    is ~("axayay" ~~ /a+ %% @s/), 'axayay', 'with %% and a trailing separator';
    is ~("axaya" ~~ /a ** 2 % @s/), 'axa', 'after a counted quantifier';
    is ~("axaya" ~~ /a+ % @(<x y>)/), 'axaya', '@(...)';
    is ~("axaya" ~~ /a+ % [@s]/), 'axaya', 'in a group';
}

# --- an expression, a back-reference
{
    my @s = <x y>;
    is ~("axaya" ~~ /a+ % $(@s[0])/), 'axa', '$(...)';
    is ~("axaya" ~~ /a+ % $(@s[(1 - 1)])/), 'axa', '$(...) with parentheses inside';
    is ~("xaxaxa" ~~ /(x) a+ % $0/), 'xaxaxa', 'a numbered back-reference';
    is ~("xaxaxa" ~~ /$<sep>=x a+ % $<sep>/), 'xaxaxa', 'a named back-reference';
}
