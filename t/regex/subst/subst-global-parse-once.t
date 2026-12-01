use Test;

# `s:g///` finds its matches one at a time; a static pattern is parsed once
# for the whole scan, and re-parsed when something the parse depends on
# changes between finds. A pattern naming a variable reads it at match time,
# as before. Expected values are rakudo's.

plan 8;

{
    my $s = "a1b22c333";
    $s ~~ s:g/ <[0..9]>+ /#/;
    is $s, 'a#b#c#', 'a static pattern replaces every match';
    is +$/, 3, '... and $/ holds every Match';
}

{
    my $s = "x1 y2 z3";
    $s ~~ s:g/ (\w) (\d) /$1$0/;
    is $s, '1x 2y 3z', 'captures of each match reach the replacement';
}

{
    my $s = "aaa";
    my $n = 0;
    $s ~~ s:g/ a { $n++ } /b/;
    is $s, 'bbb', 'a pattern with a code block';
    is $n, 3, '... runs it once per match';
}

{
    my $s = "a-b-c";
    my $sep = '-';
    $s ~~ s:g/ $sep /+/;
    is $s, 'a+b+c', 'a pattern naming a variable';
}

{
    grammar SubstParseOnceG { token d { \d } }
    my $s = "1a2b";
    $s ~~ s:g/ <SubstParseOnceG::d> /D/;
    is $s, 'DaDb', 'a call into a grammar token';
}

{
    my $s = 'ab' x 3;
    $s ~~ s:g:i/ B /c/;
    is $s, 'acacac', 'adverbs apply to every find';
}
