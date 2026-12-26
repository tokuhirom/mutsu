use Test;

# https://github.com/tokuhirom/mutsu/issues/24596
# `my regex g` is a lexical: a regex written in its scope keeps calling that
# very `g`, wherever and whenever it is matched.

plan 37;

{
    my $class;
    {
        my regex g { a }
        class K {
            method plain { "a" ~~ /<g>/ }
            method amp { "a" ~~ /<&g>/ }
            method alias { "a" ~~ /<x=&g>/ }
            method not { "a" ~~ /^ <!g>/ }
            method ahead { "ba" ~~ /b <?g>/ }
            method subst { "bab".subst(/<g>/, "x") }
            method subst-op { my $t = "bab"; $t ~~ s/<g>/x/; $t }
            method global { my $t = "aba"; ($t ~~ m:g/<g>/).elems }
            method rx { "a" ~~ rx/<g>/ }
            method comb { "abab".comb(/<g>/).join }
            method split { "bab".split(/<g>/).join("-") }
        }
        $class = K;
    }
    is $class.plain<g>, "a", "a method calls the my regex of the block around its class";
    is $class.amp, "a", "so does <&g>";
    is $class.alias<x>, "a", "so does <x=&g>";
    nok $class.not, "so does <!g>";
    is $class.ahead, "b", "so does <?g>";
    is $class.subst, "bxb", "so does .subst";
    is $class.subst-op, "bxb", "so does s///";
    is $class.global, 2, "so does m:g//";
    is $class.rx, "a", "so does rx//";
    is $class.comb, "aa", "so does .comb";
    is $class.split, "b-b", "so does .split";
}

{
    my ($rules, $grammar, $own);
    {
        my regex g { a }
        grammar R { regex h { <g>+ } }
        grammar G { token TOP { <g> <g> } }
        grammar O { token g { b }; token TOP { <g> } }
        $rules = R;
        $grammar = G;
        $own = O;
    }
    is $rules.parse("aa", :rule<h>)<g>.elems, 2, "a regex of a grammar calls the my regex around it";
    is $grammar.parse("aa")<g>.join, "aa", "so does a token of a grammar";
    is $own.parse("a")<g>, "a", "the my regex is nearer than the grammar's own token";
}

{
    my $first;
    { my regex g { a }; $first = /<g>/ }
    is "a" ~~ $first, "a", "a regex calls the my regex of a block that has ended";
    {
        my regex g { b }
        is "ab" ~~ $first, "a", "it does not call the my regex of another block";
        is "ab" ~~ /<g>/, "b", "and a regex of that block calls its own";
    }
    is $first.raku, "/<g>/", "it shows as it was written";
}

{
    sub closure { my regex g { a }; return { "a" ~~ /<g>/ } }
    is closure()(), "a", "a closure calls the my regex of the routine that returned";
    sub nested { my regex g { a }; my regex h { <g>+ }; return /<h>/ }
    is "aa" ~~ nested(), "aa", "a my regex calls another one of its scope";
    is ("aa" ~~ nested())<h><g>.elems, 2, "with its captures";
    sub recursive { my regex g { a <g>? }; return /<g>/ }
    is "aaa" ~~ recursive(), "aaa", "a recursive my regex calls itself";
    my @each = do for <a b> -> $x { my regex g { $x }; /<g>/ };
    is @each.map({ ~("ab" ~~ $_) }).join(","), "a,b", "each iteration's my regex keeps its variables";
    { my regex g { a+ }; is "aaab" ~~ /[ a | <g> ]/, "aaa", "the longest alternative still wins" }
    { my regex g($x) { $x+ }; is "bbb" ~~ /<g("b")>/, "bbb", "arguments are passed" }
}

{
    { my regex g { a }; is MY::<&g>.name, "g", "MY:: lists a my regex" }
    sub f { my token t { a }; MY::<&t>.name }
    is f(), "t", "a routine's MY:: too";
}

{
    my proto regex g {*}
    my multi regex g:sym<a> { a }
    nok "a" ~~ /<g>/, "a my multi regex joins no dispatcher";
    sub f { my multi token t { a } }
    is f().^name, "Regex", "its declaration is a Regex value";
}

# The body of a grammar with a `my token` can spell `<name>` without a call.
{
    my @seen;
    grammar C {
        my token c { a }
        token TOP { <c>+ % ',' { @seen.push: $<c>.elems, $/<c>.elems, "<c>" } }
        token quoted { '<c>' <c> }
        token assertion { :my %h = c => 1; <c> <?{ %h<c> }> }
    }
    C.parse("a,a");
    is @seen.join("|"), "2|2|<c>", "a code block reads the capture";
    is C.parse("<c>a", :rule<quoted>), "<c>a", "a quoted string is text";
    is C.parse("a", :rule<assertion>), "a", "a declaration and an assertion are code";
}

# A regex declaration as a statement matches nothing.
{
    $_ = "a";
    "x" ~~ /x/;
    regex { a };
    is $/, "x", "regex { a }; is no match against the topic";
    if 1 { token { a } }
    is $/, "x", "nor is a token in a block";
}

# A lexical token of a grammar takes part in the longest alternative.
grammar Longest { my token c { a+ }; token TOP { [ a | <c> ] } }
is Longest.subparse("aaab"), "aaa", "a grammar's my token in an alternation";

# A `&g` outlives its block as the regex it names.
my $kept;
{ my regex g { a }; $kept = sub { &g } }
is $kept().gist, 'regex g { a }', "&g shows its declaration after its block";

# A parameter of the rule is its own, whatever the scope around it declares.
{ my $x = 5; my regex g($x) { $x+ }; is "bbb" ~~ /<g("b")>/, "bbb", "a parameter hides an outer variable" }
