use Test;

# What a `:my` clause of a regex declares is in scope in the code of the regex
# after it, whatever it declares, and in the scope the regex is written in.

plan 26;

{
    my @got;
    "ab" ~~ / :my &x = {5}; a { @got.push(x()); @got.push(x) } /;
    is-deeply @got, [5, 5], 'a code variable at the start of a regex';
    is x(), 5, '... and after the match';
}
{
    my @got;
    "ab" ~~ / a :my &x = &abs; b { @got.push(x(-3)) } <?{ x(-1) == 1 }> /;
    is-deeply @got, [3], 'a code variable in the middle of a regex';
    ok $/, '... which an assertion calls too';
}
{
    my @got;
    "ab" ~~ / a :my sub f {5}; b { @got.push(f()); @got.push(f); @got.push(&f()) } /;
    is-deeply @got, [5, 5, 5], 'a routine';
    is f(), 5, '... and after the match';
}
{
    my $got;
    "ab" ~~ / :my sub f($a, :$k = 2) { $a * $k }; a { $got = f 3, k => 4 } /;
    is $got, 12, 'a routine with a signature';
    "ab" ~~ / :my sub g { $^n + 1 }; a { $got = g(3) } /;
    is $got, 4, 'a routine with a placeholder';
    "ab" ~~ / :my $c = sub { $^n + 2 }; a { $got = $c(3) } /;
    is $got, 5, 'a closure with a placeholder in an initializer';
    "ab" ~~ / :my sub fact($n) { $n ?? $n * fact($n - 1) !! 1 }; a { $got = fact(4) } /;
    is $got, 24, 'a recursive routine';
    "ab" ~~ / :my sub p { 5 }; :my sub q { p() + 1 }; a { $got = q() } /;
    is $got, 6, 'a routine that calls the one before it';
}
{
    my @got;
    "ab" ~~ / :my multi f(Int) {5}; :my multi f(Str) {6}; a { @got = f(1), f("a") } /;
    is-deeply @got, [5, 6], 'the candidates of a multi';
    "ab" ~~ / a :my proto h(|) {*}; :my multi h(Int) {7}; b { @got = h(1), } /;
    is-deeply @got, [7], 'a multi with a proto';
}
{
    my $got;
    "ab" ~~ / a :my \y = 5; b { $got = y + 1 } /;
    is $got, 6, 'a sigilless variable';
    "ab" ~~ / a :my constant Y = 7; b { $got = Y } /;
    is $got, 7, 'a constant';
    "ab" ~~ / a :my (&x, $z) = {5}, 6; b { $got = x() + $z } /;
    is $got, 11, 'a list with a code variable';
}
{
    my $got;
    grammar G {
        token TOP { :my sub f {5}; :my &x = {6}; a { $got = f() ~ x() } }
        token num { :my &x = {7}; a { make x() } }
    }
    G.parse("a");
    is $got, "56", 'declarations of a token';
    is G.parse("a", :rule<num>).made, 7, '... which `make` uses';
}
{
    my $n = 1;
    "ab" ~~ / a :my $y = $n++; b /;
    is $n, 2, 'an initializer changes a variable around the regex';
    "ab" ~~ / :my sub f { $n++ }; a { f(); f() } /;
    is $n, 4, 'so does a routine of the regex';
    "ab" ~~ / :my &x = { $n++ }; a { x(); x() } /;
    is $n, 6, 'and a closure in a code variable';
    "ab" ~~ / a :my $k = 3; :my sub g { $k++ }; b { g(); $n = $k } /;
    is $n, 4, 'a routine changes a variable of the regex';
    "ab" ~~ / a :my $p = 1; :my $q = $p++; b { $n = $p } /;
    is $n, 2, 'an initializer changes a variable of the regex';
}

throws-like '"ab" ~~ / :my sub f {5}; a { zork() } /', X::Undeclared::Symbols,
    'a routine nothing declares is still refused';
throws-like '"ab" ~~ / a { zork } /; "ab" ~~ / :my sub f {5}; a /', X::Undeclared::Symbols,
    '... also one called as a term';
throws-like '"ab" ~~ / a { $^n } /', X::Placeholder::Block,
    'a code block of a regex takes no placeholder';
