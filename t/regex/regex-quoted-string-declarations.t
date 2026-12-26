use Test;

# A double-quoted string in a regex reads what the regex itself declares, with
# the value it has when the match reaches the string.

plan 20;

{ ok "a5" ~~ / a :my $x = 5; "$x" /, 'a scalar'; }
{ nok "a6" ~~ / a :my $x = 5; "$x" /, '... which has to match'; }
{ ok "a5" ~~ / :my $x = 5; a "$x" /, 'a scalar at the start of the regex'; }
{ ok "a5" ~~ / a :my $x = 5; "{$x}" /, 'a block'; }
{ ok "a5" ~~ / a :my \x = 5; "{x}" /, 'a sigilless variable'; }
{ ok "a5" ~~ / a :my constant X = 5; "{X}" /, 'a constant'; }
{ ok "a5" ~~ / a :my &f = {5}; "&f()" /, 'a code variable'; }
{ ok "a5" ~~ / a :my sub g {5}; "{g()}" /, 'a routine'; }
{ ok "a5" ~~ / a :my @x = 4, 5; "@x[1]" /, 'an element of an array'; }
{ ok "a5" ~~ / a :my %x = b => 5; "%x<b>" /, 'a value of a hash'; }
{ ok "a5" ~~ / a :my $x = "a5"; "$x.substr(1)" /, 'a method call'; }
{ ok "a5z" ~~ / a :my $x = 5; { $x = "5z" } "$x" /, 'a code block changes the variable'; }
{ is ~("a123" ~~ / a :my $x = 0; [ { $x++ } "$x" ]+ /), 'a123', '... at each iteration'; }
{ ok "aa5" ~~ / (.) {} :my $x = 5; "$0$x" /, 'together with a capture'; }

{
    my $y = 7;
    { ok "a75" ~~ / a :my $x = "$y"; "{$x}5" /, 'a string in the declaration is no part of the pattern'; }
    { ok "a75" ~~ / a "$y" :my $x = 5; "$x" /, 'together with a variable around the regex'; }
}
{
    grammar G { token TOP { :my $q; $<open>=<["']> { $q = ~$<open> } \w+ "$q" } }
    ok G.parse('"abc"'), 'a token';
    nok G.parse(q["abc']), '... which has to match';
}
{
    my $inner = rx/ a :my $x = 5; "$x" /;
    ok "ba5" ~~ / b <$inner> /, 'a regex in another';
    $_ = "a5";
    s/ a :my $x = 5; "$x" /{$x}z/;
    is $_, '5z', 'the pattern of a substitution';
}
