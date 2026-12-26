use v6;
use Test;

# A `:my` declares its variable for the rest of the whole regex, wherever it is
# written, and the variable is one: what was assigned to it stays assigned when
# the match goes back over the assignment.

plan 34;

sub said(&code) {
    my @said;
    my $*OUT = class { method print(*@text) { @said.push: @text.join; True }; method flush { } }.new;
    code();
    @said.join.chomp
}

# Where the name is seen.
{ is ("a6" ~~ / a [ :my $x = 6; ] $x /), 'a6', 'after a group' }
{ is ("a6" ~~ / a ( :my $x = 6; ) $x /), 'a6', 'after a capture group' }
{ is ("a6" ~~ / a [[ :my $x = 6; ]] $x /), 'a6', 'after nested groups' }
{ is ("a6" ~~ / a [ :my $x = 6; ] <$x> /), 'a6', 'in an assertion after a group' }
{ is ("a66" ~~ / a <?before :my $x = 6; 6> $x /), 'a6', 'after a lookahead' }
{ is ("a66" ~~ / a <!before :my $x = 6; 7> $x /), 'a6', 'after a negated lookahead' }
{ is ("ab" ~~ / ( :my $x = 'b'; a ) $x /), 'ab', 'with a capture beside it' }
{ is ("a6 a7".subst(/ a [ :my $q = 7; ] $q /, 'z')), 'a6 z', 'in a substitution' }
{ is ("aXbX" ~~ m:g/ [ :my $q = 'X'; \w ] $q /).join('|'), 'aX|bX', 'in every match of :g' }
{
    my regex t { a [ :my @x = 5, 6; ] @x };
    is ("a6" ~~ /<t>/), 'a6', 'an array';
}

{ is ("a66" ~~ / a [ :my $x = 66; ] b || . $x /), 'a66', 'in a later branch'; }

# What it holds.
{ is ("a6" ~~ / a [ :my $x = 6; b ]? $x /), 'a6', 'an abandoned group leaves its value' }
{ is ("a6" ~~ / a [ :my $x = 6; b || <?> ] $x /), 'a6', 'and an abandoned branch' }
{ nok ("a6" ~~ / a [ :my $x = 6; b | <?> ] $x /), 'a branch that was never tried does not' }
{
    my regex t { :my $n = 1; [ { $n = 5 } b || c ] { say $n } };
    is said({ "c" ~~ /<t>/ }), '5', 'an assignment outlives the branch that made it';
}
{
    my regex t { :my $n = 0; [ a { $n++ } ]* ab { say $n } };
    is said({ "aaab" ~~ /<t>/ }), '3', 'and the iteration that is given back';
}
{
    my regex t { :my $x = 1; [ <!before { $x = 3 } b> || b ] { say $x } };
    is said({ "ab" ~~ /a <t>/ }), '3', 'and a lookahead that fails';
}
{
    my regex t { :my $x = 1; <!before { $x = 3 } c> b { say $x } };
    is said({ "ab" ~~ /a <t>/ }), '3', 'and a negated one that holds';
}
{
    my regex t { :my $c = 0; [ \w { $c++ } && . { $c += 10 } ]+ { say $c } };
    is said({ "ab" ~~ /<t>/ }), '22', 'the sides of a conjunction share it';
}
{
    my regex t { :my $c = 0; [ \w { $c++ } ]+ %% ',' x { say $c } };
    is said({ "a,b,x" ~~ /<t>/ }), '3', 'the items of a separated quantifier too';
}
{
    my regex t { a :my $x = 6; [:i { say $x; $x = 7 } B ] c { say $x } };
    is said({ "abc" ~~ /<t>/ }), "6\n7", 'and a group with an adverb';
}
{
    my regex u { :my $x = 3; { $x = 4 } a { say "u $x" } };
    my regex t { :my $x = 1; [ <u> x || <u> ] { say $x } };
    is said({ "ab" ~~ /<t>/ }), "u 4\nu 4\n1", 'a called rule has a variable of its own';
}
{
    my regex t { :my $x; { say $x.raku } a };
    is said({ "a" ~~ /<t>/ }), 'Any', 'one without a value is Any';
}
{
    my regex t { :my Int $x; { say $x.raku } a };
    is said({ "a" ~~ /<t>/ }), 'Int', 'or its type';
}
{
    grammar G {
        token TOP { :my $n = 0; [ <a> { $n++ } | <b> ]+ { make $n } }
        token a { a }
        token b { b }
    }
    is G.parse("aabab").made, 3, 'an action value reads it';
}

# A list or a value read through a contextualizer.
{
    my $a = ['\d', '\d\d'];
    is ("a66" ~~ / a <@$a> /), 'a66', '<@$a>';
    is ("a6" ~~ / a <?@$a> /), 'a', '<?@$a>';
    is ("a6" ~~ / a <y=@$a> /)<y>, '6', '<y=@$a>';
    my $s = '\d';
    is ("a6" ~~ / a <$$s> /), 'a6', '<$$s>';
}
{
    my $r = do { / [ :my $x = 5; ] $x / };
    my $x = 6;
    is ("a56" ~~ / a <$r> $x /), 'a56', 'an interpolated regex keeps its declarations';
}
{
    my @x = /$<q>=(5)/, 7;
    is ("a56" ~~ / a <y=@x> /)<y><q>, '5', 'an alias keeps the captures of the element that matched';
}
{
    my @x = 'A';
    is ("a5" ~~ m:i/ <@x> 5 /), 'a5', ':i holds in the strings of an array';
}

# `$OUR::x` is the package's variable.
module M {
    our $pk = "q";
    our sub finds($text) { so $text ~~ / $OUR::pk / }
}
ok M::finds("q"), '$OUR::x matches its value';
nok M::finds("r"), 'and no other text';
