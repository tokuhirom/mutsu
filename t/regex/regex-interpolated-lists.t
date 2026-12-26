use Test;

# Lists, and the variables a regex declares, as parts of a pattern.

plan 44;

sub m($match) { $match ?? ~$match !! 'no' }

# --- `<{ code }>` with a list: each string is regex source
is m("a6" ~~ / a <{ '\d', 'q' }> /), 'a6', 'a list of strings';
is m("a6" ~~ / a <{ ['\d', 'q'] }> /), 'a6', 'an array';
is m("a67" ~~ / a <{ '\d', '\d\d' }> /), 'a67', 'the longest alternative';
is m("a6" ~~ / a <{ ('q', '\d').Seq }> /), 'a6', 'a Seq';
is m("a6" ~~ / a <{ slip 'q', '\d' }> /), 'a6', 'a Slip';
is m("a6" ~~ / a <{ 5..7 }> /), 'a6', 'a Range';
is m("a6" ~~ / a <{ gather take '\d' }> /), 'a6', 'a gather';
is m("a6" ~~ / a <{ (1, 6).map(* + 0) }> /), 'a6', 'a lazy map';
is m("a6" ~~ / a <{ 'q', /\d/ }> /), 'a6', 'a regex in the list';
is m("a6" ~~ / a <{ 'b|6', 'c' }> /), 'a6', 'an alternation in the list';
is m("a6" ~~ / a <{ () }> /), 'no', 'an empty list';
is m("a66" ~~ / a <{ '\d' xx 2 }>+ /), 'a66', 'with a quantifier';
{
    my regex g { \d }
    is m("a6" ~~ / a <{ &g, 'q' }> /), 'a6', 'a named regex in the list';
}
throws-like { "a6" ~~ / a <{ Int }> / }, X::Multi::NoMatch, 'a type object';
throws-like { "a6" ~~ / a <{ { q => 1 } }> / }, X::Syntax::Reserved, 'a hash';

# --- an array the regex declares
{ is m("a6" ~~ / a :my @x = 5, 6; @x /), 'a6', '@x' }
{ is m("a66" ~~ / a :my @x = 5, 6; @x+ /), 'a66', '@x+' }
{ is m("a5,6" ~~ / a :my @x = 5, 6; @x+ % ',' /), 'a5,6', '@x+ % ","' }
{ is m("a6" ~~ / a :my @x = 5, 6; (@x) /), 'a6', '(@x)' }
{ is m("a6" ~~ / a :my @x = 5, 6; [ @x | b ] /), 'a6', '@x in a group' }
{ is m("a7" ~~ / a :my @x = 5, 6; { @x.push(7) } @x /), 'a7', 'changed by the code' }
{ is m("a6" ~~ / a :my @x; @x /), 'no', 'an empty one' }
{ is m("a6" ~~ / a :my @x = '\d', 'q'; @x /), 'no', 'a string is a literal in @x' }
{ is m("a6" ~~ / a :my @x = '\d', 'q'; <@x> /), 'a6', '... and regex source in <@x>' }
{ is m("A6B" ~~ / :i a :my @x = 'b', '6b'; @x /), 'A6B', 'under :i' }
{ is m("a6b" ~~ / a :my @x = 5, 6; <?@x> . /), 'a6', '<?@x>' }
{ is m("a6b" ~~ / a :my @x = 5, 6; <!@x> . /), 'no', '<!@x>' }
{ is m("a6b" ~~ / a :my @x = 5, 6; <.@x> . /), 'a6b', '<.@x>' }
{ is ("a6" ~~ / a :my @x = 5, 6; <y=@x> /)<y>, '6', '<y=@x>' }
{ is ("a56" ~~ / a :my @x = 5, 6; <y=@x>+ /)<y>.join('|'), '5|6', '<y=@x>+' }
{ is ("a6" ~~ / a :my $x = 6; <y={ $x }> /)<y>, '6', '<y={ $x }>' }
{ is ("a6" ~~ / a :my $x = '\d'; <y=$x> /)<y>, '6', '<y=$x>' }
{
    my @s = '\d', 'q';
    is m("a6" ~~ / a <?@(@s)> . /), 'a6', '<?@( code )>';
    is m("a6" ~~ / a <!@(@s)> . /), 'no', '<!@( code )>';
    is m("a6" ~~ / a <.@s> /), 'a6', '<.@s> of an outer array';
}

# --- a string from data does not run its code
no MONKEY-SEE-NO-EVAL; # `use Test` turns it on
my $ran = 0;
my $code = '{ $ran++ }';
my @code = $code, 'q';
my &refused = -> &match, $name {
    throws-like &match, X::SecurityPolicy::Eval, $name;
}
refused { "a6" ~~ / a <@code> / }, '<@x>';
refused { "a6" ~~ / a <?@code> / }, '<?@x>';
refused { "a6" ~~ / a <y=@code> / }, '<y=@x>';
refused { "a6" ~~ / a <y=$code> / }, '<y=$x>';
refused { "a6" ~~ / a <$( $code )> / }, '<$( code )>';
refused { "a6" ~~ / a <@( @code )> / }, '<@( code )>';
refused { "a6" ~~ / a <{ @code }> / }, '<{ code }> with a list';
is $ran, 0, 'none of them ran';
is m("a6" ~~ / a <{ /\d { $ran++ }/ }> /) ~ $ran, 'a61', 'the code of a regex runs';
