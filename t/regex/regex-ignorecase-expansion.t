use Test;

# Under `:i` the subject keeps its own characters: only the comparison of a
# literal folds case (#24151).

plan 25;

ok  "ß" ~~ /:i ^ \w $/,   'a character that folds to two is still one \w';
ok  "ß" ~~ /:i ^ . $/,    '... and one .';
ok  "ß" ~~ /:i <-[a]>/,   '... and is outside a class that lacks it';
ok  "ﬀ" ~~ /:i <-[a]>/,   'the same for a ligature';
ok  "ß" ~~ /:i ^ ss $/,   'it equals its expansion';
ok  "SS" ~~ /:i ^ ß/,     '... in both directions';
ok  "ẞ" ~~ /:i ß/,        'capital sharp s';
ok  "ß" ~~ /:i s "s"/,     'two atoms in a row';
nok "ß" ~~ /:i s+/,       'half of it is no match';
is  "aßb".match(/:i a . b/).Str, "aßb", 'the match text is the text of the subject';
is  "ß".subst(/:i ss/, "x"), "x", 'subst replaces the whole character';
is  ("STRASSE straße" ~~ m:g:i/straße/).elems, 2, ':g finds both spellings';

nok "ı" ~~ /:i i/,        'dotless i is no i';
nok "ı" ~~ /:i I/,        '... nor I';
ok  "ı" ~~ /:i ı/,        '... only itself';
ok  "ſ" ~~ /:i s/,        'long s';
ok  "ς" ~~ /:i Σ/,        'final sigma';
ok  "Σ" ~~ /:i <[ς]>/,    'a class entry stands for its cases';

{
    my $v = "ss";
    ok "aß" ~~ /:i a$v/,  'an interpolated string';
}
{
    my $v = "fi";
    ok "ﬁ" ~~ /:i ^ "$v" $/, 'a string in double quotes';
    my $w = "ﬁ";
    ok "fi" ~~ /:i ^ "$w"/,  '... that expands';
}
{
    my $w = "ß";
    ok "ss" ~~ /:i ^ $w/, '... that expands';
}
# A character joined to a zero width joiner is one grapheme.
nok "a\x[200D]" ~~ /^ a/,     'a literal does not match part of a grapheme';
ok  "a\x[200D]" ~~ /^ . $/,   '. matches all of it';
ok  "a\x[200D]b" ~~ /b $/,    'the character after it';
