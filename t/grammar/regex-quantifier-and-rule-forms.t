use Test;

# Spellings of quantifiers, classes and conjunctions, and where `:p` goes on
# (#23669).

plan 29;

# --- a colon after ** gives nothing back
is ("xaaa" ~~ /xa**:2..4/).Str, 'xaaa', '**:2..4';
is ("xaaay" ~~ /xa **: 2..4 y/).Str, 'xaaay', '**: 2..4 with blanks';
is ("aaa" ~~ /a**:2/).Str, 'aa', '**:2';
nok "aaa" ~~ /^ a**:1..3 a/, 'it gives nothing back';
ok "aaa" ~~ /^ a**1..3 a/, '... as ** does';
is ("a,a,a" ~~ /a **: 2..3 % ','/).Str, 'a,a,a', 'with a separator';
is ("aaa" ~~ /a **:{2}/).Str, 'aa', 'with a block';
is ("aaa" ~~ /a**:?1..2/).Str, 'a', '**:? is frugal';
is ("aaa" ~~ /a**:!1..2/).Str, 'aa', '**:! is greedy';

# --- a rule in a class
is ("a  b" ~~ /a<+ws>b/).Str, 'a  b', '<+ws> matches as <ws>';
nok "ab" ~~ /a<+ws>b/, '... and not between letters';
is ("a  b" ~~ /a<+ws+[x]>b/).Str, 'a  b', '... with another part';
is ("axb" ~~ /a<+ws+[x]>b/).Str, 'axb', '... which may match instead';
is ("foo" ~~ /<+ident>/).Str, 'foo', '<+ident> is an identifier';
is ("abc" ~~ /a<+ww>b/).Str, 'ab', '<+ww> is a place in a word';
nok "ab" ~~ /a<+wb>b/, '<+wb> is not';
is ("  " ~~ /<+space>/).Str, ' ', '<+space> is one character';

# --- a leading && or &
is ("b" ~~ / && b /).Str, 'b', 'a leading &&';
is ("b" ~~ / & b /).Str, 'b', 'a leading &';
is ("b" ~~ / a || && b /).Str, 'b', '&& after ||';
is ("b" ~~ / a |& b /).Str, 'b', '& after |';
is ("b" ~~ / (&& b) /)[0].Str, 'b', '&& in a group';
throws-like q["b" ~~ / a |&& b /], X::Syntax::Regex::NullRegex, '&& after | is a null regex';

# --- :p and :c after a :g match
{
    my $s = 'abcabcabc';
    $s ~~ m:g/abc/;
    nok $s ~~ m:p/abc/, ':p goes on behind the last match of :g';
    ok $s ~~ m:p/abc/, '... and at the start after a failure';
    $s ~~ m:g/abc/;
    nok $s ~~ m:c/a/, ':c too';
    my @x = $s ~~ m:i:g:p/abc/;
    is +@x, 3, ':g:p finds all';
    nok $s ~~ m:i:p/abc/, '... and :p nothing more';
    is ($s ~~ m:i:p/abc/).to, 3, '... and then the first';
}
