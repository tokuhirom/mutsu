use Test;

# `<y=$x>`, `<y={ code }>`, `<y=$(code)>` and `<y=@(code)>` interpolate a value
# and file its match under a name.

plan 47;

my &shown = -> $m { $m ?? $m.gist.lines.map(*.trim).join(' ') !! 'no match' };

# The value may be anything with a text, and the code runs once.
{
    my $int = 5;
    my $bool = True;
    my $rat = 1.5;
    is shown("a5" ~~ / a <y=$int> /), '｢a5｣ y => ｢5｣', 'an Int variable';
    is shown("aTrue" ~~ / a <y=$bool> /), '｢aTrue｣ y => ｢True｣', 'a Bool variable';
    is shown("a1x5" ~~ / a <y=$rat> /), '｢a1x5｣ y => ｢1x5｣', 'the text is a pattern';
    is shown("a5" ~~ / a <y={ 5 }> /), '｢a5｣ y => ｢5｣', 'code that answers an Int';
    is shown("a1" ~~ / a <y={ 1..3 }> /), '｢a1｣ y => ｢1｣', 'code that answers a Range';
    is shown("a5a" ~~ / (a) 5 <y={ $0 }> /), '｢a5a｣ 0 => ｢a｣ y => ｢a｣', 'the code sees $0';

    my $undefined;
    dies-ok { "a5" ~~ / a <y=$undefined> / }, 'an undefined variable dies';

    my $runs = 0;
    "a5" ~~ / a <y={ $runs++; "5" }> /;
    is $runs, 1, 'the code runs once per attempt';
}

# A regex keeps its captures under the name, however it is reached.
{
    my $rx = rx/(5)/;
    is shown("a5" ~~ / a <y=$($rx)> /), '｢a5｣ y => ｢5｣ 0 => ｢5｣', '$( ) of a regex';
    is shown("a5" ~~ / a <y=@($rx)> /), '｢a5｣ y => ｢5｣ 0 => ｢5｣', '@( ) of a regex';
    is shown("a5" ~~ / a <y={ ($rx, 6) }> /), '｢a5｣ y => ｢5｣ 0 => ｢5｣', 'a list with a variable';
    is shown("a5" ~~ / :my $r = rx/(5)/; a <y=$r> /), '｢a5｣ y => ｢5｣ 0 => ｢5｣',
        'a variable of the pattern';
    is shown("a5" ~~ / { ; } :my $r = rx/(5)/; a $<y>=<$r> /), '｢a5｣ y => ｢5｣ 0 => ｢5｣',
        'a sigil alias of one';

    my regex named { (5) };
    my @named = &named, 6;
    is shown("a5" ~~ / a <y=@named> /), '｢a5｣ y => ｢5｣ 0 => ｢5｣', 'a named regex in an array';
    is shown("a5" ~~ / a <@named> /), '｢a5｣', 'without a name nothing is captured';

    my $five = 5;
    my @closed = rx/ ($five) /, 6;
    is shown("a5" ~~ / a <y=@closed> /), '｢a5｣ y => ｢5｣ 0 => ｢5｣', 'a regex that closes over a variable';

    my $made = rx/5 { make 7 }/;
    is ("a5" ~~ / a <y=$made> /)<y>.made, 7, 'made of the inner regex';
    my $narrow = rx/a <(5)> 6/;
    is shown("a56" ~~ / <y=$narrow> /), '｢a56｣ y => ｢5｣', 'its capture markers narrow it';
    my $alts = rx/ b | bc /;
    is shown("abcd" ~~ / a <y=$alts> d /), '｢abcd｣ y => ｢bc｣', 'it is backtracked into';
    my $recursive; $recursive = rx/ a <y=$recursive>? b /;
    is shown("aabb" ~~ $recursive), '｢aabb｣ y => ｢ab｣', 'a regex that matches itself';
}

# `:i` and `:m` hold for a string, and not inside a regex.
{
    my $str = "A";
    my $rx = rx/A/;
    my @both = rx/A/, "B";
    ok  "a" ~~ m:i/ <y=$str> /,        ':i and <y=$str>';
    ok  "a" ~~ m:i/ <y={ "A" }> /,     ':i and <y={ str }>';
    ok  "a" ~~ m:i/ <?y=$str> /,       ':i and <?y=$str>';
    ok  "a" ~~ m:i/ <?$str> /,         ':i and <?$str>';
    nok "a" ~~ m:i/ <!$str> . /,       ':i and <!$str>';
    ok  "a" ~~ m:i/ <?before $str> /,  ':i and a variable in <?before>';
    ok  "ay" ~~ m:i/ <?after $str> y /, ':i and a variable in <?after>';
    nok "a" ~~ m:i/ <{ $rx }> /,       ':i and <{ regex }>';
    nok "a" ~~ m:i/ $($rx) /,          ':i and $( regex )';
    nok "a" ~~ m:i/ @(@both) /,        ':i and a regex in @( )';
    ok  "b" ~~ m:i/ @(@both) /,        ':i and a string in @( )';
    nok "a" ~~ m:i/ <y=@both> /,       ':i and a regex in <y=@x>';
    ok  "b" ~~ m:i/ <y=@both> /,       ':i and a string in <y=@x>';
    my $marked = "á";
    ok  "a" ~~ m:m/ <y=$marked> /,     ':m and <y=$str>';
    ok  "a" ~~ m:m/ <{ $marked }> /,   ':m and <{ str }>';
    nok "a" ~~ m:m/ <{ rx/á/ }> /,     ':m and <{ regex }>';
}

# A `)` that closes arguments is no `)>` token.
{
    my regex f($x) { $x };
    is ("a5" ~~ / a (<f(5)>) /)[0], '5', 'a call with arguments closes a group';
    is ("a)5" ~~ / a (<f(")")>) 5 /)[0], ')', 'an argument may hold a parenthesis';
    is ("a5" ~~ / a (<y=@(5)>) /)[0]<y>, '5', 'so does a contextualizer';
    is ("a)5" ~~ / a (< ( ) >) 5 /)[0], ')', 'and a list of words';
    is ("a5b" ~~ / (a <(5)> b) /)[0], '5', 'the tokens <( and )> still work';
}

# In a grammar.
{
    my $five = "5";
    my @acted;
    my grammar G {
        token TOP { :my $r = rx/5/; a <y=$r> <b> }
        token b   { <z=$five> }
    }
    my class A { method TOP($/) { @acted.push(~$<y>, ~$<b><z>) } }
    is shown(G.parse("a55", :actions(A))), '｢a55｣ y => ｢5｣ b => ｢5｣ z => ｢5｣', 'the tree';
    is @acted.join(','), '5,5', 'what the action sees';
}

# Substitutions and `.comb`.
{
    my $s = 5;
    my $t = "a5b5";
    $t ~~ s:g/ <y=$s> /<$<y>>/;
    is $t, 'a<5>b<5>', 's:g///';
    is "a5b5".subst(/ <y=$s> /, { "[$<y>]" }, :g), 'a[5]b[5]', '.subst';
    is "a5b5".comb(/ \w <y=$s> /).join(','), 'a5,b5', '.comb';
}

is shown("a5a5" ~~ / [a <y=$(5)>]+ /), '｢a5a5｣ y => ｢5｣ y => ｢5｣', 'quantified';
