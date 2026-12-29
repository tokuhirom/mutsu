use Test;
use MONKEY-SEE-NO-EVAL;

# A lookahead assertion finds the rule of the grammar before the built-in one.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 8;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "(\"x b\", \" \", \"c\").Seq\n";
    my grammar T { token nbsp { <[ \c[NO-BREAK SPACE] ]> }; token space { [\s <!after <nbsp> > | \c[ZERO WIDTH SPACE] ]+ }; token word { [ <!space> . ]+ } }; say "x\c[NO-BREAK SPACE]b c".comb(/<T::word> | <T::space>/).raku
    CODE

shows Q:to/CODE/, "True\n｢a｣\n T::word => ｢a｣\n";
    my grammar T { token nbsp { <[ \c[NO-BREAK SPACE] ]> }; token space { [\s <!after <nbsp> > ]+ }; token word { [ <!space> . ]+ } }; say so "\c[NO-BREAK SPACE]" ~~ /<T::word>/; say " a" ~~ /<T::word>/
    CODE

shows Q:to/CODE/, "True\nFalse\n";
    my grammar T { token space { 'x' }; token w { <!space> . } }; say so " " ~~ /<T::w>/; say so "x" ~~ /<T::w>/
    CODE

shows Q:to/CODE/, "False\nTrue\n";
    my grammar T { token space { 'x' }; token w { <?space> . } }; say so " a" ~~ /<T::w>/; say so "xa" ~~ /<T::w>/
    CODE

shows Q:to/CODE/, "False\nTrue\n";
    my grammar T { token alpha { 'x' }; token w { <?alpha> . } }; say so "a" ~~ /<T::w>/; say so "xa" ~~ /<T::w>/
    CODE

shows Q:to/CODE/, "True\nFalse\n";
    my grammar T { token digit { 'x' }; token w { <!digit> . } }; say T.parse("1", :rule<w>).so; say T.parse("x", :rule<w>).so
    CODE

shows Q:to/CODE/, "True\n";
    my grammar T { token ident { 'x' }; token w { <!ident> . } }; say so "a" ~~ /<T::w>/
    CODE

shows Q:to/CODE/, "True\n";
    my grammar T { token space { 'x' }; token w { <!space> . } }; my grammar U { token z { <T::w> } }; say so U.parse(" ", :rule<z>)
    CODE
