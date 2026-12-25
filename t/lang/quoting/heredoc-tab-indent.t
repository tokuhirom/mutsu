use Test;

# An indented heredoc loses columns, as .indent(-N) does (#24201).

plan 12;

my @cases =
    ("\ta",         4, "    a"),
    ("\t\ta",       4, "\t    a"),
    ("    \ta",     4, "    a"),
    ("  \t a",      4, "     a"),
    ("  \ta\tb",    2, "      a\tb"),
    ("    a\n\n    b", 4, "a\n\nb"),
    ("\ta",         8, "a");
for @cases -> ($body, $indent, $expected) {
    is EVAL("q:to/E/;\n$body\n" ~ ' ' x $indent ~ "E\n"), "$expected\n",
        "{$body.raku} less $indent columns";
}
is EVAL("q:to/E/;\n\ta\n\tE\n"), "a\n", 'the terminator behind a tab';
is EVAL("qq:to/E/;\n\t\$(1)\n    E\n"), "    1\n", 'with an interpolation';

{
    my $said = '';
    my $*ERR = class { method print(*@a) { $said ~= @a.join; True }; method flush { } };
    is EVAL("q:to/E/;\n    a\n  b\n    E\n"), "a\nb\n", 'a line with less than that';
    like $said, /'Asked to remove 4 spaces, but the shortest indent is 2 spaces'/, '... is reported';
}

lives-ok { EVAL '"ab" ~~ /b { my $s = "<$¢>" }/' }, '"$¢" interpolates';
