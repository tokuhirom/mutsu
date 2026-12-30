use Test;
use MONKEY-SEE-NO-EVAL;

# A constant with a loose tail and a statement modifier has its value at compile time.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 18;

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

shows Q«my class K { my constant L = 2 or die if 0; method m { L } }; say K.m»,
    "2\n";
shows Q«my constant @B = 5,6 or die "x" unless 1; say @B»,
    "(5 6)\n";
shows Q«my constant c = 1 or die if 1; say c»,
    "1\n";
shows Q«my constant c = 0 or say "t" if 1; say c»,
    "t\n0\n";
shows Q«my constant c = 0 or say "t" if 0; say c»,
    "0\n";
shows Q«my constant c = 0 or say "t$_" for 1..2; say c»,
    "t1\nt2\n0\n";
shows Q«my constant c = 5 if 0; say c»,
    "5\n";
shows Q«my constant c = 5 and say "x" while $++ < 2; say c»,
    "x\nx\n5\n";
shows Q«my constant c = 7 and say "g$_" given 3; say c»,
    "g3\n7\n";
shows Q«BEGIN say "b"; my constant c = 7 and say "g" with 3; say c»,
    "b\ng\n7\n";
shows Q«sub f { my constant c = 7 and say "g" if 1; c }; say f»,
    "g\n7\n";
shows Q«if 1 { my constant c = 7 or die if 0; say c }»,
    "7\n";
shows Q«my constant c = 5 for 1..2; say c»,
    "5\n";
shows Q«my constant c = 5 and say c unless 0; say c»,
    "5\n5\n";
shows Q«my constant %h = (a => 1) or die if 0; say %h»,
    "a => 1\n";
shows Q«my constant \z = 3 or die if 0; say z»,
    "3\n";
shows Q«do { my constant q = 3 or die if 0; say q }»,
    "3\n";
shows Q«my $r = do { my constant q = 3 or die if 0 }; say $r.raku»,
    "Empty\n";
