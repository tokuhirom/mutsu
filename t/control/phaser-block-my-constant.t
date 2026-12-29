use Test;
use MONKEY-SEE-NO-EVAL;

# A `my constant` or `my enum` of a phaser block is known in that block only.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 4;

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

shows Q:to/CODE/, "4\n3\n";
    constant ZZ = 3; INIT { my constant ZZ = 4; say ZZ }; say ZZ
    CODE

shows Q:to/CODE/, "4\n3\n";
    constant ZZ = 3; BEGIN { my constant ZZ = 4; say ZZ }; say ZZ
    CODE

shows Q:to/CODE/, "CC\nCC\n";
    CHECK { my enum Ty (CC => 5); say CC }; my enum Tz (CC => 6); say CC
    CODE

shows Q:to/CODE/, "CC\nFalse\n";
    INIT { my enum Ty (CC => 5); say CC }; my $r = (try EVAL 'CC'); say $r.defined
    CODE
