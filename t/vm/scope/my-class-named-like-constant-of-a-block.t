use Test;
use MONKEY-SEE-NO-EVAL;

# A type declared where another block had a constant of its name.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 1;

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

shows Q:to/CODE/, "(Array[Int])\n(K)\n(Array[Int])\n(K)\n";
    sub f { { constant K = Array[Int]; say K }; { my class K { }; say K } }; f; f
    CODE
