use Test;
use MONKEY-SEE-NO-EVAL;

# A constant bound to an enum that a `do` block declares reads its members.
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

shows Q:to/CODE/, "AA\n";
    constant T = do { my enum Ty (AA => 3); Ty }; say T::AA
    CODE
