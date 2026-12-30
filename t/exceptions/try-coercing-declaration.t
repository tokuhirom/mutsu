use Test;
use MONKEY-SEE-NO-EVAL;

# A coercing declaration behind try converts what it is given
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

shows Q«try my Int() $e = "a"; my $c = { $e }; say $c().^name»,
    "Failure\n";
shows Q«try my Int() $e = "5"; my $c = { $e }; say $c().raku»,
    "5\n";
shows Q«try my Int(Str) $e = "7"; say $e.raku»,
    "7\n";
shows Q«try my Int(Str) $e = 5e0; say $e.raku; say $!.message»,
    "Int\nType check failed in assignment to \$e; expected Int(Str) but got Num (5e0)\n";
shows Q«my $r = try my Str() $e = 5; say $r.raku, $e.raku; $e = 6; say $e.raku»,
    "\"5\"\"5\"\n\"6\"\n";
shows Q«try my Array() $e = (1,2); say $e.raku»,
    "\$[1, 2]\n";
shows Q«for 1..2 { try my Str() $e = $_; say $e.raku }»,
    "\"1\"\n\"2\"\n";
shows Q«do my Str() $e = Int; say $e.raku»,
    "\"\"\n";
