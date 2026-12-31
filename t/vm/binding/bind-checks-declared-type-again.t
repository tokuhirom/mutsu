use Test;
use MONKEY-SEE-NO-EVAL;

# A second bind of a scalar is checked against its declared type
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 12;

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

shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; my $b = "a"; $x := $b; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; my $b = "a"; t; { $x := $b }; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; my $b = "a"; sub u { $x := $b }; u; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; my $b = "a"; { $x := $z }; { $x := $b }; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; my $b = "a"; $x := $z; { $x := $b }; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; my $b = "a"; $x := $z; $x := $b; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; my $b = "a"; $x := $z; my &c = { $x := $b }; c(); say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int(Str) $x = 5; my $z = "7"; my $b = 4.5; sub t { $x := $z }; t; $x := $b; say $x»,
    "ERR Type check failed in binding; expected Int(Str) but got Rat (4.5)";
shows Q«my Int(Str) $x = 5; my $z = "7"; my $b = 4.5; $x := $z; { $x := $b }; say $x»,
    "ERR Type check failed in binding; expected Int(Str) but got Rat (4.5)";
shows Q«sub o { my Int $x = 1; my $z = 2; sub t { $x := $z }; t; my $b = "a"; $x := $b; $x }; say o»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; for 1..2 { $x := $z; $z = "a" }; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my $z = 2; $x := $z; my $b = "a"; { $x := $b }; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
