use Test;
use MONKEY-SEE-NO-EVAL;

# A state variable and a rebound scalar of the same name
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 41;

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

shows Q«{ my $x = 1; my $y = 2; $x := $y }; state Int $x = 1; { $x = "s" }; say $x.raku»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; state Int $x = 1; my &c = { $x = "s" }; c(); say $x.raku»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; state Int $x = 1; await start { $x = "s" }; say $x.raku»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; state Int $x = 1; { $x = Nil }; say $x.raku»,
    "Int\n";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; state Int $x = 1; { temp $x = "s" }; say $x.raku»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; state Int $x = 1; { cas($x, 1, "s") }; say $x.raku»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; state Int $x = 1; { $x .= Str }; say $x.raku»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"1\")";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; sub f { state Int $x = 1; { $x = "s" }; say $x.raku }; f»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; sub f { state $x = 1; { $x = "s" }; say $x.raku }; f; f»,
    "\"s\"\n\"s\"\n";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; sub f { state Int $x; { $x++ }; say $x.raku }; f; f»,
    "1\n2\n";
shows Q«{ my $x = 1; my $y = 2; $x := $y }; sub f { state Int $x is default(4); { $x = Nil }; say $x.raku }; f; f»,
    "4\n4\n";
shows Q«state Int $x = 1; say $x.VAR.name; say $x.VAR.of»,
    "\$x\n(Int)\n";
shows Q«sub f { state $x = 1; say $x.VAR.name }; f; f»,
    "\$x\n\$x\n";
shows Q«state Int $x = 1; { my $x = 1; my $y = 2; $x := $y }; { $x = "s" }»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«my Int $x = 1; my Int $z = 6; $x := $z; say $x.VAR.of; $x = Nil; say $x.VAR.default.raku»,
    "(Int)\nInt\n";
shows Q«my Int $x = 1; my Int $z = 6; { $x := $z }; say $x.VAR.of; $x = Nil; say $x.VAR.default.raku»,
    "(Int)\nInt\n";
shows Q«my Int $x = 1; my Int $z = 6; sub f { $x := $z }; f; say $x.VAR.of; $x = Nil; say $x.VAR.default.raku; say $x.raku»,
    "(Int)\nInt\nInt\n";
shows Q«my Int $x = 1; my $z = 6; $x := $z; say $x.VAR.of; $x = Nil; say $x.raku; say $x.VAR.default.raku»,
    "(Mu)\nAny\nAny\n";
shows Q«my Int $x = 1; my Int $z is default(3) = 6; $x := $z; say $x.VAR.default.raku; $x = Nil; say $x.raku»,
    "3\n3\n";
shows Q«my Int $x is default(9) = 1; my Int $z = 6; $x := $z; say $x.VAR.default.raku; $x = Nil; say $x.raku»,
    "Int\nInt\n";
shows Q«my $x = 1; my Int $z = 6; $x := $z; say $x.VAR.of; say $x.VAR.default.raku; $x = "a"»,
    "(Int)\nInt\nERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my $x = 1; my Int $z = 6; sub f { $x := $z }; f; say $x.VAR.of; say $x.VAR.default.raku; $x = "a"»,
    "(Int)\nInt\nERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my UInt $z = 6; $x := $z; say $x.VAR.of; $x = -1»,
    "(UInt)\nERR Type check failed in assignment to \$z; expected UInt but got Int (-1)";
shows Q«my Int $x = 1; my Int @a = 1,2; $x := @a[0]; say $x.VAR.of; $x = "a"»,
    "(Int)\nERR Type check failed for an element of \@a; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my @a = 1,2; $x := @a[0]; say $x.VAR.of; $x = "a"; say @a»,
    "(Mu)\n[a 2]\n";
shows Q«my Int $x = 1; my Int $z = 6; $x := $z; { $x = "a" }»,
    "ERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my Int $z = 6; $x := $z; my &c = { $x = "a" }; c()»,
    "ERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my Int $z = 6; $x := $z; say $x.VAR.name; say $z.VAR.name»,
    "\$z\n\$z\n";
shows Q«class A { my Int $x = 1; method m { my Int $z = 3; $x := $z; $x = Nil; say $x.raku; say $x.VAR.of } }; A.m»,
    "Int\n(Int)\n";
shows Q«{ my $x = 1; my Str $y = "b"; $x := $y }; state Int $x = 1; my &c = { $x = "s" }; c(); say $x.raku»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my $x = 1; my Str $y = "b"; $x := $y }; state $x = 1; my &c = { $x = 7 }; c(); say $x.raku»,
    "7\n";
shows Q«for 1..2 { my $x = 1; my Str $y = "b"; $x := $y; { state Int $x = 1; { $x++ }; say $x; say $x.VAR.of } }»,
    "2\n(Int)\n2\n(Int)\n";
shows Q«sub f { { my $x = 5; $x++ }; state $x = 1; $x++; $x }; print f, f, f»,
    "234";
shows Q«sub h { { my @x = 5, 6 }; state @x; @x.push(1); @x.elems }; print h, h, h»,
    "123";
shows Q«{ my $x = 5; my $c = { $x } }; state $x = 1; say $x»,
    "1\n";
shows Q«sub k { { state $x = 1; print $x++ }; { state $x = 10; print $x++ } }; k; k»,
    "110110";
shows Q«sub g { { state $x = 1; print $x++ }; my $x = 9; print $x }; g; g»,
    "1919";
shows Q«sub t { { my %h = a => 1 }; state %h; %h{%h.elems} = 1; %h.elems }; print t, t»,
    "12";
shows Q«sub e { if 1 { my $n = 3 }; print (state $n = 0)++ }; e; e»,
    "";
shows Q«state Int $x = 1; cas($x, 1, "s")»,
    "ERR Type check failed in assignment to \$x; expected Int but got Str (\"s\")";
shows Q«{ my %h = a => 1 }; state %h{Any} = 1 => 2, 1.0 => 3; say %h.elems»,
    "2\n";
