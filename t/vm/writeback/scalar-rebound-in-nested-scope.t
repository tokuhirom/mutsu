use Test;
use MONKEY-SEE-NO-EVAL;

# A scalar bound to another container in a nested scope takes on its type and default
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 40;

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

shows Q«{ my $x is default(7) = 1; my $z is default(8) = 2; sub t { $x := $z }; t; $x = Nil; say $x; say $z }»,
    "8\n8\n";
shows Q«{ my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x = "a"; say $z }»,
    "a\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x = "a"; say $z»,
    "a\n";
shows Q«my $x = 1; my Int $z = 2; sub t { $x := $z }; t; $x = "a"; say $z»,
    "ERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my $x = 1; my Int $z = 2; my &c = { $x := $z }; c(); $x = "a"; say $z»,
    "ERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; my Str $z = "q"; my &c = { $x := $z }; c(); $x = "a"; say $z; $x = 3»,
    "ERR Type check failed in binding; expected Int but got Str (\"q\")";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; sub w { $x = "a" }; t; w; say $z»,
    "a\n";
shows Q«my $x = 1; my Int $z = 2; sub t { $x := $z }; sub w { $x = "a" }; t; w; say $z»,
    "ERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my $x is default(7) = 1; my $z = 2; sub t { $x := $z }; t; $x = Nil; say $x.raku, $z.raku»,
    "AnyAny\n";
shows Q«my $x = 1; my $z is default(8) = 2; sub t { $x := $z }; t; $x = Nil; say $x.raku, $z.raku»,
    "88\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x++; say $z; $x ~= "b"; say $z»,
    "3\n3b\n";
shows Q«my Int $x = 1; my @a = 1, 2; sub t { $x := @a[0] }; t; $x = "a"; say @a»,
    "[a 2]\n";
shows Q«my Int $x = 1; my Str @a = "p", "q"; sub t { $x := @a[0] }; t; $x = "a"; say @a; $x = 5»,
    "ERR Type check failed in binding; expected Int but got Str (\"p\")";
shows Q«my Int $x = 1; my %h = a => 1; sub t { $x := %h<a> }; t; $x = "a"; say %h»,
    "\{a => a}\n";
shows Q«my Int $x = 1; my %h; sub t { $x := %h<a> }; t; $x = "a"; say %h»,
    "ERR Type check failed in binding; expected Int but got Any (Any)";
shows Q«my Int $x = 1; my $z = 2; for 1 { $x := $z }; $x = "a"; say $z»,
    "a\n";
shows Q«my Int $x = 1; my $z = 2; if 1 { $x := $z }; $x = "a"; say $z»,
    "a\n";
shows Q«my Int $x = 1; my $z = 2; { $x := $z }(); $x = "a"; say $z»,
    "a\n";
shows Q«my Int $x = 1; sub t { my $z = 2; $x := $z }; t; $x = "a"; say $x»,
    "a\n";
shows Q«my Int $x = 1; sub t { my $z = 2; $x := $z }; t; $x = Nil; say $x.raku»,
    "Any\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; undefine $x; say $z.raku»,
    "Any\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x .= Str; say $z.raku»,
    "\"2\"\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; ($x, my $y) = "a", "b"; say $z.raku»,
    "\"a\"\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; sub r($a is rw) { $a = "a" }; r($x); say $z.raku»,
    "\"a\"\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; my $k := $x; $k = "a"; say $z.raku»,
    "\"a\"\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x := 5; say $x»,
    "5\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; my $w = 9; $x := $w; $x = "a"; say $w, $z»,
    "a2\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := "a" }; t; say $x»,
    "ERR Type check failed in binding; expected Int but got Str (\"a\")";
shows Q«my Int $x = 1; sub t { $x := 5 }; t; $x = 3»,
    "ERR Cannot assign to an immutable value";
shows Q«my class C { has Int $.n is rw = 1; has $.m is rw = 2 }; my $c = C.new; my Int $x = 1; sub t { $x := $c.m }; t; $x = "a"; say $c.m»,
    "a\n";
shows Q«our Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x = "a"; say $z»,
    "a\n";
shows Q«my Int $x = 1; my $z = 2; sub t { sub u { $x := $z }; u }; t; $x = "a"; say $z»,
    "a\n";
shows Q«sub o { my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x = "a"; $z }; say o; say o»,
    "a\na\n";
shows Q«my int $x = 1; my $z = 2; sub t { $x := $z }; t; say $x»,
    "ERR Cannot use bind operator with this left-hand side";
shows Q«my Int $x = 1; my Int $z = 2; sub t { $x := $z }; t; $x = "a"»,
    "ERR Type check failed in assignment to \$z; expected Int but got Str (\"a\")";
shows Q«my Int:D $x = 1; my $z = 2; sub t { $x := $z }; t; $x = Int; say $z.raku»,
    "Int\n";
shows Q«subset P of Int where * > 0; my P $x = 1; my $z = 2; sub t { $x := $z }; t; $x = -1; say $z»,
    "-1\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x = "a"; temp $x = "b"; say $z»,
    "b\n";
shows Q«my Int $x = 1; my $z = 2; sub t { $x := $z }; { t; $x = "a" }; say $z; $x = "c"; say $z»,
    "a\nc\n";
shows Q«my Int $x = 1; my $z = 2; my $p = start { $x := $z }; await $p; $x = "a"; say $z»,
    "a\n";
