use Test;
use MONKEY-SEE-NO-EVAL;

# a routine of a module reads the variables of the file, not those of the block that calls it (#25924)
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 30;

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

shows Q«my $z = 3; module M1 { our sub g { $z } }; { my $z = 600; say M1::g }»,
    "3\n";
shows Q«my $z = 3; module M2 { our sub g { $z++; $z } }; { my $z = 600; say M2::g, $z }; say $z»,
    "4600\n4\n";
shows Q«my $z = 3; module M3 { our sub g { sub inn { $z }; inn } }; { my $z = 600; say M3::g }»,
    "3\n";
shows Q«my $z = 3; module M4 { our sub g($p = $z) { $p } }; { my $z = 600; say M4::g }»,
    "3\n";
shows Q«my $z = 3; module M5 { our sub g { (-> { $z })() } }; { my $z = 600; say M5::g }»,
    "3\n";
shows Q«my $z = 3; module M6 { our sub g($a where { $a != $z }) { "ok" } }; { my $z = 600; say (try M6::g(600)) // "no", (try M6::g(3)) // "no" }»,
    "okno\n";
shows Q«my $z = 3; module M7 { our sub g { EVAL q[$z] } }; { my $z = 600; say M7::g }»,
    "3\n";
shows Q«my $z = 3; module M8 { our sub g { $z } }; sub c8 { my $z = 602; M8::g }; say c8»,
    "3\n";
shows Q«my $z = 3; module M9 { our sub g { $z } }; for 1 -> $k { my $z = 601; say M9::g }; if 5 -> $z { say M9::g, $z }»,
    "3\n35\n";
shows Q«my $z = 3; module N1 { our sub g { $z } }; { my $f = &N1::g; my $z = 8; say $f(), " ", [1].map({ N1::g() }) }»,
    "3 (3)\n";
shows Q«my @z = 1,2; my %z = a => 1; my &z = { "outer" }; module N2 { our sub g { @z.elems ~ %z.elems ~ z() } }; { my @z = 1..9; my %z; my &z = { "inner" }; say N2::g }»,
    "21outer\n";
shows Q«my $z = 3; module N3 { our sub b { my $n = 9; $z := $n }; our sub g { $z } }; N3::b; say $z; { my $z = 600; say N3::g }»,
    "9\n9\n";
shows Q«my $z = 3; module N4 { our sub g { $z } }; $z := 7; { my $z = 600; say N4::g }»,
    "7\n";
shows Q«my $z = 3; module N5 { our proto mm(|) {*}; multi mm(Int $x) { $x + $z }; multi mm(Str $x) { $x ~ $z } }; { my $z = 600; say N5::mm(1), N5::mm("a") }»,
    "4a3\n";
shows Q«my $z = 3; module N6 { my sub priv { $z }; our sub g { priv } }; { my $z = 600; say N6::g }»,
    "3\n";
shows Q«my $y = 1; my $z = 3; module N7 { my $y = 2; our sub g { $y++; $y }; module O { our $w = 4; our sub g { $y ~ $z ~ $w } } }; { my $y = 50; my $z = 51; my $w = 52; say N7::g, N7::O::g }»,
    "3334\n";
shows Q«for 1..2 { my $q = $_; module N8 { our sub g { $q } }; { my $q = 88; say N8::g } }»,
    "1\n2\n";
shows Q«{ my $r = 5; module N9 { our sub g { $r++; $r } }; { my $r = 77; say N9::g, $r } }; { my $r = 78; say N9::g }»,
    "677\n7\n";
shows Q«my $u; module O1 { our sub g { $u //= 5; $u } }; { my $u = 1; say O1::g, $u }; say $u»,
    "51\n5\n";
shows Q«my $z = 3; module O2 { our $v = 1; our sub g { $v++; $v ~ $z } }; { my $v = 9; my $z = 8; say O2::g, $v }; say $O2::v»,
    "239\n2\n";
shows Q«my Int $t = 4; module O3 { our sub g($x) { $t = $x } }; { my $t = "a"; say (try O3::g("x")) // "no", O3::g(6), $t }; say $t»,
    "no6a\n6\n";
shows Q«my $z = 3; module O4 { our sub g { $z = 4; await start { $z++; $z } } }; { my $z = 1; say O4::g }; say $z»,
    "5\n5\n";
shows Q«my $s = 5; module O5 { our &c = { $s++; $s }; our sub r { sub { $s } }; our sub g { gather { take $s } } }; { my $s = 40; say O5::c(), O5::r()(), O5::g() }»,
    "66(6)\n";
shows Q«my $z = 3; my $o = 4; my $l = 6; module O6 { our sub g { $z ~ $o ~ $l }; my $z = 50; our $o = 51; { my $l = 52 } }; { my $z = 600; my $o = 601; my $l = 602; say O6::g }»,
    "50516\n";
shows Q«my $l = 6; module O7 { our sub f($z, $q = $z) { $q }; our sub g(:$z = 9, :$r = $z) { $r }; our sub h([$x, $y = $l]) { $y } }; { my $l = 602; say O7::f(1), O7::g, O7::h([1]) }»,
    "196\n";
shows Q«my $z = 3; class O8 { our sub g($p = $z) { $p }; our sub w($a where { $a != $z }) { "ok" } }; { my $z = 600; say O8::g, O8::w(600) }»,
    "3ok\n";
shows Q«sub r2 { EVAL 'my $z = 3; module Q2 { our sub g { sub dd { $z }; $z ~ dd } }; { my $z = 600; say Q2::g }' }; r2»,
    "33\n";
shows Q«my @x = 1, 2; my %x = a => 1; my $x = 3; module Q3 { our sub a { ::('@x').raku }; our sub h { ::('%x').raku }; our sub s { ::('$x').raku } }; (1, 2).map({ my @x = 9; my %x = b => 9; my $x = 9; say Q3::a, Q3::h, Q3::s }).eager; say EVAL 'my @x = 9; Q3::a'»,
    "[1, 2]\{:a(1)}3\n[1, 2]\{:a(1)}3\n[1, 2]\n";
shows Q«my &x = { 1 }; EVAL q<<module Q4 { our sub f { my sub h { x() }; h() } }>>; say Q4::f; &x = { 5 }; say Q4::f»,
    "1\n5\n";
shows Q«sub s8 { my $z = 19; class Q5 { sub h10 { say $z; $z = 8 }; h10() } }; s8; s8»,
    "19\n19\n";
