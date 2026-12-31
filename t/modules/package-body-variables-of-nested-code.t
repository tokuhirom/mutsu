use Test;
use MONKEY-SEE-NO-EVAL;

# Routines of nested packages and blocks mean the variables around them (#25789).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 249;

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

shows Q«my @z = 1; { constant @z = 5, 6; module M0 { our sub f0 { @z.elems } } }; say M0::f0, @z»,
    "2[1]\n";
shows Q«my $z = 1; { constant $z = 5; module M1 { our sub f1 { $z } } }; say M1::f1, $z»,
    "51\n";
shows Q«my %z = :1a; { constant %z = :5b; module M2 { our sub f2 { %z.keys.sort } } }; say M2::f2, %z»,
    "(b)\{a => 1}\n";
shows Q«my $z = 1; { constant $z = 5; module M3 { our sub f3 { $z = 3 } } }; say (try M3::f3), $z»,
    "Nil1\n";
shows Q«my $z = 1; { constant $z = 5; module M4 { our sub f4 { my &c = { $z + 1 }; c() } } }; say M4::f4, $z»,
    "61\n";
shows Q«my $z = 1; { constant $z = 5; module M5 { our sub f5 { (1,2).map({ $z + $_ }).join } } }; say M5::f5, $z»,
    "671\n";
shows Q«my $z = 1; { constant $z = 5; our sub f6 { $z }; }; my &f6 = OUR::<&f6>; say f6(), $z»,
    "51\n";
shows Q«{ constant $z = 5; module M7 { our sub f7 { $z } } }; { constant $z = 6; module N7 { our sub f7 { $z } } }; say M7::f7, N7::f7»,
    "56\n";
shows Q«sub g { constant $c = 7; sub f { $c }; my $k = &f; $k }; my $c = 9; say g()(), $c»,
    "79\n";
shows Q«sub g { my $c = 1; { constant $c = 7; sub f { $c }; return &f } }; my $c = 9; say g()(), $c»,
    "79\n";
shows Q«my @z = 1; { my @z = 5, 6; module M10 { our sub f10 { @z.elems } } }; say M10::f10, @z»,
    "2[1]\n";
shows Q«my %z = :1a; { my %z = :5b; module M11 { our sub f11 { %z.keys.sort } } }; say M11::f11, %z»,
    "(b)\{a => 1}\n";
shows Q«my @z = 1; { constant @z = 5, 6; module M12 { our sub f12 { @z } } }; say M12::f12, @z»,
    "(5 6)[1]\n";
shows Q«my @z = 1; { constant @z = 5, 6; module M13 { our sub f13 { @z[1] } } }; say M13::f13, @z»,
    "6[1]\n";
shows Q«my @z = 1; { constant @z = 5, 6; module M14 { our sub f14 { my @y = @z; @y } } }; say M14::f14, @z»,
    "[5 6][1]\n";
shows Q«my @z = 1; { constant @z = 5, 6; module M15 { our sub f15 { +@z } } }; say M15::f15, @z»,
    "2[1]\n";
shows Q«{ constant $z = 5; our sub f16 { $z } }; { constant $z = 6; our sub g16 { $z } }; say OUR::<&f16>(), OUR::<&g16>()»,
    "56\n";
shows Q«class C17 { my $z = 4; method f { $z }; { my $z = 7; our sub h17 { 1 } } }; say C17.f()»,
    "4\n";
shows Q«class C18 { my $z = 4; method f { $z }; { my $z = 7; sub h { $z }; h } }; say C18.f()»,
    "4\n";
shows Q«class C19 { my $z = 4; method f { $z }; { my $z = 7; my $c = { $z }; $c() } }; say C19.f()»,
    "4\n";
shows Q«class C20 { my $z = 4; method f { $z }; { my $z = 7; method h { $z } } }; say C20.f(); say C20.h»,
    "4\n7\n";
shows Q«class C21 { my $z = 4; method f { $z }; { my $z = 7; $z++ } }; say C21.f()»,
    "4\n";
shows Q«role C22 { my $z = 4; method f { $z }; { my $z = 7; method h { $z } } }; say C22.f(); say C22.h»,
    "4\n7\n";
shows Q«class C23 { { my $z = 7; method h { $z++ } }; my $z = 4; method f { $z };  }; say C23.f(); say C23.h; say C23.h; say C23.f»,
    "4\n7\n8\n4\n";
shows Q«class C24 { my $z = 4; method f { $z++ }; { my $z = 7; method h { $z++ } }; method g { $z } }; my $z = 1; C24.f; C24.h; C24.h; say C24.g, C24.h, $z»,
    "591\n";
shows Q«class C25 { my @z = 4; method f { @z }; { my @z = 7; method h { @z } } }; say C25.f(); say C25.h»,
    "[4]\n[7]\n";
shows Q«class C26 { my $z = 4; method f { $z }; { my $z = 7; { my $z = 8; method i { $z } }; method h { $z } } }; say C26.f(); say C26.h; say C26.i»,
    "4\n7\n8\n";
shows Q«class C27 { my $z = 4; our sub f27 { $z }; { my $z = 7; our sub h27 { $z } }; { my $z = 9; our sub i27 { $z } } }; say C27::f27(); say C27::h27(); say C27::i27()»,
    "4\n7\n9\n";
shows Q«class C28 { my $z = 4; our sub f28 { $z++ }; { my $z = 7; our sub h28 { $z++ } } }; C28::f28(); C28::h28(); say C28::f28(); say C28::h28()»,
    "5\n8\n";
shows Q«class C29 { my $z = 4; method f { $z }; { my $z = 7; method h { $z++ } }; say $z }; say C29.f()»,
    "4\n4\n";
shows Q«class C30 { my $z = 4; method f { $z++ }; { my $z = 7; method h { $z } }; say $z }; say C30.f()»,
    "4\n4\n";
shows Q«class C31 { my $z = 4; method f { $z++ }; { my $z = 7; method h { $z++ } }; say $z }; say C31.f()»,
    "4\n4\n";
shows Q«class C32 { my $z = 4; method f { $z }; { my $z = 7; our sub h32 { $z }; }; say $z }; say C32.f()»,
    "4\n4\n";
shows Q«class C33 { my $z = 4; method f { $z }; { my $z = 7; my sub h { $z }; }; say $z }; say C33.f()»,
    "4\n4\n";
shows Q«class C34 { my $z = 4; { my $z = 7; my sub h { $z }; }; say $z }; say 1»,
    "4\n1\n";
shows Q«class C35 { my $z = 4; { my $z = 7; my sub h { $z }; 1 }; method f { $z } }; say C35.f»,
    "4\n";
shows Q«class C36 { my $z = 4; our sub f36 { $z }; { my $z = 7; method h { $z }; 1 };  }; say C36::f36»,
    "4\n";
shows Q«class C37 { my $z = 4; our sub f37 { $z }; { my $z = 7; my $k = { $z++ }; $k() };  }; say C37::f37»,
    "4\n";
shows Q«class C38 { my $z = 4; method f { $z }; { my $z = 7; method h { $z++ } } }; C38.h; say C38.f, C38.h»,
    "48\n";
shows Q«class C39 { my $z = 4; method f { 1 }; { my $z = 7; method h { $z++ } } }; C39.h; say C39.f, C39.h»,
    "18\n";
shows Q«class C40 { my $z = 4; method f { $z }; { my $z = 7; method h { $z } } }; C40.h; say C40.f, C40.h»,
    "47\n";
shows Q«class C41 { { my $z = 7; method h { $z++ } } }; C41.h; say C41.h»,
    "8\n";
shows Q«module C42 { my $z = 4; our sub f42 { $z }; { my $z = 7; our sub h42 { $z++ } } }; C42::h42; say C42::f42, C42::h42»,
    "48\n";
shows Q«class C43 { my $z = 4; method f { $z }; { my $z = 7; our sub h43 { $z++ } } }; C43::h43; say C43.f, C43::h43»,
    "48\n";
shows Q«class C44 { { my $z = 7; our sub h44 { $z++ } } }; C44::h44; say C44::h44»,
    "8\n";
shows Q«class C45 { my $z = 4; { my $z = 7; our sub h45 { $z } } }; say C45::h45»,
    "7\n";
shows Q«class C46 { my $z = 4; { my $z = 7; our sub h46 { $z } }; say $z }; say C46::h46»,
    "4\n7\n";
shows Q«class C47 { my $z = 4; method f { $z }; if 1 { my $z = 7; our sub h47 { $z++ } } }; C47::h47; say C47.f, C47::h47»,
    "48\n";
shows Q«role C48 { my $z = 4; method f { $z }; { my $z = 7; method h { $z++ } } }; C48.h; say C48.f, C48.h»,
    "48\n";
shows Q«module C49 { my $z = 4; { my $z = 7; sub h { $z++ }; h; say $z }; say $z }»,
    "8\n4\n";
shows Q«module C50 { my $z = 4; our sub f50 { $z }; { my $z = 7; sub h { $z++ }; h; say $z; say f50 }; say $z }; say C50::f50»,
    "8\n4\n4\n4\n";
shows Q«class C51 { my $z = 4; our sub f51 { $z }; { my $z = 7; sub h { $z++ }; h; say $z; }; say $z }; say C51::f51»,
    "8\n4\n4\n";
shows Q«class C52 { my $z = 4; { my $z = 7; sub h { $z++ }; h; say $z; }; say $z }»,
    "8\n4\n";
shows Q«class C53 { my @z = 4; { my @z = 7; sub h { @z.push: 3 }; h; say @z; }; say @z }»,
    "[7 3]\n[4]\n";
shows Q«class C54 { my $z = 4; if 1 { my $z = 7; my $c = 1; our sub h54 { $z } }; say $z }; say C54::h54»,
    "4\n7\n";
shows Q«module M55 { my $z = 4; module N55 { our sub f55 { $z } }; our sub g55 { N55::f55 } }; my $z = 9; say M55::g55, M55::N55::f55»,
    "44\n";
shows Q«module M56 { constant $z = 4; module N56 { our sub f56 { $z } }; our sub g56 { N56::f56 } }; my $z = 9; say M56::g56, M56::N56::f56»,
    "44\n";
shows Q«module M57 { our $z57 = 4; our sub f57 { my &c = { $z57 }; c } }; my $z57 = 9; $M57::z57 = 6; say M57::f57, $z57»,
    "69\n";
shows Q«module M59 { my $z = 4; module N59 { our sub f59 { $z++; $z } } }; my $z = 9; say M59::N59::f59, M59::N59::f59, $z»,
    "569\n";
shows Q«module M60 { my @z = 4, 5; module N60 { our sub f60 { @z.elems } } }; my @z = 9; say M60::N60::f60»,
    "2\n";
shows Q«module M61 { my @z = 4, 5; module N61 { our sub f61 { @z.push(1); @z } } }; my @z = 9; say M61::N61::f61, @z»,
    "[4 5 1][9]\n";
shows Q«module M62 { my %z = a => 5; module N62 { our sub f62 { %z<a>++; %z } } }; my %z = b => 9; say M62::N62::f62, %z»,
    "\{a => 6}\{b => 9}\n";
shows Q«module M63 { my $z = 4; module N63 { module O63 { our sub f63 { $z } } } }; my $z = 9; say M63::N63::O63::f63»,
    "4\n";
shows Q«module M64 { my $z = 4; module N64 { my $z = 5; module O64 { our sub f64 { $z } } } }; my $z = 9; say M64::N64::O64::f64»,
    "5\n";
shows Q«module M65 { my $z = 4; module N65 { our sub f65 { my &c = { $z }; c } } }; my $z = 9; say M65::N65::f65»,
    "4\n";
shows Q«module M66 { my $z = 4; module N66 { our sub f66 { (1..2).map({ $z + $_ }) } } }; my $z = 9; say M66::N66::f66»,
    "(5 6)\n";
shows Q«module M67 { my $z = 4; class N67 { method f { $z } } }; my $z = 9; say M67::N67.f»,
    "4\n";
shows Q«module M68 { my $z = 4; class N68 { method f { $z++; $z } } }; my $z = 9; say M68::N68.f, $z»,
    "59\n";
shows Q«class M69 { my $z = 4; module N69 { our sub f69 { $z } } }; my $z = 9; say M69::N69::f69»,
    "4\n";
shows Q«class M70 { my $z = 4; class N70 { method f { $z } } }; my $z = 9; say M70::N70.f»,
    "4\n";
shows Q«module M71 { my $z71 = 4; module N71 { our $z71 = 5; our sub f71 { $z71 } } }; my $z71 = 9; say M71::N71::f71»,
    "5\n";
shows Q«module M72 { our $z72 = 4; module N72 { our sub f72 { $z72 } } }; my $z72 = 9; say M72::N72::f72»,
    "4\n";
shows Q«module M73 { our $z73 = 4; module N73 { our sub f73 { $z73 = 7; $z73 } } }; my $z73 = 9; say M73::N73::f73, $M73::z73, $z73»,
    "779\n";
shows Q«module M74 { my $z = 4; module N74 { our sub f74 { $z = 7; $z } }; our sub g74 { $z } }; my $z = 9; say M74::N74::f74, M74::g74, $z»,
    "779\n";
shows Q«module M75 { my $z = 4; }; module M75::N { our sub f75 { $z } }; my $z = 9; say 1»,
    "ERR Variable '\$z' is not declared. Perhaps you forgot a 'sub' if this was";
shows Q«my $z = 9; module M76 { my $z = 4; }; module M76::N { our sub f76 { $z } }; say M76::N::f76»,
    "9\n";
shows Q«my $z = 9; module M77 { { my $z = 4; module N77 { our sub f77 { $z } } } }; say M77::N77::f77»,
    "4\n";
shows Q«module M78 { my $z = 4; module N78 { our sub f78 { EVAL q[$z] } } }; my $z = 9; say M78::N78::f78»,
    "4\n";
shows Q«module M79 { my &h = { 4 }; module N79 { our sub f79 { h() } } }; my &h = { 9 }; say M79::N79::f79»,
    "4\n";
shows Q«module M80 { my sub h { 4 }; module N80 { our sub f80 { h() } } }; my sub h { 9 }; say M80::N80::f80»,
    "4\n";
shows Q«module M81 { my $z = 4; module N81 { our sub f81 { "a$z" } } }; my $z = 9; say M81::N81::f81»,
    "a4\n";
shows Q«module M82 { my $z = 4; grammar N82 { token TOP { a { make $z } } } }; my $z = 9; say M82::N82.parse("a").made»,
    "4\n";
shows Q«module M83 { my $z = 4; role N83 { method f { $z } } }; my $z = 9; my class C83 does M83::N83 { }; say C83.new.f»,
    "4\n";
shows Q«module M84 { my $z = 4; module N84 { our $f84 = { $z } } }; my $z = 9; say $M84::N84::f84()»,
    "4\n";
shows Q«module M85 { my $z = 4; module N85 { our sub f85($x = $z) { $x } } }; my $z = 9; say M85::N85::f85»,
    "4\n";
shows Q«module M86 { constant z = 4; module N86 { our sub f86 { z } } }; constant z = 9; say M86::N86::f86»,
    "4\n";
shows Q«module M87 { my Int $z = 4; module N87 { our sub f87 { $z = "a" } } }; my $z = 9; try M87::N87::f87; say $!.^name, $z»,
    "X::TypeCheck::Assignment9\n";
shows Q«module M88 { our @z88 = 4, 5; our sub f88 { my &c = { @z88.elems }; c } }; my @z88 = 9; say M88::f88»,
    "2\n";
shows Q«module M89 { our $z89 = 4; our sub f89 { (1..2).map({ $z89 + $_ }).eager } }; my $z89 = 9; say M89::f89»,
    "(5 6)\n";
shows Q«module M90 { our $z90 = 4; our sub f90 { my &c = { $z90 = 8; $z90 }; c } }; my $z90 = 9; say M90::f90, $z90, $M90::z90»,
    "898\n";
shows Q«module M91 { our $z91 = 4; our sub f91 { my &c = sub { $z91 }; c() } }; my $z91 = 9; say M91::f91»,
    "4\n";
shows Q«module M92 { our $z92 = 4; our sub f92 { my sub c { $z92 }; c } }; my $z92 = 9; say M92::f92»,
    "4\n";
shows Q«module M93 { our $z93 = 4; our sub f93 { if 1 { return $z93 } } }; my $z93 = 9; say M93::f93»,
    "4\n";
shows Q«class M94 { our $z94 = 4; method f { my &c = { $z94 }; c } }; my $z94 = 9; $M94::z94 = 6; say M94.f, $z94»,
    "69\n";
shows Q«my $z = 1; { my $z = 5; module M95 { our sub f95 { $z } } }; say M95::f95, $z»,
    "51\n";
shows Q«my $z = 1; { constant $z = 5; our sub f96 { $z } }; say f96, $z»,
    "ERR Undeclared routine:";
shows Q«my $z = 1; { constant $z = 5; class M97 { method f { $z } } }; say M97.f, $z»,
    "51\n";
shows Q«module M98 { my $z = 4; module N98 { our sub f98($z) { my &c = { $z }; c } } }; my $z = 9; say M98::N98::f98(3)»,
    "3\n";
shows Q«module M99 { my $z = 4; module N99 { our sub f99 { my $z = 3; my &c = { $z }; c } } }; my $z = 9; say M99::N99::f99»,
    "3\n";
shows Q«module M100 { my $z = 4; module N100 { our sub f100 { for 1..2 -> $z { return $z } } } }; my $z = 9; say M100::N100::f100»,
    "1\n";
shows Q«module M101 { my $z = 4; module N101 { our sub f101 { my sub g { $z++ }; g; g; $z } } }; my $z = 9; say M101::N101::f101, $z»,
    "69\n";
shows Q«module M102 { my $z = 4; module N102 { { my $z = 6; our sub f102 { $z } } } }; my $z = 9; say M102::N102::f102»,
    "6\n";
shows Q«module M103 { module N103 { our sub f103 { $z } }; my $z = 4 }»,
    "ERR Variable '\$z' is not declared. Perhaps you forgot a 'sub' if this was";
shows Q«my $z = 9; module M104 { module N104 { our sub f104 { $z } }; my $z = 4 }; say M104::N104::f104»,
    "4\n";
shows Q«module M105 { my $z = 4; module N105 { say $z; sub f { $z }; say f } }; my $z = 9»,
    "4\n4\n";
shows Q«my $z = 9; module M106 { my $z = 4; module N106 { say $z; sub f { $z = 5; $z }; say f }; say $z }; say $z»,
    "4\n5\n5\n9\n";
shows Q«module M107 { my $z = 4; class N107 { our sub f107 { $z } } }; my $z = 9; say M107::N107::f107»,
    "4\n";
shows Q«module M108 { my $z = 4; class N108 { our sub f108 { $z++; $z } } }; my $z = 9; say M108::N108::f108, M108::N108::f108, $z»,
    "569\n";
shows Q«class M109 { my $z = 4; method g { $z }; class N109 { our sub f109 { $z++; $z } } }; my $z = 9; say M109::N109::f109, M109::N109::f109, $z, M109.g»,
    "5696\n";
shows Q«class M110 { my $z = 4; method g { $z }; module N110 { our sub f110 { $z++; $z } } }; my $z = 9; say M110::N110::f110, M110::N110::f110, $z, M110.g»,
    "5696\n";
shows Q«class M111 { my @z = 4; method g { @z }; module N111 { our sub f111 { @z.push(1) } } }; my @z = 9; say M111::N111::f111, M111::N111::f111, @z, M111.g»,
    "[4 1 1][4 1 1][9][4 1 1]\n";
shows Q«module M112 { my $z = 4; module N112 { class C112 { has $.a = $z; method m { $z } } } }; my $z = 9; my $o = M112::N112::C112.new; say $o.a, $o.m»,
    "44\n";
shows Q«module M113 { my $z = 4; module N113 { our sub f113 { start { $z } } } }; my $z = 9; say await M113::N113::f113»,
    "4\n";
shows Q«module M114 { my $z = 4; module N114 { our sub f114 { gather { take $z } } } }; my $z = 9; say M114::N114::f114»,
    "(4)\n";
shows Q«module M115 { my atomicint $z = 4; module N115 { our sub f115 { $z⚛++; $z } } }; my $z = 9; say M115::N115::f115, $z»,
    "59\n";
shows Q«module M116 { my $z = 4; module N116 { multi f(1) { $z }; multi f($x) { $x + f(1) }; our sub g116 { f(2) } } }; my $z = 9; say M116::N116::g116»,
    "6\n";
shows Q«sub r { my $z = 4; module M117 { my $y = 3; our sub f117 { $y } }; M117::f117 }; my $y = 9; say r»,
    "3\n";
shows Q«module M118 { my $z = 4; package N118 { our sub f118 { $z } } }; my $z = 9; say M118::N118::f118»,
    "4\n";
shows Q«module M119 { my $z = 4; module N119 { our sub f119 { $z ~~ s/4/6/; $z } } }; my $z = 9; say M119::N119::f119, $z»,
    "69\n";
shows Q«module M120 { my $z = 4; module N120 { our sub f120 { temp $z = 6; g() }; sub g { $z } } }; my $z = 9; say M120::N120::f120, $z»,
    "69\n";
shows Q«module M121 { my $z = 4; module N121 { our sub f121 { "4" ~~ /$z/ } } }; my $z = 9; say M121::N121::f121»,
    "｢4｣\n";
shows Q«module M122 { my $z = 4; module N122 { our sub f122 { undefine $z; $z.defined } } }; my $z = 9; say M122::N122::f122, $z»,
    "False9\n";
shows Q«module M123 { my ($z, $y) = 4, 5; module N123 { our sub f123 { ($z, $y) = ($y, $z); "$z $y" } } }; my $z = 9; my $y = 8; say M123::N123::f123, $z, $y»,
    "5 498\n";
shows Q«module M124 { my $z; module N124 { our sub f124 { $z //= 5; $z } } }; my $z = 9; say M124::N124::f124, $z»,
    "59\n";
shows Q«module M125 { my $z = 4; module N125 { our sub f125 { $z := 6; $z }; our sub g125 { $z } } }; my $z = 9; say M125::N125::f125, M125::N125::g125, $z»,
    "669\n";
shows Q«module M126 { my $z = 4; our sub f126 { my &c = { $z }; c } }; my $z = 9; say M126::f126»,
    "4\n";
shows Q«module M127 { my $z = 4; our sub f127 { (1..2).map({ $z + $_ }) } }; my $z = 9; say M127::f127»,
    "(5 6)\n";
shows Q«module M128 { my $z = 4; our sub f128 { EVAL q[$z] } }; my $z = 9; say M128::f128»,
    "4\n";
shows Q«module M130 { my $z = 4; our sub f130 { start { $z } } }; my $z = 9; say await M130::f130»,
    "4\n";
shows Q«module M131 { my $z = 4; our sub f131 { $z ~~ s/4/6/; $z } }; my $z = 9; say M131::f131, $z»,
    "69\n";
shows Q«module M132 { my $z = 4; our sub f132 { undefine $z; $z.defined } }; my $z = 9; say M132::f132, $z»,
    "False9\n";
shows Q«module M133 { my ($z, $y) = 4, 5; our sub f133 { ($z, $y) = ($y, $z); "$z $y" } }; my $z = 9; my $y = 8; say M133::f133, $z, $y»,
    "5 498\n";
shows Q«module M134 { my $z; our sub f134 { $z //= 5; $z } }; my $z = 9; say M134::f134, $z»,
    "59\n";
shows Q«module M136 { constant $z = 4; our sub f136 { $z } }; my $z = 9; say M136::f136»,
    "4\n";
shows Q«module M137 { my atomicint $z = 4; our sub f137 { $z⚛++; $z } }; my $z = 9; say M137::f137, $z»,
    "59\n";
shows Q«module M139 { my $z = [1, 2]; our sub f139 { $z.push: 3; $z } }; my $z = [9]; say M139::f139(); say $z»,
    "[1 2 3]\n[9]\n";
shows Q«module M140 { my $z = [1, 2]; our sub f140 { $z[0] = 7; $z } }; my $z = [9]; say M140::f140(); say $z»,
    "[7 2]\n[9]\n";
shows Q«module M141 { my $z = {a => 1}; our sub f141 { $z<b> = 7; $z } }; my $z = {q => 1}; say M141::f141(); say $z»,
    "\{a => 1, b => 7}\n\{q => 1}\n";
shows Q«module M142 { my $z = {a => 1}; our sub f142 { $z<a>:delete; $z } }; my $z = {a => 9}; say M142::f142(); say $z»,
    "\{}\n\{a => 9}\n";
shows Q«module M143 { my $z = [1, 2]; our sub f143 { $z.pop; $z } }; my $z = [9,8]; say M143::f143(); say $z»,
    "[1]\n[9 8]\n";
shows Q«class C144 { my $z = 4; our sub f144 { $z }; { my $z = 7; our sub h144 { $z } } }; say C144::f144(); say C144::h144()»,
    "4\n7\n";
shows Q«module M157 { my $z = 4; our sub f157 { $z .= succ; $z } }; my $z = 9; say M157::f157, $z»,
    "59\n";
shows Q«module M159 { my $z = "abc"; our sub f159 { $z ~~ tr/a/b/; $z } }; my $z = "a"; say M159::f159, $z»,
    "bbca\n";
shows Q«module M160 { my $z = "abc"; our sub f160 { $z.substr-rw(0, 1) = "X"; $z } }; my $z = "a"; say M160::f160, $z»,
    "Xbca\n";
shows Q«module M162 { my $z = 4; our sub f162 { my $q := $z; $q = 5; $z } }; my $z = 9; say M162::f162, $z»,
    "59\n";
shows Q«module M163 { my $z = 4; our sub f163 { for $z { $_ = 6 }; $z } }; my $z = 9; say M163::f163, $z»,
    "69\n";
shows Q«module M164 { my $z = 4; our sub f164 { for $z <-> $x { $x = 6 }; $z } }; my $z = 9; say M164::f164, $z»,
    "69\n";
shows Q«module M166 { my $z = 4; our sub f166 { ($z,) = 6, 7; $z } }; my $z = 9; say M166::f166, $z»,
    "69\n";
shows Q«module M170 { my $z = 4; our sub f170 { given $z { $_++ }; $z } }; my $z = 9; say M170::f170, $z»,
    "59\n";
shows Q«module M171 { my $z = 4; our sub f171 { with $z { $_++ }; $z } }; my $z = 9; say M171::f171, $z»,
    "59\n";
shows Q«module M173 { my $z = 4; our sub f173 { $z ||= 5; $z &&= 6; $z } }; my $z = 9; say M173::f173, $z»,
    "69\n";
shows Q«module M174 { my $z = 4; our sub f174 { cas $z, 4, 8; $z } }; my $z = 9; say M174::f174, $z»,
    "89\n";
shows Q«module M175 { my $z = 4; our sub f175 { cas $z, { $_ + 1 }; $z } }; my $z = 9; say M175::f175, $z»,
    "59\n";
shows Q«module M178 { my $z = 4; our sub f178 { gather { take $z } } }; my $z = 9; say M178::f178»,
    "(4)\n";
shows Q«class M188 { my $z = 4; class N188 { has $.a = $z } }; my $z = 9; say M188::N188.new.a»,
    "4\n";
shows Q«module M191 { my $z = 4; module N191 { our sub f191($x where { $x == $z }) { $x } } }; my $z = 9; say M191::N191::f191(4)»,
    "4\n";
shows Q«module M192 { my $z = 4; module N192 { our sub f192(:$x = $z + 1) { $x } } }; my $z = 9; say M192::N192::f192»,
    "5\n";
shows Q«module M202 { my $z = 4; module N202 { our sub f202($z is copy) { $z ~~ s/1/2/; $z } }; our sub g202 { $z } }; my $z = 9; say M202::N202::f202(1), M202::g202, $z»,
    "249\n";
shows Q«module M204 { my $z = [4]; our sub f204 { my &c = { $z.push: 3 }; c; $z } }; my $z = [9]; say M204::f204, $z»,
    "[4 3][9]\n";
shows Q«module M205 { my $z = [4]; our sub f205 { (1..2).map({ $z.push: $_ }).eager; $z } }; my $z = [9]; say M205::f205, $z»,
    "[4 1 2][9]\n";
shows Q«module M206 { my $z = [4]; our sub f206(&c) { $z.push: 3; c(); $z } }; my $z = [9]; say M206::f206({ $z.push: 8 }), $z»,
    "[4 3][9 8]\n";
shows Q«module M207 { my $z = [4]; our sub f207($n) { $z.push: $n; f207($n - 1) if $n; $z } }; my $z = [9]; say M207::f207(2), $z»,
    "[4 2 1 0][9]\n";
shows Q«module M208 { my $z = [4]; our sub f208 { $z.push: 1; g() }; sub g { $z.push: 2; $z } }; my $z = [9]; say M208::f208, $z»,
    "[4 1 2][9]\n";
shows Q«module M209 { my $z = [4]; our sub f209 is export { $z.push: 1; $z } }; import M209; my $z = [9]; say f209, $z; $z.push: 3; say f209, $z»,
    "[4 1][9]\n[4 1 1][9 3]\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x; $x := $y }; $x }; say f, f, $x, $y»,
    "11120\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; $x }; say f, f, $x, $y»,
    "11120\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; $x++; $x }; say f, f, f, $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my ($x, $w) := ($y, 2) }; $x }; say f, f, $x, $y»,
    "11120\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my ($x, $w) := ($y, 2) }; $x++; $x }; say f, f, f, $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my ($x, $w) := ($y, 2) }; temp $x = 8; $x++; $x }; say f, f, $x, $y»,
    "99120\n";
shows Q«my $x = 1; my $y = 20; sub f($n) { if $n { my $x = 5; $x := $y }; $x++; $x }; say f(1), f(0), f(0), $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f($n) { if $n { my $x; $x := $y }; $x++; $x }; say f(0), f(1), f(0), $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f($n) { { my $x = 5; $x := $y; $x++ }; $x++; $x }; say f(1), f(0), f(0), $x, $y»,
    "234423\n";
shows Q«my $y = 20; sub f { my $x = 1; once { my $x = 5; $x := $y }; $x++; $x }; say f, f, $y»,
    "2220\n";
shows Q«my $x = 1; my $y = 20; my &f = { once { my $x = 5; $x := $y }; $x++; $x }; say f, f, f, $x, $y»,
    "444420\n";
shows Q«my $x = 1; my $y = 20; for ^3 { once { my $x = 5; $x := $y }; $x++ }; say $x, $y»,
    "420\n";
shows Q«my $x = 1; my $y = 20; (^3).map({ once { my $x = 5; $x := $y }; $x++ }).eager.say; say $x, $y»,
    "(1 2 3)\n420\n";
shows Q«my $x = 1; my $y = 20; sub f { try { my $x = 5; $x := $y; $x++ }; $x++; $x }; say f, f, $x, $y»,
    "23322\n";
shows Q«my $x = 1; my $y = 20; sub f { do { my $x = 5; $x := $y; $x++ }; $x++; $x }; say f, f, $x, $y»,
    "23322\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; sub g { $x++ }; g; $x }; say f, f, $x, $y»,
    "23320\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; my &g = { $x++ }; g; $x }; say f, f, $x, $y»,
    "23320\n";
shows Q«my $z = {a => 9}; module M235 { my $z = {a => 4}; module N235 { our sub f235 { $z<a>++; $z } } }; say M235::N235::f235, $z»,
    "\{a => 5}\{a => 9}\n";
shows Q«my $z = {a => 9}; module M236 { my $z = {a => 4}; our sub f236 { $z<a>++; $z } }; say M236::f236, $z»,
    "\{a => 5}\{a => 9}\n";
shows Q«my $z = {a => 9}; module M237 { my $z = {a => 4}; our sub f237 { $z<a> += 3; $z<b> //= 1; $z.raku } }; say M237::f237, $z»,
    "\$\{:a(7), :b(1)}\{a => 9}\n";
shows Q«my $z = [9]; module M238 { my $z = [4]; our sub f238 { $_++ for $z.list; $z } }; say M238::f238, $z»,
    "[5][9]\n";
shows Q«my $z = [9]; module M239 { my $z = [4]; our sub f239 { $_++ for @$z; $z } }; say M239::f239, $z»,
    "[5][9]\n";
shows Q«my $z = [9]; module M241 { my $z = [4]; our sub f241 { $z[0]++; $z } }; say M241::f241, $z»,
    "[5][9]\n";
shows Q«my $z = [9]; module M242 { my $z = [4]; our sub f242 { $z[0] = 1; $z[1]--; $z.raku } }; say M242::f242, $z»,
    "\$[1, -1][9]\n";
shows Q«my $z = 9; module M244 { my $z = 4; { module N244 { our sub f244 { $z = 6; $z } } }; our sub g244 { $z } }; say M244::N244::f244, M244::g244, $z»,
    "669\n";
shows Q«my $z = 9; module M245 { my $z = 4; if 1 { module N245 { our sub f245 { $z = 6; $z } } }; our sub g245 { $z } }; say M245::N245::f245, M245::g245, $z»,
    "669\n";
shows Q«my $z = 9; class M249 { my $z = 4; { my $z = 5; our sub f249 { my &c = { $z++ }; c(); $z } }; our sub g249 { $z } }; say M249::f249, M249::g249, $z»,
    "649\n";
shows Q«module C251 { my $z = 4; our sub f251 { $z }; { my $z = 7; sub h { $z }; say h } }»,
    "7\n";
shows Q«module C252 { my $z = 4; our sub f252 { $z }; { my $z = 7; { sub h { $z }; say h } } }»,
    "7\n";
shows Q«module C253 { my @z = 4; our sub f253 { @z }; { my @z = 7; sub h { @z }; say h } }»,
    "[7]\n";
shows Q«class C254 { my $z = 4; if 1 { my $z = 7; our sub h254 { $z } } }; say C254::h254»,
    "7\n";
shows Q«class C255 { my $z = 4; if 1 { my $z = 7; my sub h { $z }; say h } }»,
    "7\n";
shows Q«class C256 { my $z = 4; if 1 { my $z = 7; my sub h { $z++ }; h; say $z }; say $z }»,
    "8\n4\n";
shows Q«class C257 { my $z = 4; for 1,2 { my $z = $_; my sub h { $z++ }; h; say $z }; say $z }»,
    "2\n3\n4\n";
shows Q«class C258 { my $z = 4; if 1 { my $z = 7; method h { $z++ } }; method f { $z } }; C258.h; say C258.h, C258.f»,
    "84\n";
shows Q«my $z = 9; module M259 { my $z = 4; { module N259 { our sub f259 { say ($z = 6); $z } } }; our sub g259 { $z } }; say M259::N259::f259, M259::g259, $z»,
    "6\n669\n";
shows Q«my @z = 9; module M262 { my @z = 4; { module N262 { our sub f262 { @z = 6; @z } } }; our sub g262 { @z } }; say M262::N262::f262, M262::g262, @z»,
    "[6][6][9]\n";
shows Q«class C265 { if 1 { my $z = 7; our sub h265 { $z } }; my $z = 4; }; say C265::h265»,
    "7\n";
shows Q«class C266 { my $z = 4; if 1 { my $z = 7; our sub h266 { $z }; 1 } }; say C266::h266»,
    "7\n";
shows Q«class C267 { my $z = 4; for 1 { my $z = 7; our sub h267 { $z } } }; say C267::h267»,
    "7\n";
shows Q«class C268 { my $z = 4; if 1 { my $z = 7; our sub h268 { $z++ }; h268 }; method m { $z } }; say C268.m, C268::h268»,
    "48\n";
shows Q«class C269 { my @z = 4; if 1 { my @z = 7; our sub h269 { @z } } }; say C269::h269»,
    "[7]\n";
shows Q«class C270 { my @z = 4; if 1 { my @z = 7; our sub h270 { @z.push(1) } }; method m { @z } }; C270::h270; say C270::h270, C270.m»,
    "[7 1 1][4]\n";
shows Q«module C272 { my $z = 4; our sub f272 { $z }; { my $z = 7; sub h { $z += 2 }; h; say $z; say f272 }; say $z }»,
    "9\n4\n4\n";
shows Q«class C276 { my $z = 4; method f { $z }; for 1..2 -> $i { my $z = $i; my $c = sub { $z++ }; $c(); say $z }; say $z }; say C276.f»,
    "2\n3\n4\n4\n";
shows Q«class C277 { my $z = 4; method f { $z }; { my $z = 7; my $c = { $z++ }; $c(); say $z }; say $z }; say C277.f»,
    "8\n4\n4\n";
shows Q«EVAL 'class C1283 { my $z = 4; our sub f283 { $z }; { my $z = 7; our sub h283 { $z } } }; say C1283::f283(); say C1283::h283()'»,
    "4\n7\n";
shows Q«EVAL 'class C1284 { my $z = 4; our sub f284 { $z }; { my $z = 7; our sub h284 { $z } }; say $z }; say C1284::f284(); say C1284::f284()'»,
    "4\n4\n4\n";
shows Q«EVAL 'class C1286 { my $z = 4; method f { $z }; { my $z = 7; our sub h286 { $z } } }; say C1286.f'»,
    "4\n";
shows Q«EVAL 'class C1287 { my $z = 4; our sub f287 { $z }; { my $z = 7; our sub h287 { $z } } }; say C1287::h287(); say C1287::f287()'»,
    "7\n4\n";
shows Q«EVAL 'my $z = 9; module M291 { my $z = 4; { module N291 { our sub f291 { $z = 6; $z } } }; our sub g291 { $z } }; say M291::N291::f291, M291::g291, $z'»,
    "669\n";
shows Q«EVAL 'my $z = 9; module M292 { my $z = 4; module N292 { our sub f292 { $z = 6; $z } }; our sub g292 { $z } }; say M292::N292::f292, M292::g292, $z'»,
    "669\n";
shows Q«EVAL 'my $z = 9; module M295 { my $z = 4; { module N295 { our sub f295 { say ($z = 6); $z } } }; our sub g295 { $z } }; say M295::N295::f295, M295::g295, $z'»,
    "6\n669\n";
shows Q«EVAL 'my $z = 9; module M296 { my $z = 4; module N296 { our sub f296 { say ($z = 6); $z } }; our sub g296 { $z } }; say M296::N296::f296, M296::g296, $z'»,
    "6\n669\n";
shows Q«EVAL 'my $z = 9; module M297 { my $z = 4; { module N297 { our sub f297 { my $q = ($z = 6); $z } } }; our sub g297 { $z } }; say M297::N297::f297, M297::g297, $z'»,
    "669\n";
shows Q«EVAL 'my @z = 9; module M298 { my @z = 4; module N298 { our sub f298 { @z = 6; @z } }; our sub g298 { @z } }; say M298::N298::f298, M298::g298, @z'»,
    "[6][6][9]\n";
shows Q«EVAL 'my @z = 9; module M299 { my @z = 4; module N299 { our sub f299 { @z = 6; 1 } }; our sub g299 { @z } }; say M299::N299::f299, M299::g299, @z'»,
    "1[6][9]\n";
shows Q«EVAL 'my @z = 9; module M300 { my @z = 4; module N300 { our sub f300 { @z = 6; @z } }; our sub g300 { @z } }; M300::N300::f300; say M300::g300, @z'»,
    "[6][9]\n";
shows Q«EVAL 'my %z = :9a; module M301 { my %z = :4a; module N301 { our sub f301 { %z = :6a; %z } }; our sub g301 { %z } }; M301::N301::f301; say M301::g301, %z'»,
    "\{a => 6}\{a => 9}\n";
shows Q«my $z = 9; module M319 { my $z = 4; my &b = { module N319 { our sub f319 { $z } } }; b() }; say M319::N319::f319»,
    "4\n";
shows Q«my $z = 9; module M320 { my $z = 4; sub b { module N320 { our sub f320 { $z++ } } }; b(); say $z }; say M320::N320::f320; say M320::N320::f320; say $z»,
    "4\n4\n5\n9\n";
shows Q«my $z = 9; module M322 { my $z = 4; (1,).map({ module N322 { our sub f322 { $z } } }).eager }; say M322::N322::f322»,
    "4\n";
shows Q«module M331 { my $z = 4; our sub m { (1,).map({ module N331 { our sub f331 { $z } } }).eager; N331::f331 } }; my $z = 7; say M331::m»,
    "4\n";
shows Q«my $z = 9; module M339 { my $z = 4; if 1 { class N339 { our sub f339 { $z++ }; method m { $z } } } }; say M339::N339::f339, M339::N339.m»,
    "45\n";
shows Q«my $z = 9; module M340 { my $z = 4; our sub g340 { $z }; my &b = { module N340 { our sub f340 { $z } } }; b() }; say M340::N340::f340, M340::g340»,
    "44\n";
shows Q«my $z = 9; module M341 { my $z = 4; my &b = { $z; module N341 { our sub f341 { $z } } }; b() }; say M341::N341::f341»,
    "4\n";
shows Q«my $z = 9; module M342 { my $z = 4; my &b = { module N342 { our sub f342 { $z } } }; b(); say N342::f342 }; say M342::N342::f342»,
    "4\n4\n";
shows Q«sub s($z) { module M349 { my $z = 4; our sub f349 { cas $z, 4, 8; $z } }; M349::f349, $z }; say s(1), s(2)»,
    "(8 1)(8 2)\n";
shows Q«sub s { my $z = 9; module M351 { my $z = 4; our sub f351 { my $z = 2; { $z }() }; our sub g351 { EVAL '$z' } }; M351::f351, M351::g351, $z }; say s»,
    "(2 4 9)\n";
shows Q«my @z = 9; module M354 { my @z = 4; if 1 { module N354 { our sub f354 { @z = 6; @z } } }; our sub g354 { @z } }; say M354::N354::f354, M354::g354, @z»,
    "[6][6][9]\n";
shows Q«my @z = 9; module M355 { my @z = 4; module N355 { our sub f355 { @z = 6; @z } }; our sub g355 { @z } }; say M355::N355::f355, M355::g355, @z»,
    "[6][6][9]\n";
shows Q«my $z357 = 1; class D357 { our $z357 = 2; method f { $z357 }; method g { (1,).map({ $z357 }).join } }; say D357.f, D357.g»,
    "22\n";
shows Q«module C368 { my $z368 = 1; class D368 { our $z368 = 2; has $.a = $z368; method f { (1,).map({ $z368 }).join } } }; my $z368 = 5; say C368::D368.new.a, C368::D368.new.f»,
    "22\n";
shows Q«class C1378 { my $z378 = 11; class C3378 { class C4378 { our $z378 = 21; method g { my &i = { $z378 }; i() } } } }; say C1378::C3378::C4378.g»,
    "21\n";
shows Q«class M392 { my $z = 1; for 1, 2 -> $z { sub f { $z }; print f }; print $z }»,
    "121";
shows Q«constant $z = 10; sub f { $z ~= 3 }; try f(); say $!.^name, $!.message»,
    "X::AdHocCannot assign to an immutable value\n";
shows Q«module M403 { my $z = 1; for 1 { for 1, 2 -> $z { module N403 { our sub f403 { $z } }; print N403::f403() } }; module O403 { our sub f403 { $z } } }; say M403::N403::f403(), M403::O403::f403()»,
    "1221\n";
shows Q«module M406 { my $z = 1; for 1, 2 -> $z is copy { my &f = { sub g { $z++ }; g }; f; f; print $z }; print $z }»,
    "341";
shows Q«module M407 { my $z = 1; for 1, 2 -> $z is copy { sub f { $z++ }; f; f; print $z }; print $z }»,
    "341";
shows Q«module M419 { my $z = 1; for 1, 2 -> $z { sub f { $z }; print f() }; }; say 1»,
    "121\n";
shows Q«module M427 { my $z = 1; for ^2 -> $z, $y? { for 5, 6 -> $w { sub f { $z ~ $w }; print f } }; print $z }»,
    "05061";
shows Q«our $z439 = 100; class M439 { my $z439 = 1; { my $z439 = 5; our sub f439 { (-> { $z439 })() } }; our sub g439 { $z439 } }; say M439::f439, M439::g439»,
    "51\n";
shows Q«our $z441 = 200; module A441 { my $z441 = 10; if 5 -> $z441 { our sub f441 { (-> { $z441 })() } } }; say A441::f441()»,
    "5\n";
shows Q«our $z442 = 200; sub mk { our module A442 { my $z442 = 10; if 5 -> $z442 { our sub f442 { (-> { $z442 })() } } } }; mk; mk; say A442::f442()»,
    "5\n";
shows Q«sub g { constant $z = 10; sub f { $z ~= 3 }; try f(); say $!.^name, $!.message }; g»,
    "X::AdHocCannot assign to an immutable value\n";
