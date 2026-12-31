use Test;
use MONKEY-SEE-NO-EVAL;

# The variables a routine of a package means, beside the variables of a block, of the file and of the caller that have the same name (#25789).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 240;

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

shows Q«constant $z = 3; module M10 { for 1 { class C110 { my $z = 5; our sub g130 { say (-> { $z })() } } } }; M10::C110::g130()»,
    "5\n";
shows Q«my $z = 3; module M11 { for 1 { class C111 { my $z = 5; our sub g131 { say (-> { $z })() } } } }; M11::C111::g131()»,
    "5\n";
shows Q«constant $z = 3; module M12 { class C112 { my $z = 5; our sub g132 { say (-> { $z })() } } }; M12::C112::g132()»,
    "5\n";
shows Q«constant $z = 3; class C113 { my $z = 5; our sub g133 { say (-> { $z })() } }; C113::g133()»,
    "5\n";
shows Q«my $z4 = 3; class C14 { { sub s3 { our $z4 = 18; our sub g44 { say (gather { take $z4 }) } }; s3 } }; C14::g44()»,
    "(18)\n";
shows Q«my $z5 = 3; class C15 { sub s3 { our $z5 = 18; our sub g45 { say (gather { take $z5 }) } }; s3 }; C15::g45()»,
    "(18)\n";
shows Q«my $z6 = 3; class C16 { sub s3 { our $z6 = 18; our sub g46 { say (-> { $z6 })() } }; s3 }; C16::g46()»,
    "18\n";
shows Q«my $z7 = 3; class C17 { my $z7 = 11; { sub s3 { our $z7 = 18; our sub g47 { say (gather { take $z7 }) } }; s3 } }; C17::g47()»,
    "(18)\n";
shows Q«my $z8 = 3; class C18 { my $z8 = 11; { sub s3 { our $z8 = 18; our sub g48 { say $z8 } }; s3 } }; C18::g48()»,
    "18\n";
shows Q«my $z9 = 3; class C19 { my $z9 = 11; sub s3 { our $z9 = 18; our sub g49 { say (gather { take $z9 }) } }; s3 }; C19::g49()»,
    "(18)\n";
shows Q«my $z10 = 3; class C110 { my $z10 = 11; { our $z10 = 18; our sub g410 { say (gather { take $z10 }) } } }; C110::g410()»,
    "(18)\n";
shows Q«my $z11 = 3; class C111 { my $z11 = 11; { our $z11 = 18; our sub g411 { my &c = { $z11 }; say c() } } }; C111::g411()»,
    "18\n";
shows Q«my $z = 3; module M112 { package P212 { sub s6 { our class C712 { our sub g912 { say EVAL q[$z] } } }; s6 }; my $z = 11 }; M112::P212::C712::g912()»,
    "11\n";
shows Q«my $z = 3; module M113 { package P213 { our class C713 { our sub g913 { say EVAL q[$z] } } }; my $z = 11 }; M113::P213::C713::g913()»,
    "11\n";
shows Q«my $z = 3; module M114 { sub s6 { our class C714 { our sub g914 { say EVAL q[$z] } } }; s6; my $z = 11 }; M114::C714::g914()»,
    "11\n";
shows Q«my $z = 3; module M115 { package P215 { sub s6 { our class C715 { our sub g915 { say $z } } }; s6 }; my $z = 11 }; M115::P215::C715::g915()»,
    "11\n";
shows Q«my $z = 3; module M416 { my sub h7 { $z = 41; sub dd($p = $z) { $p }; say dd() }; h7 }»,
    "41\n";
shows Q«my $z = 3; module M417 { my sub h7 { (-> { $z = 41 })(); sub dd($p = $z) { $p }; say dd() }; h7 }»,
    "41\n";
shows Q«my $z = 3; module M420 { { multi h7(Int $a) { $z = 41; say $z }; h7(1); my $z = 22 }; my $z = [] }»,
    "41\n";
shows Q«my $z = 3; module M122 { our sub g222 { EVAL q[$z = 43]; sub dd($p = $z) { $p }; say dd() } }; { my $z = 600; M122::g222() }»,
    "43\n";
shows Q«my $z = 3; class C225 { state $z = 35; package P625 { our sub g725 { sub w { $z = 45 }; w }; our sub g825 { say (1,2).map({ $z ~ $_ }) } } }; C225::P625::g725(); C225::P625::g825()»,
    "(451 452)\n";
shows Q«my $z = 3; class C226 { state $z = 35; package P626 { our sub g726 { $z = 45 }; our sub g826 { say $z } } }; C226::P626::g726(); C226::P626::g826()»,
    "45\n";
shows Q«my $z = 3; class C227 { my $z = 35; package P627 { our sub g727 { $z = 45 }; our sub g827 { say (1,2).map({ $z ~ $_ }) } } }; C227::P627::g727(); C227::P627::g827()»,
    "(451 452)\n";
shows Q«my $z = 3; class C228 { state $z = 35; package P628 { our sub g828 { say (1,2).map({ $z ~ $_ }) } } }; C228::P628::g828()»,
    "(351 352)\n";
shows Q«my $z = 3; class C229 { state $z = 35; package P629 { our sub g829 { say (-> { $z })(); { my $z = 1 } } } }; C229::P629::g829()»,
    "35\n";
shows Q«my $z = 3; class C131 { if 1 { class C431 { my $z = 56; our sub g531 { sub i { $z }; say i() } } } }; C131::C431::g531()»,
    "56\n";
shows Q«my $z = 3; class C132 { if 1 { class C332 { class C432 { my $z = 56; our sub g532 { sub i { $z }; say i() } } } } }; C132::C332::C432::g532()»,
    "56\n";
shows Q«my $z = 3; class C433 { my $z = 56; our sub g533 { sub i { $z }; say i() } }; C433::g533()»,
    "56\n";
shows Q«my $z = 3; module M135 { sub s9 { for 1, 2 { my $z = 21; { our sub g1335 { my &c = sub { $z }; say c() } } } }; s9 }; M135::g1335()»,
    "21\n";
shows Q«my $z = 3; module M136 { my $z = 7; sub s9 { for 1, 2 { my $z = 21; our sub g1336 { my &c = sub { $z }; say c() } } }; s9 }; M136::g1336()»,
    "21\n";
shows Q«module M537 { for 1, 2 { my $z = 21; multi h7(Int $a) { { my $z = 1 }; say (1,2).map({ $z ~ $_ }) }; h7(1) } }»,
    "(211 212)\n(211 212)\n";
shows Q«class C138 { our $z38 = 11; module M538 { for 1, 2 { my $z38 = 21; multi h7(Int $a) { say (1,2).map({ $z38 ~ $_ }) }; h7(1) } } }»,
    "(211 212)\n(211 212)\n";
shows Q«class C139 { our $z39 = 11; module M539 { my $z39 = 21; sub h7(Int $a) { say (1,2).map({ $z39 ~ $_ }) }; h7(1) } }»,
    "(211 212)\n";
shows Q«class C140 { our $z40 = 11; module M540 { for 1, 2 { my $z40 = 21; sub h7(Int $a) { say $z40 }; h7(1) } } }»,
    "21\n21\n";
shows Q«module M241 { constant $z = 35; sub s8 { my $z = 19; our class C941 { multi h10(Int $a) { say (1,2).map({ $z ~ $_ }) }; h10(1) } }; s8; s8 }»,
    "(191 192)\n(191 192)\n";
shows Q«module M242 { constant $z = 35; sub s8 { my $z = 19; our class C942 { multi h10(Int $a) { say (1,2).map({ $z ~ $_ }); $z[0] = 8 }; h10(1) } }; s8; s8 }»,
    "(191 192)\n(191 192)\n";
shows Q«my $z = 3; if 1 { our class C243 { my $z = 35; class C343 { class C443 { our sub g643 { for 1 { say $z } } } } } }; C243::C343::C443::g643()»,
    "35\n";
shows Q«my $z = 3; class C244 { my $z = 35; class C344 { class C444 { our sub g644 { for 1 { say $z } } } } }; C244::C344::C444::g644()»,
    "35\n";
shows Q«my $z45 = 3; class C245 { my $z45 = 35; class C345 { our sub g645 { for 1 { say $z45 } } }; module M945 { our $z45 = 19 } }; C245::C345::g645()»,
    "35\n";
shows Q«my $z = 3; class C246 { my $z = 35; class C346 { our sub g646 { for 1 { say $z } } }; module M946 { constant $z = 19 } }; C246::C346::g646()»,
    "35\n";
shows Q«my $z47 = 3; class C247 { my $z47 = 35; class C347 { our sub g647 { for 1 { say $z47 } } }; module M947 { our $z47 = 19; { multi h13() { $z47++ } } } }; C247::C347::g647()»,
    "35\n";
shows Q«my $z48 = 3; module C148 { sub s3 { our $z48 = 18; our sub g448 { say (-> { $z48 })() } }; s3 }; C148::g448()»,
    "18\n";
shows Q«my $z49 = 3; class C149 { our $z49 = 18; our sub g449 { say (-> { $z49 })() } }; C149::g449()»,
    "18\n";
shows Q«my $z50 = 3; class C150 { sub s3 { our $z50 = 18; our sub g450 { say $z50 } }; s3 }; C150::g450()»,
    "18\n";
shows Q«my $z51 = 3; class C151 { sub s3 { our $z51 = 18; sub g4 { say (-> { $z51 })() }; g4 }; s3 }»,
    "18\n";
shows Q«my $z52 = 3; class C152 { sub s3 { our $z52 = 18; say (-> { $z52 })() }; s3 }»,
    "18\n";
shows Q«class C153 { sub s3 { our $z53 = 18; our sub g453 { say (-> { $z53 })() } }; s3 }; C153::g453()»,
    "18\n";
shows Q«class C154 { sub s3 { our $z54 = 18; our sub g454 { my &c = { $z54 = 5 }; c(); say $z54 } }; s3 }; C154::g454()»,
    "5\n";
shows Q«my $z = 3; class C155 { class C355 { my $z = 18; class C455 { my $z = 56; our sub g555 { sub i { $z }; say i() } } } }; C155::C355::C455::g555()»,
    "56\n";
shows Q«my $z = 3; class C156 { if 1 { class C356 { my $z = 18; class C456 { my $z = 56; our sub g556 { sub i { $z }; say i() } } } } }; C156::C356::C456::g556()»,
    "56\n";
shows Q«my $z = 3; class C157 { my $z = 11; class C357 { class C457 { my $z = 56; our sub g557 { sub i { $z }; say i() } } } }; C157::C357::C457::g557()»,
    "56\n";
shows Q«my $z = 3; class C358 { my $z = 18; class C458 { my $z = 56; our sub g558 { sub i { $z }; say i() } } }; C358::C458::g558()»,
    "56\n";
shows Q«my $z = 3; module C159 { my $z = 11; if 1 { module C359 { my $z = 18; module C459 { my $z = 56; our sub g559 { sub i { $z }; say i() } } } } }; C159::C359::C459::g559()»,
    "56\n";
shows Q«my $z = 3; module M461 { sub h7 { $z = 41; sub dd($p = $z) { $p }; say dd() }; h7; my $y = 22 }»,
    "41\n";
shows Q«my $z = 3; module M462 { sub h7 { $z = 41; my &c = -> $p = $z { $p }; say c() }; h7 }»,
    "41\n";
shows Q«my $z = 3; our sub g265 { sub dd($p = $z) { $p }; say dd() }; { my $z = 600; g265() }»,
    "3\n";
shows Q«my $z = 3; module M172 { our sub g272 { $z = 4; sub dd() { $z }; say dd() } }; { my $z = 600; M172::g272() }»,
    "4\n";
shows Q«my $z = 3; our sub g273 { sub dd() { $z }; say dd() }; { my $z = 600; g273() }»,
    "3\n";
shows Q«my $z = 3; class M175 { method g2 { sub dd() { $z }; say dd() } }; { my $z = 600; M175.g2() }»,
    "3\n";
shows Q«my $z = 3; sub g2 { sub dd() { $z }; say dd() }; { my $z = 600; g2() }»,
    "3\n";
shows Q«my $z = 3; module M178 { our sub g278 { sub dd() { $z }; say dd() } }; sub q { my $z = 600; M178::g278() }; q»,
    "3\n";
shows Q«my $z = 3; module M180 { our sub g280 { say $z } }; sub q { my $z = 600; M180::g280() }; q»,
    "3\n";
shows Q«my $z = 3; sub g2 { say $z }; { my $z = 600; g2() }»,
    "3\n";
shows Q«my $z = 3; class M182 { method g2 { say $z } }; { my $z = 600; M182.g2() }»,
    "3\n";
shows Q«constant $z = 3; module M183 { { my $z = 35 }; for 1 { class C1183 { my $z = 7; our sub g1383 { say (-> { $z })() } } } }; M183::C1183::g1383()»,
    "7\n";
shows Q«module M184 { { my $z = 35 }; for 1 { class C1184 { my $z = 7; our sub g1384 { say (-> { $z })() } } } }; M184::C1184::g1384()»,
    "7\n";
shows Q«module M185 { { my $z = 35 }; class C1185 { my $z = 7; our sub g1385 { say (-> { $z })() } } }; M185::C1185::g1385()»,
    "7\n";
shows Q«{ my $z = 35 }; class C1186 { my $z = 7; our sub g1386 { say (-> { $z })() } }; C1186::g1386()»,
    "7\n";
shows Q«constant $z = 3; module M187 { for 1, 2 { class C1187 { my $z = 7; our sub g1387 { say (-> { $z })() } } } }; M187::C1187::g1387()»,
    "7\n";
shows Q«constant $z = 3; module M188 { for 1, 2 { class C1188 { my $z = 7; our sub g1388 { say $z } } } }; M188::C1188::g1388()»,
    "7\n";
shows Q«constant $z = 3; module M189 { for 1 { class C1189 { my $z = 7; our sub g1389 { say (-> { $z })() } } } }; for ^2 { M189::C1189::g1389() }»,
    "7\n7\n";
shows Q«constant $z = 3; module M190 { { my $z = 35 }; for 1 { class C1190 { my $z = 7; our sub g1390 { say (-> { $z })() } } } }; for ^2 { M190::C1190::g1390() }»,
    "7\n7\n";
shows Q«constant $z = 3; class C1191 { my $z = 7; our sub g1391 { say (-> { $z })() } }; for ^2 { C1191::g1391() }»,
    "7\n7\n";
shows Q«constant $z = 3; class C1192 { my $z = []; our sub g1392 { say (-> { $z })() } }; C1192::g1392()»,
    "[]\n";
shows Q«my $z = 3; class C1193 { my $z = []; our sub g1393 { say (-> { $z })() } }; C1193::g1393()»,
    "[]\n";
shows Q«class C194 { our $z94 = 11; module M594 { my $z94 = 21; sub h7 { { my $z94 = 1 }; say (-> { $z94 })() }; h7 } }»,
    "21\n";
shows Q«class C195 { our $z95 = 11; module M595 { for 1, 2 { my $z95 = 21; sub h7 { { my $z95 = 1 }; say (-> { $z95 })() }; h7 } } }»,
    "21\n21\n";
shows Q«class C196 { module M596 { for 1, 2 { my $z = 21; sub h7 { { my $z = 1 }; say (-> { $z })() }; h7 } } }»,
    "21\n21\n";
shows Q«module M597 { for 1, 2 { my $z = 21; sub h7 { { my $z = 1 }; say (-> { $z })() }; h7 } }»,
    "21\n21\n";
shows Q«module C198 { our $z98 = 11; module M598 { for 1, 2 { my $z98 = 21; sub h7 { { my $z98 = 1 }; say (-> { $z98 })() }; h7 } } }»,
    "21\n21\n";
shows Q«our $z99 = 11; module M599 { for 1, 2 { my $z99 = 21; sub h7 { { my $z99 = 1 }; say (-> { $z99 })() }; h7 } }»,
    "21\n21\n";
shows Q«our $z100 = 11; for 1, 2 { my $z100 = 21; sub h7 { { my $z100 = 1 }; say (-> { $z100 })() }; h7 }»,
    "21\n21\n";
shows Q«our $z101 = 11; my $y = 2; { my $z101 = 21; sub h7 { { my $z101 = 1 }; say (-> { $z101 })() }; h7 }»,
    "21\n";
shows Q«module M2102 { constant $z = 35; sub s8 { my $z = 19; class C9102 { sub h10 { say (-> { $z })(); $z = 8 }; h10() } }; s8; s8 }»,
    "19\n19\n";
shows Q«module M2103 { sub s8 { my $z = 19; class C9103 { sub h10 { say (-> { $z })(); $z = 8 }; h10() } }; s8; s8 }»,
    "19\n19\n";
shows Q«sub s8 { my $z = 19; class C9106 { sub h10 { say (-> { $z })(); $z[0] = 8 }; h10() } }; s8; s8»,
    "19\n19\n";
shows Q«module M2107 { constant $z = 35; sub s8 { my $z = 19; class C9107 { sub h10 { say (-> { $z })(); $z[0] = 8 }; try h10() } }; s8; s8 }»,
    "19\n19\n";
shows Q«module M2108 { constant $z = 35; sub s8 { my $z = 19; class C9108 { sub h10 { say (-> { $z })() }; h10() } }; s8; s8 }»,
    "19\n19\n";
shows Q«my $z = 3; module M1109 { class C7109 { our sub g8109 { $z = 41 }; our sub g9109 { say EVAL q[$z] } }; my $z = 11 }; M1109::C7109::g9109()»,
    "11\n";
shows Q«my $z = 3; module M1110 { sub s6 { class C7110 { our sub g8110 { $z = 41 }; our sub g9110 { say EVAL q[$z] } } }; s6; my $z = 11 }; M1110::C7110::g9110()»,
    "11\n";
shows Q«my $z = 3; module M1111 { module M3111 { sub s4 { my $z = 56 } }; sub s6 { our class C7111 { our sub g9111 { say EVAL q[$z] } } }; s6; my $z = 11 }; M1111::C7111::g9111()»,
    "11\n";
shows Q«my $z = 3; module M1112 { package P2112 { module M3112 { sub s4 { my $z = 56 } }; sub s6 { our class C7112 { our sub g9112 { say EVAL q[$z] } } }; s6 }; my $z = 11 }; M1112::P2112::C7112::g9112()»,
    "11\n";
shows Q«my $z = 3; module M1113 { package P2113 { sub s6 { our class C7113 { our sub g8113 { $z = 41 }; our sub g9113 { say EVAL q[$z] } } }; s6 }; my $z = 11 }; M1113::P2113::C7113::g9113()»,
    "11\n";
shows Q«my $z114 = 3; class C2114 { my $z114 = 35; class C3114 { class C4114 { our sub g6114 { for 1 { say $z114 } } } }; my module M9114 { our $z114 = 19 } }; C2114::C3114::C4114::g6114()»,
    "35\n";
shows Q«my $z115 = 3; class C2115 { my $z115 = 35; class C3115 { class C4115 { our sub g6115 { for 1 { say $z115 } } } }; module M9115 { our $z115 = 19; module M10115 { constant $z115 = 59 } } }; C2115::C3115::C4115::g6115()»,
    "35\n";
shows Q«my $z116 = 3; if 1 { class C2116 { my $z116 = 35; class C3116 { class C4116 { our sub g6116 { for 1 { say $z116 } } } }; module M9116 { our $z116 = 19 } } }; C2116::C3116::C4116::g6116()»,
    "35\n";
shows Q«my $z117 = 3; if 1 { class C2117 { my $z117 = 35; class C3117 { our sub g6117 { say $z117 } }; module M9117 { our $z117 = 19 } } }; C2117::C3117::g6117()»,
    "35\n";
shows Q«my $z = 3; if 1 { class C2118 { my $z = 35; class C3118 { our sub g6118 { say (-> { $z })() } }; module M9118 { constant $z = 19 } } }; C2118::C3118::g6118()»,
    "35\n";
shows Q«my $z = 3; module M1119 { my $z = 7; sub s9 { for 1, 2 { my $z = 21; { our sub g13119 { my &c = sub { $z }; say c() } } } }; s9 }; sub q { M1119::g13119() }; q»,
    "21\n";
shows Q«my $z = 3; module M1120 { my $z = 7; class C3120 { }; sub s9 { for 1, 2 { my $z = 21; { our sub g13120 { my &c = sub { $z }; say c() } } } }; s9 }; sub q { M1120::g13120() }; q»,
    "21\n";
shows Q«my $z121 = 3; module M1121 { my $z121 = 7; module M7121 { our $z121 = 19 }; sub s9 { for 1, 2 { my $z121 = 21; { our sub g13121 { my &c = sub { $z121 }; say c() } } } }; s9 }; sub q { M1121::g13121() }; q»,
    "21\n";
shows Q«my $z = 3; class C1124 { my $z = 11; if 1 { class C4124 { my $z = 56; our sub g5124 { say $z } } } }; C1124::C4124::g5124()»,
    "56\n";
shows Q«my $z = 3; class C1127 { my $z = 11; if 1 { class C3127 { my $z = 18; class C4127 { my $z = 56; our sub g5127 { say $z } } } } }; C1127::C3127::C4127::g5127()»,
    "56\n";
shows Q«my $z = 3; class C1128 { my $z = 11; if 1 { class C3128 { my $z = 18; class C4128 { my $z = 56; our sub g5128 { say (-> { $z })() } } } } }; C1128::C3128::C4128::g5128()»,
    "56\n";
shows Q«my $z = 3; module M4131 { { multi h7(Int $a) { (-> { $z = 41 })(); sub dd() { }; say $z }; h7(1); my $z } }»,
    "41\n";
shows Q«my $z = 3; module M4132 { { sub h7() { (-> { $z = 41 })(); say $z }; h7(); my $z } }»,
    "41\n";
shows Q«my $z = 3; module M4133 { { sub h7() { $z = 41; say $z }; h7(); my $z } }»,
    "41\n";
shows Q«class C2135 { my $z135 = 35; class C3135 { our sub g6135 { say $z135 } }; module M9135 { our $z135; { constant $z135 = 5 }; sub h13 { $z135++ } } }; C2135::C3135::g6135()»,
    "35\n";
shows Q«class C2136 { my $z136 = 35; class C3136 { our sub g6136 { say $z136 } }; module M9136 { our $z136; { constant $z136 = 5 } } }; C2136::C3136::g6136()»,
    "35\n";
shows Q«{ class C2137 { my $z137 = 35; class C3137 { class C4137 { our sub g6137 { say $z137 } } }; module M9137 { our $z137; { constant $z137 = 5 }; { multi h13 { $z137++ } } } } }; C2137::C3137::C4137::g6137()»,
    "35\n";
shows Q«my $z139 = 3; module M1139 { my $z139 = 7; { our $z139 = 19 }; sub s9 { my $z139 = 21; our sub g13139 { say (-> { $z139 })() } }; s9 }; M1139::g13139()»,
    "21\n";
shows Q«module M1140 { my $z = 7; sub s9 { my $z = 21; our sub g13140 { say (-> { $z })() } }; s9 }; M1140::g13140()»,
    "21\n";
shows Q«module M1141 { { our $z141 = 19 }; sub s9 { my $z141 = 21; our sub g13141 { say (-> { $z141 })() } }; s9 }; M1141::g13141()»,
    "21\n";
shows Q«my $z = 3; module M1142 { package P2142 { { my $z }; sub s6 { class C7142 { our sub g9142 { say EVAL q[$z] } } }; s6 }; my $z = 5 }; sub q { M1142::P2142::C7142::g9142() }; q»,
    "5\n";
shows Q«module M2144 { constant $z = 35; sub s8 { my $z = 19; class C9144 { multi h10($a) { say (1,2).map({ $z ~ $_ }); $z = 8 }; h10(1) } }; s8; s8 }»,
    "(191 192)\n(191 192)\n";
shows Q«module M2145 { constant $z = 35; sub s8 { my $z = 19; class C9145 { sub h10($a) { say (1,2).map({ $z ~ $_ }); $z = 8 }; h10(1) } }; s8; s8 }»,
    "(191 192)\n(191 192)\n";
shows Q«our $z146 = 3; module M1146 { module M2146 { constant $z146 = 35; sub s8 { my $z146 = 19; class C9146 { multi h10($a) { say (1,2).map({ $z146 ~ $_ }); $z146 = 8 }; h10(1) } }; s8; s8 } }»,
    "(191 192)\n(191 192)\n";
shows Q«module M2147 { sub s8 { my $z = 19; class C9147 { multi h10($a) { say (1,2).map({ $z ~ $_ }); $z = 8 }; h10(1) } }; s8; s8 }»,
    "(191 192)\n(191 192)\n";
shows Q«my $z = 3; class C2149 { state $z = 35; package P6149 { our sub g7149 { sub w { $z = 45 }; w }; our sub g8149 { say (1,2).map({ $z ~ $_ }); { my $z } } } }; C2149::P6149::g7149(); C2149::P6149::g8149()»,
    "(451 452)\n";
shows Q«my $z = 3; class C2150 { my $z = 35; package P6150 { our sub g7150 { sub w { $z = 45 }; w }; our sub g8150 { say (1,2).map({ $z ~ $_ }); { my $z } } } }; C2150::P6150::g7150(); C2150::P6150::g8150()»,
    "(451 452)\n";
shows Q«my $z = 3; class C2151 { my $z = 35; package P6151 { our sub g8151 { say (-> { $z })(); { my $z } } } }; C2151::P6151::g8151()»,
    "35\n";
shows Q«my $z = 3; class C2152 { my $z = 35; our sub g8152 { say (-> { $z })(); { my $z } } }; C2152::g8152()»,
    "35\n";
shows Q«my $z = 3; module C2153 { my $z = 35; our sub g8153 { say (-> { $z })(); { my $z = 1 } } }; C2153::g8153()»,
    "35\n";
shows Q«class C1155 { our $z155 = 11; module M5155 { my $z155 = 21; sub h7 { say (-> { $z155 })(); { my $z155 } }; h7 } }»,
    "21\n";
shows Q«class C1156 { our $z156 = 11; module M5156 { for 1,2 { my $z156 = 21; multi h7($a) { { my $z156 = 1 }; say (-> { $z156 })() }; h7(1) } } }»,
    "21\n21\n";
shows Q«class C1157 { our $z157 = 11; module M2157 { my $z157 = 5; our sub g4157 { $z157 } }; module M5157 { for 1,2 { my $z157 = 21; multi h7($a) { { my $z157 = 1 }; say (-> { $z157 })() }; h7(1) } } }»,
    "21\n21\n";
shows Q«module M4158 { { my $z } }; say 1»,
    "1\n";
shows Q«my $z = 3; module M4159 { { my $z } }; say 1»,
    "1\n";
shows Q«my $z = 3; module M4160 { { my $z; } }; say 1»,
    "1\n";
shows Q«my $z = 3; module M4161 { { my $z = 1 } }; say 1»,
    "1\n";
shows Q«my $z = 3; module M4162 { { sub h { $z }; my $z } }; say 1»,
    "1\n";
shows Q«my $z = 3; module M4163 { { sub h { $z = 4 }; h; my $z } }; say 1»,
    "1\n";
shows Q«my $z = 3; package P1165 { my $z = 11; our sub g2165 { say (-> { $z })(); $z = 45; { my $z = 77 } } }; for ^2 { P1165::g2165() }»,
    "11\n45\n";
shows Q«package P1167 { my $z = 11; our sub g2167 { say (1,2).map({ $z ~ $_ }); $z = 45; { my $z = 77 } } }; for ^2 { P1167::g2167() }»,
    "(111 112)\n(451 452)\n";
shows Q«class B168 { { our $z168 = 5; method f1 { EVAL(q[$z168]) } } }; my $z168 = 3; say B168.f1»,
    "5\n";
shows Q«sub mk { class B169 { { our $z169 = 5; method f1 { EVAL(q[$z169]) } } } }; mk; my $z169 = 3; say B169.f1»,
    "5\n";
shows Q«my $z170 = 3; class B170 { { our $z170 = 5; method f1 { EVAL(q[$z170]) } } }; say B170.f1»,
    "5\n";
shows Q«my $z171 = 3; class B171 { { our $z171 = 5; method f1 { $z171 } } }; say B171.f1»,
    "5\n";
shows Q«my $z172 = 3; class B172 { our $z172 = 5; method f1 { EVAL(q[$z172]) } }; say B172.f1»,
    "5\n";
shows Q«my $z = 3; module B174 { our &g1174 = sub { $z = 9; $z }; my $z = 5 }; say B174::g1174()»,
    "9\n";
shows Q«my $z = 3; module B175 { our &g1175 = sub { (-> { $z })() }; my $z = 5 }; say B175::g1175()»,
    "5\n";
shows Q«my $z = 3; module B176 { our &g1176 = sub { $z }; my $z = 5 }; say B176::g1176()»,
    "5\n";
shows Q«module B177 { our &g1177 = sub { (-> { $z = 9 })(); $z }; my $z = 5 }; say B177::g1177()»,
    "ERR Variable '\$z' is not declared. Perhaps you forgot a 'sub' if this was";
shows Q«my $z178 = 3; class C2178 { { our sub g5178 { say (-> { $z178 })() }; our $z178 = 7 } }; C2178::g5178()»,
    "7\n";
shows Q«package A181 { my $z = 3; if 5 -> $z { our sub f181 { $z } } }; say A181::f181()»,
    "5\n";
shows Q«if 5 -> $z { our sub f182 { EVAL(q[$z]) } }; say f182()»,
    "ERR Undeclared routine:";
shows Q«our $z183 = 3; module B183 { our $z183 = 22; our &g1183 = sub { (-> { $z183 })() } }; say B183::g1183()»,
    "22\n";
shows Q«constant $z = 10; { my $z = 4; our sub f185 { $z } }; say f185()»,
    "ERR Undeclared routine:";
shows Q«constant $z186 = 10; { my $z186 = 4; our sub f186 { $z186 } }; class B186 { our $z186; for 1 { my $z186 = 21; our &f186 = { (2,).map({ $z186 ~ $_ }) } } }; say B186::f186()»,
    "(212)\n";
shows Q«class B187 { our $z187; for 1 { my $z187 = 21; our &f187 = { (2,).map({ $z187 ~ $_ }) } } }; say B187::f187()»,
    "(212)\n";
shows Q«package A189 { constant $z = 10; given 7 -> $z { our sub f189 { $z } } }; say A189::f189()»,
    "7\n";
shows Q«our $z190 = 3; module A190 { constant $z190 = 10; { our sub f190 { $z190 } } }; say A190::f190()»,
    "10\n";
shows Q«module A191 { constant $z = 10; { our sub f191 { $z } } }; say A191::f191()»,
    "10\n";
shows Q«our $z192 = 3; module A192 { constant $z192 = 10; our sub f192 { $z192 } }; say A192::f192()»,
    "10\n";
shows Q«my $z = 3; module A193 { constant $z = 10; { our sub f193 { $z } } }; say A193::f193()»,
    "10\n";
shows Q«our $z196 = 3; role B196 { BEGIN { my $z196 = 1; method f { $z196 } }; method g1 { (2,).map({ $z196 ~ $_ }) } }; { my $z196 = 8; say B196.g1 }»,
    "(32)\n";
shows Q«module M197 { our $z197 = 1; our sub f197 { -> $q is rw { $q = 47 }($z197); say $z197 } }; M197::f197(); say $M197::z197»,
    "47\n47\n";
shows Q«module M198 { our $z198 = 1; our sub f198 { -> $q is rw { $q = 47 }($z198); my &c = sub { $z198 }; say c() } }; M198::f198(); say $M198::z198»,
    "47\n47\n";
shows Q«module M200 { sub f { -> $q is rw { $q = 47 }($z200); my &c = sub { $z200 }; say c() }; our $z200 = 1; f }; say $M200::z200»,
    "ERR Variable '\$z200' is not declared. Perhaps you forgot a 'sub' if this";
shows Q«my $z201 = 3; module M201 { our sub f201 { -> $q is rw { $q = 47 }($z201); my &c = sub { $z201 }; say c() }; our $z201 = 1 }; M201::f201(); say $M201::z201»,
    "47\n47\n";
shows Q«my $z202 = 3; sub s3 { module M202 { sub f { -> $q is rw { $q = 47 }($z202); my &c = sub { $z202 }; say c() }; our $z202 = 1; f } }; s3; s3»,
    "47\n47\n";
shows Q«my $z203 = 3; sub s3 { module M203 { sub f { -> $q is rw { $q = 47 }($z203); say $z203 }; our $z203 = 1; f } }; s3; s3»,
    "47\n47\n";
shows Q«my $z204 = 3; sub s3 { module M204 { multi f(Int $a) { -> $q is rw { $q = 47 }($z204); say $z204 }; f(1); our $z204 = 1 } }; s3; s3»,
    "47\n47\n";
shows Q«my $z205 = 3; sub s3 { module M205 { sub f { $z205 = 47; say $z205 }; f; our $z205 = 1 } }; s3; s3»,
    "47\n47\n";
shows Q«my $z206 = 3; sub s3 { module M206 { sub f { $z206 = 47; my &c = sub { $z206 }; say c() }; f; our $z206 = 1 } }; s3; s3»,
    "47\n47\n";
shows Q«my $z207 = 3; sub s3 { module M207 { multi f(Int $a) { $z207 = 47; my &c = sub { $z207 }; say c() }; f(1); our $z207 = 1 } }; s3; s3»,
    "47\n47\n";
shows Q«module M208 { our $z208 = "ab"; our sub f208 { $z208 ~~ s/a/x/; say $z208 } }; M208::f208(); say $M208::z208»,
    "xb\nxb\n";
shows Q«class C6209 { my $z209 = 36; if 1 { our $z209 = 21; our sub g8209 { $z209 ~~ s/1/9/; $z209 } } }; say C6209::g8209()»,
    "29\n";
shows Q«module C6211 { my $z211 = 36; our $y211; if 1 { our $z211 = 21; our sub g8211 { $z211 .= succ; $z211++; $z211 += 1; $z211 ~= 1; $z211 } } }; say C6211::g8211()»,
    "241\n";
shows Q«module C6212 { my $z212 = 36; our $y212; if 1 { our $z212 = 21; our sub g8212 { ($z212, my $y212) = 1, 2; $z212 } } }; say C6212::g8212()»,
    "1\n";
shows Q«class C6213 { my $z213 = 36; if 1 { our $z213 = 21; our sub g8213 { $z213 = 29; sub dd($p = $z213) { $p }; say dd() } } }; C6213::g8213()»,
    "29\n";
shows Q«class C6214 { my $z214 = 36; if 1 { our $z214 = 21; our sub g8214 { $z214 = 29; sub dd() { $z214 }; say dd() } } }; C6214::g8214()»,
    "29\n";
shows Q«class C6215 { my $z215 = 36; if 1 { our $z215 = 21; our sub g8215 { $z215 ~~ s/1/9/; sub dd() { $z215 }; say dd() } } }; C6215::g8215()»,
    "29\n";
shows Q«class C6216 { my $z216 = 36; if 1 { our $z216 = 21; our sub g8216 { $z216 ~~ s/1/9/; sub dd($p = $z216) { $p }; say dd() } } }; C6216::g8216()»,
    "29\n";
shows Q«class C6217 { my $z217 = 36; if 1 { our $z217 = 21; our sub g8217 { $z217 ~~ s/1/9/; say $z217 } } }; C6217::g8217()»,
    "29\n";
shows Q«class C6218 { our $z218 = 21; our sub g8218 { $z218 ~~ s/1/9/; sub dd($p = $z218) { $p }; say dd() } }; C6218::g8218()»,
    "29\n";
shows Q«class C6219 { our $z219 = 21; our sub g8219 { $z219 ~~ s/1/9/; my &c = { $z219 }; say c() } }; C6219::g8219()»,
    "29\n";
shows Q«class C6220 { our $z220 = 21; our sub g8220 { $z220 ~~ s/1/9/; my &c = { $z220 ~~ s/2/7/ }; c(); say $z220 } }; C6220::g8220()»,
    "79\n";
shows Q«class C6221 { our $z221 = 21; our sub g8221 { my &c = { $z221 ~~ s/2/7/; $z221++ }; c(); c(); say $z221 } }; C6221::g8221(); say $C6221::z221»,
    "78\n78\n";
shows Q«sub s1 { my $z222 = []; class C6222 { my $z222 = 36; if 1 { our $z222 = 21; our sub g8222 { $z222 ~~ s/1/9/; say $z222 } } } }; s1; C6222::g8222()»,
    "29\n";
shows Q«sub s1 { my $z223 = []; class C6223 { my $z223 = 36; if 1 { our $z223 = 21; our sub g8223 { $z223 = 29; say $z223 } } } }; s1; C6223::g8223()»,
    "29\n";
shows Q«sub s1 { my $z224 = 5; class C6224 { my $z224 = 36; if 1 { our $z224 = 21; our sub g8224 { $z224 ~~ s/1/9/; say $z224 } } } }; s1; C6224::g8224()»,
    "29\n";
shows Q«sub s1 { class C6225 { my $z225 = 36; if 1 { our $z225 = 21; our sub g8225 { $z225 ~~ s/1/9/; say $z225 } } } }; s1; C6225::g8225()»,
    "29\n";
shows Q«sub s1 { my $z226 = 5; class C6226 { our $z226 = 21; our sub g8226 { $z226 ~~ s/1/9/; say $z226 } } }; s1; C6226::g8226()»,
    "29\n";
shows Q«sub s1 { my $z = 5; class C6227 { my $z = 21; our sub g8227 { $z ~~ s/1/9/; say $z } } }; s1; C6227::g8227()»,
    "29\n";
shows Q«sub s1 { my $z228 = 5; class C6228 { my $z228 = 36; if 1 { our $z228 = 21; our sub g8228 { sub dd($p = $z228) { $p }; say dd() } } } }; s1; C6228::g8228()»,
    "21\n";
shows Q«sub s1 { my $z229 = 5; class C6229 { my $z229 = 36; if 1 { our $z229 = 21; our sub g8229 { $z229 = 29; sub dd($p = $z229) { $p }; say dd() } } } }; s1; C6229::g8229()»,
    "29\n";
shows Q«our $z232 = 3; module B232 { constant $z232 = 20; { our sub f232 { ({ $z232 = 9 })(); $z232 } } }; try { say B232::f232 }; say $!.^name»,
    "X::AdHoc\n";
shows Q«our $z233 = 3; module B233 { constant $z233 = 20; { my $z233 = 4; our sub f233 { ({ $z233 = 9 })(); $z233 } } }; try { say B233::f233 }; say $!.^name»,
    "9\nNil\n";
shows Q«module A238 { our $z238 = 7; my $z238 = 11; our &f0238 = sub { $z238 } }; sub caller { say A238::f0238 }; caller»,
    "11\n";
shows Q«my $z = 11; module { { multi h7($a) { say (gather { take $z }) }; h7(1); my $z } }»,
    "((Any))\n";
shows Q«my $z = 11; module { { multi h7($a) { say (gather { take $z }) }; h7(1); my $z = 5 } }»,
    "((Any))\n";
shows Q«my $z = 11; module { { sub h7($a) { say (gather { take $z }) }; h7(1); my $z = 5 } }»,
    "((Any))\n";
shows Q«my $z = 11; module { { sub h7($a) { say (gather { take $z }) }; my $z = 5; h7(1) } }»,
    "(5)\n";
shows Q«module A248 { our sub g0248 { $z }; constant $z = 10; with 5 -> $z { } }; say A248::g0248»,
    "ERR Variable '\$z' is not declared. Perhaps you forgot a 'sub' if this was";
shows Q«module A249 { our sub g0249 { $z }; constant $z = 10; for 5 -> $z { } }; say A249::g0249»,
    "ERR Variable '\$z' is not declared. Perhaps you forgot a 'sub' if this was";
shows Q«my $z = 3; class A256 { constant $z = 10; repeat { method f0 { $z++ } } while 0 }; try { say A256.f0 }; say $!.^name»,
    "X::Multi::NoMatch\n";
shows Q«my $z = 3; class A257 { constant $z = 10; { method f0 { $z++ } } }; try { say A257.f0 }; say $!.^name»,
    "X::Multi::NoMatch\n";
shows Q«module M1260 { class { { my $z = 5; our sub g5260 { say "L{ do { my $z = 77; my $w = $z; $w } }$z" } } }; sub s9 { my $z = 4; our sub g13260 { my &c = { $z }; { temp $z = 50 }; say c() } }; s9 }; M1260::g13260»,
    "4\n";
shows Q«module M1261 { sub s9 { my $z = 4; our sub g13261 { my &c = { $z }; { temp $z = 50 }; say c() } }; s9 }; M1261::g13261»,
    "4\n";
shows Q«my $z = 11; module { { sub h7 { say (gather { take $z }) }; my $z = 5; h7() } }»,
    "(5)\n";
shows Q«my $z = 11; module A263 { { sub h7 { say (gather { take $z }) }; my $z = 5; h7() } }»,
    "(5)\n";
shows Q«my $z = 11; { { sub h7 { say (gather { take $z }) }; my $z = 5; h7() } }»,
    "(5)\n";
shows Q«my $z = 11; module A265 { { my $z = 5; sub h7 { say (gather { take $z }) }; h7() } }»,
    "(5)\n";
shows Q«my $z = 11; module A266 { { sub h7 { my &c = { $z }; say c() }; my $z = 5; h7() } }»,
    "5\n";
shows Q«my $z = 11; module A267 { { sub h7 { say (1,).map({ $z }) }; my $z = 5; h7() } }»,
    "(5)\n";
shows Q«module M1268 { class { { my $z = 5; our sub g5268 { $z } } }; sub s9 { my $z = 4; our sub g13268 { my &c = { $z }; { temp $z = 50 }; say c(); say $z } }; s9 }; M1268::g13268»,
    "4\n4\n";
shows Q«module M1269 { class { { my $z = 5; our sub g5269 { $z } } }; our sub g13269 { my $z = 4; my &c = { $z }; { temp $z = 50 }; say c(); say $z } }; M1269::g13269»,
    "4\n4\n";
shows Q«module M1270 { class { { my $z = 5; our sub g5270 { $z } } }; sub s9 { my $z = 4; our sub g13270 { { temp $z = 50 }; say $z } }; s9 }; M1270::g13270»,
    "4\n";
shows Q«module M1271 { sub s9 { my $z = 4; our sub g13271 { { temp $z = 50 }; say $z } }; s9 }; M1271::g13271»,
    "4\n";
shows Q«module M1272 { { my $z = 4; our sub g13272 { { temp $z = 50 }; say $z } } }; M1272::g13272»,
    "4\n";
shows Q«{ my $z = 4; our sub g13273 { { temp $z = 50 }; say $z } }; g13273»,
    "ERR Undeclared routine:";
shows Q«{ my $z = 4; our sub g13274 { { temp $z = 50 }; my &c = { $z }; say c() } }; g13274»,
    "ERR Undeclared routine:";
shows Q«{ my $z = 4; our sub g13275 { my &c = { $z }; { temp $z = 50; say c() }; say c() } }; g13275»,
    "ERR Undeclared routine:";
shows Q«module B276 { constant $z = 20; { our sub f276 { $z ~= "x"; $z } } }; try { B276::f276 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to an immutable value\n";
shows Q«module B277 { constant $z = 20; our sub f277 { $z ~= "x"; $z } }; try { B277::f277 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to an immutable value\n";
shows Q«module B278 { constant $z = 20; { our sub f278 { $z = 3 } } }; try { B278::f278 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to an immutable value\n";
shows Q«module B279 { constant $z = 20; { our sub f279 { $z += 3 } } }; try { B279::f279 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to an immutable value\n";
shows Q«module B280 { constant $z = 20; { sub f { $z ~= "x" }; try { f }; say $!.^name; say $!.message } }»,
    "X::AdHoc\nCannot assign to an immutable value\n";
shows Q«my $z = 3; module B282 { constant $z = 20; { our sub f282 { $z = 9 } } }; try { B282::f282 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to an immutable value\n";
shows Q«my $z = 3; module B284 { constant $z = 20; { our sub f284 { $z++ } } }; try { B284::f284 }; say $!.^name; say $!.message»,
    "X::Multi::NoMatch\nCannot resolve caller postfix:<++>(Int:D); the following candidates\nmatch the type but require mutable arguments:\n    (Mu:D \$a is rw)\n    (Int:D \$a is rw --> Int:D)\n    (int \$a is rw --> int)\n    (uint \$a is rw --> uint)\n    (num \$a is rw --> num)\n\nThe following do not match for other reasons:\n    (Bool:D \$a is rw)\n    (Bool:U \$a is rw --> Bool::False)\n    (Mu:U \$a is rw)\n    (Num:D \$a is rw)\n    (Num:U \$a is rw --> 0e0)\n";
shows Q«my $z = 3; module B285 { constant $z = 20; { our sub f285 { ({ $z = 9 })() } } }; try { B285::f285 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to an immutable value\n";
shows Q«module B289 { for 5 -> $z { our sub f289 { ({ $z = 9 })() } } }; try { B289::f289 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to a readonly variable or a value\n";
shows Q«module B290 { my $z = 20; for 5 -> $z { our sub f290 { ({ $z = 9 })() } } }; try { B290::f290 }; say $!.^name; say $!.message»,
    "X::AdHoc\nCannot assign to a readonly variable or a value\n";
shows Q«module B291 { my $z = 20; for 5 -> $z { our sub f291 { ({ $z })() } } }; say B291::f291»,
    "5\n";
shows Q«module B292 { constant $z = 20; { my $z = 5; our sub f292 { ({ $z })() } } }; say B292::f292»,
    "5\n";
shows Q«module B293 { constant $z = 20; if 5 -> $z { our sub f293 { ({ $z })() } } }; say B293::f293»,
    "5\n";
shows Q«module B295 { my @s; for 5, 6 -> $z { our sub f295 { $z }; @s.push: &f295 }; say @s.map({ $_() }) }; say B295::f295»,
    "(5 6)\n6\n";
shows Q«constant $z = 3; module N { for 1 { class C { my $z = 7; our sub g { say (-> { $z })() } } } }; N::C::g()»,
    "7\n";
shows Q«constant $z = 3; { my $z = 35 }; for 1 { class C { my $z = 7; our sub g { say (-> { $z })() } } }; C::g()»,
    "7\n";
shows Q«module M900 { my $w = 1; class C900 { my $z = 7; our sub g900 { my &c = { $z++ }; c(); $z } } }; say M900::C900::g900(), M900::C900::g900()»,
    "89\n";
shows Q«my $z = 3; { class C901 { my $z = 18; multi h901($a) { say (-> { $z })(); $z = 4 }; h901(1); say $z } }; { our $z }»,
    "18\n4\n";
shows Q«my $z = 3; { class { my $z = 18; multi h902($a) { say (-> { $z })(); $z = 4 }; h902(1); say $z } }; { our $z }»,
    "18\n4\n";
shows Q«{ my %z = (a => 11); class C911 { our sub g911 { %z<a>.say } } }; C911::g911()»,
    "11\n";
shows Q«{ my @z = 1, 2; class C912 { our sub g912 { @z.push(3); say @z } } }; C912::g912(); C912::g912()»,
    "[1 2 3]\n[1 2 3 3]\n";
shows Q«my %z = a => 3; { my %z = (a => 11); class C913 { our sub g913 { %z<a>.say } } }; { my %z = a => 5; C913::g913() }»,
    "11\n";
shows Q«my @z = 7; sub t { my @z = 1, 2; class C914 { our sub g914 { say @z } }; C914::g914() }; t; t»,
    "[1 2]\n[1 2]\n";
shows Q«my $z = 7; sub t { my $z = 1; class C915 { our sub g915 { say $z } }; C915::g915() }; t; t»,
    "1\n1\n";
shows Q«my $z = 3; module M916 { our $z = 38; if 1 { our sub g916 { my $q = do { my $z = 77; $z }; say $q; say $z } } }; M916::g916()»,
    "77\n38\n";
shows Q«my $z = 3; module M917 { my $z = 12; our module N917 { our $z = 38; if 1 { our sub g917 { my $q = do { my $z = 77; $z }; say $q; say $z } } } }; M917::N917::g917()»,
    "77\n38\n";
