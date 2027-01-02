use Test;
use MONKEY-SEE-NO-EVAL;

# What a name means in a closure, an EVAL or a look-up by a run-time name, when a nearer block declares it again: an assigned or bound variable, and a code variable beside a routine (#26073, #26024).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 74;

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

shows Q«class Q1 { our $n = 1; our sub f { loop { my $n = 60; (1,).map({ "$n" }).eager; last }; (1,).map({ ($n = 6) + 1 }).eager; $n + 1 }; our sub r { $n.raku } }; my $n = 30; say Q1::f()»,
    "7\n";
shows Q«class Q2 { our $n = 1; our sub f { { my $n = 60; (1,).map({ "$n" }).eager }; (1,).map({ ($n = 6) + 1 }).eager; $n + 1 }; our sub r { $n.raku } }; my $n = 30; say Q2::f()»,
    "7\n";
shows Q«module Q3 { our $n = 1; our sub f { { my $n = 60; (1,).map({ "$n" }).eager }; (1,).map({ ($n = 6) + 1 }).eager; $n + 1 }; our sub r { $n.raku } }; my $n = 30; say Q3::f()»,
    "7\n";
shows Q«module Q4 { our $n = 1; our sub h(&c) { c() }; our sub f { { my $n = 60; (1,).map({ "$n" }).eager }; h({ my $y = ($n = 6) }); $n + 1 }; our sub r { $n.raku } }; my $n = 30; say Q4::f()»,
    "7\n";
shows Q«my $n = 1; our sub f5 { { my $n = 60; (1,).map({ $n }).eager }; (1,).map({ $n := 4 }).eager; $n }; say f5()»,
    "4\n";
shows Q«my $n = 1; our sub f6 { { my $n = 60; (1,).map({ $n }).eager }; (1,).map({ $n := 4 }).eager; $n }; say f6(); say $n»,
    "4\n4\n";
shows Q«my $n = 1; sub f { { my $n = 60; (1,).map({ $n }).eager }; (1,).map({ $n := 4 }).eager; $n }; say f(); say $n»,
    "4\n4\n";
shows Q«my $n = 1; sub h(&c) { c() }; sub f { { my $n = 60; (1,).map({ $n }).eager }; h({ $n := 4 }); $n }; say f(); say $n»,
    "4\n4\n";
shows Q«my @n = 1; sub f { { my @n = 60; (1,).map({ +@n }).eager }; (1,).map({ @n := [4, 5] }).eager; @n }; say f(); say @n»,
    "[4 5]\n[4 5]\n";
shows Q«my $n = 1; sub h(&c) { c() }; sub f { { my $n = 60; (1,).map({ $n }).eager }; my $y = 3; h({ $n := $y }); $y = 9; $n }; say f(); say $n»,
    "9\n9\n";
shows Q«my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; EVAL("1"); my $c = { EVAL(Q｢q(3)｣) }; say $c() }»,
    "a3\n";
shows Q«my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; EVAL("1"); my $c = { ::("&q")(8) }; say $c() }»,
    "a8\n";
shows Q«my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; my $c = { EVAL(Q｢q(3)｣) }; say $c() }»,
    "a3\n";
shows Q«my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; say EVAL(Q｢q(3)｣); say ::("&q")(8); say &q(7); say q(7) }»,
    "a3\na8\na7\na7\n";
shows Q«my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; my $c = { &q(7) }; say $c() }»,
    "a7\n";
shows Q«my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; say (1,).map({ EVAL(Q｢q(3)｣) }); say (1,).map({ ::("&q")(3) }) }; say q(1)»,
    "(a3)\n(a3)\ntv1\n";
shows Q«sub h(&c) { my sub q($x) { "h$x" }; c() }; h({ my multi q(Int $x) { "bi$x" }; EVAL("1"); -> $p { say ::("&q")(8) }(1) })»,
    "bi8\n";
shows Q«sub h(&c) { my sub q($x) { "h$x" }; c() }; h({ my multi q(Int $x) { "bi$x" }; -> $p { say ::("&q")(8) }(1) })»,
    "bi8\n";
shows Q«module Q19 { our $n = 1; our sub f { { my $n = 60; (1,).map({ "$n" }).eager }; (1,).map({ ($n = 6) + 1 }).eager; $n + 1 }; our sub r { $n.raku } }; my $n = 30; say Q19::f(); say $n; say $Q19::n»,
    "7\n30\n6\n";
shows Q«module Q20 { our $n = 1; our sub f { { my $n = 60; my &k = { "$n" }; k() }; my &j = { ($n = 6) + 1 }; j(); $n + 1 }; our sub r { $n.raku } }; my $n = 30; say Q20::f()»,
    "7\n";
shows Q«my $n = 1; sub f { my &k; { my $n = 60; &k = { $n } }; (1,).map({ $n := 4 }).eager; say k(); $n }; say f(); say $n»,
    "60\n4\n4\n";
shows Q«my $n = 1; sub f { my &k; { my $n = 60; &k = { $n } }; my &j = { $n := 4; say $n; 1 }; j(); say k(); $n }; say f(); say $n»,
    "4\n60\n4\n4\n";
shows Q«my $n = 1; sub f { { my $n = 60 }; my &j = { $n := 4; 1 }; j(); $n }; say f(); say $n»,
    "4\n4\n";
shows Q«my $n = 1; sub f { { my $n = 60; my &k = { $n } }; my &j = { $n := 4; 1 }; j(); $n }; say f(); say $n»,
    "4\n4\n";
shows Q«my $s = "&q"; my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; EVAL("1"); my $c = { ::($s)(8) }; say $c() }»,
    "a8\n";
shows Q«my $s = "&q"; my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; my $c = { ::($s)(8) }; say $c() }»,
    "a8\n";
shows Q«my $s = "q"; my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; EVAL("1"); my $c = { &::($s)(8) }; say $c() }»,
    "a8\n";
shows Q«my $s = "q"; my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; EVAL("1"); my $c = { &::("q")(8) }; say $c() }»,
    "a8\n";
shows Q«my $s = "q"; my &q = -> $x { "tv$x" }; { my sub q($x) { "a$x" }; say &::("q")(8); say &::($s)(8); say ::("&$s")(8) }»,
    "a8\na8\na8\n";
shows Q«sub h(&c) { my sub q($x) { "h$x" }; c() }; my $s = "&q"; h({ my multi q(Int $x) { "bi$x" }; EVAL("1"); -> $p { say ::($s)(8) }(1) })»,
    "bi8\n";
shows Q«sub h(&c) { my sub q($x) { "h$x" }; c() }; my $s = "&q"; h({ my multi q(Int $x) { "bi$x" }; -> $p { say ::($s)(8) }(1) })»,
    "bi8\n";
shows Q«my &q = -> $x { "tv$x" }; sub g { my sub q($x) { "a$x" }; my $s = "&q"; my $c = { ::($s)(4) }; say ::("&q")(3); say ::($s)(2); $c() }; say g()»,
    "a3\na2\na4\n";
shows Q«my &q = -> $x { "tv$x" }; { my multi q(Int $x) { "a$x" }; say q(1); say &q(2); say ::("&q")(8); my $c = { ::("&q")(4) ~ &q(5) ~ q(6) ~ EVAL(Q｢q(3)｣) }; say $c() }»,
    "a1\na2\na8\na4a5a6a3\n";
shows Q«my &q = -> $x { "tv$x" }; { { my sub q($x) { "a$x" }; my $c = { { ::("&q")(4) ~ &q(5) ~ q(6) ~ EVAL(Q｢q(3)｣) }() }; say $c() }; say ::("&q")(1); say &q(1); say EVAL(Q｢q(3)｣) }»,
    "a4a5a6a3\ntv1\ntv1\ntv3\n";
shows Q«my $s = "&q"; sub h(&c) { my sub q($x) { "h$x" }; c() }; my &q = -> $x { "t$x" }; sub g { sub q($x) { "a$x" }; say EVAL(Q｢&q(2)｣); say &::("q")(1); }; g(); g(); say EVAL(Q｢q(3)｣) ~ ::($s)(2)»,
    "a2\na1\na2\na1\nt3t2\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my &q = -> $x { "t$x" }; class C36 { method g { my multi q(Int $x) { "a$x" }; say h({ &::("q")(2) }); } }; C36.g; C36.g; say ::("&q")(2) ~ EVAL(Q｢::("&q")(3)｣)»,
    "a2\na2\nt2t3\n";
shows Q«my $s = "&q"; sub h(&c) { my sub q($x) { "h$x" }; c() };  class C37 { method g { my &q = -> $x { "a$x" }; EVAL("1"); my $c0 = { q(2) }; say $c0(); { my sub q($x) { "ai$x" }; for 1,2 { say &::("q")(1) ~ ::($s)(2) }; }(); say EVAL(Q｢q(3)｣); } }; C37.g; C37.g»,
    "a2\nai1ai2\nai1ai2\na3\na2\nai1ai2\nai1ai2\na3\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my sub q($x) { "t$x" }; { my sub q($x) { "a$x" }; EVAL("1"); for 1,2 { say ::($s)(3) }; { my sub q($x) { "ai$x" }; EVAL("1"); for 1,2 { say ::($s)(2) }; if 1 { my &q = -> $x { "aii$x" }; say EVAL(Q｢q(1)｣) ~ q(3); for 1,2 { say ::("&q")(2) ~ &q(1) }; if 1 { my multi q(Int $x) { "aiii$x" }; EVAL("1"); say h(-> { my $z = ::("&q")(1) ~ ::($s)(2); $z }); }; }; }(); }; say &q(3) ~ q(2)»,
    "a3\na3\nai2\nai2\naii1aii3\naii2aii1\naii2aii1\naiii1aiii2\nt3t2\n";
shows Q«my $s = "&q"; sub h(&c) { my sub q($x) { "h$x" }; c() }; my &q = -> $x { "t$x" }; class C39 { method g { sub q($x) { "a$x" }; EVAL("1"); say h({ &q(1) ~ q(1) }); say &::("q")(3); } }; C39.g; C39.g; say EVAL(Q｢q(1)｣)»,
    "a1a1\na3\na1a1\na3\nt1\n";
shows Q«my $s = "&q"; sub h(&c) { my sub q($x) { "h$x" }; c() }; my sub q($x) { "t$x" }; module M40 { our sub g { my &q = -> $x { "a$x" }; EVAL("1"); say (1,).map({ &q(1) }); { my multi q(Int $x) { "ai$x" }; say EVAL(Q｢q(3)｣) ~ q(1); say (1,).map({ EVAL(Q｢q(3)｣) }); h({  say &::("q")(1) ~ &::("q")(2); say h(-> { my $z = &::("q")(3); $z }); h({ my sub q($x) { "aiii$x" }; say ::($s)(3); my $c3 = { ::($s)(1) ~ EVAL(Q｢::("&q")(2)｣) }; say $c3();; 1 });; say EVAL(Q｢q(2)｣) ~ EVAL(Q｢::("&q")(3)｣);; 1 });; say ::($s)(3); }; } }; M40::g(); say &q(2)»,
    "(a1)\nai3ai1\n(ai3)\nai1ai2\nai3\naiii3\naiii1aiii2\nai2ai3\nai3\nt2\n";
shows Q«my $s = "&q"; sub h(&c) { my sub q($x) { "h$x" }; c() };  { my &q = -> $x { "a$x" }; my $c0 = { q(1) }; say $c0(); { my sub q($x) { "ai$x" }; my $c1 = { ::($s)(3) }; say $c1(); for 1,2 { my sub q($x) { "aii$x" }; my $c2 = { ::("&q")(2) ~ &q(3) }; say $c2(); h({  EVAL("1"); say (1,).map({ EVAL(Q｢&q(2)｣) ~ q(2) }); say ::("&q")(2);; 1 });; }; }; say ::("&q")(3) ~ ::("&q")(1); }»,
    "a1\nai3\naii2aii3\n(aii2aii2)\naii2\naii2aii3\n(aii2aii2)\naii2\na3a1\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my &q = -> $x { "t$x" }; { my multi q(Int $x) { "a$x" }; say h({ EVAL(Q｢q(3)｣) }); say &q(2) ~ &q(2); }; say EVAL(Q｢&q(3)｣) ~ &q(1)»,
    "a3\na2a2\nt3t1\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my &q = -> $x { "t$x" }; module M43 { our sub g { my sub q($x) { "a$x" }; EVAL("1"); my $c0 = { &q(1) }; say $c0(); if 1 { my sub q($x) { "ai$x" }; EVAL("1"); my $c1 = { ::("&q")(3) ~ &q(3) }; say $c1(); say ::($s)(1) ~ EVAL(Q｢&q(2)｣); }; say EVAL(Q｢q(2)｣); } }; M43::g(); say ::($s)(2)»,
    "a1\nai3ai3\nai1ai2\na2\nt2\n";
shows Q«my $s = "&q"; sub h(&c) { my sub q($x) { "h$x" }; c() }; my &q = -> $x { "t$x" }; class C44 { method g { sub q($x) { "a$x" }; say h(-> { my $z = &::("q")(2); $z }); } }; C44.g; C44.g; say q(1) ~ &::("q")(1)»,
    "a2\na2\nt1t1\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my &q = -> $x { "t$x" }; { my sub q($x) { "a$x" }; say h(-> { my $z = &::("q")(3); $z }); }; say &::("q")(3)»,
    "a3\nt3\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my sub q($x) { "t$x" }; { sub q($x) { "a$x" }; EVAL("1"); say h({ ::("&q")(2) ~ ::($s)(1) }); }; say ::($s)(1)»,
    "a2a1\nt1\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my &q = -> $x { "t$x" }; module M47 { our sub g { my sub q($x) { "a$x" }; EVAL("1"); say h({ EVAL(Q｢::("&q")(2)｣) ~ ::($s)(3) }); } }; M47::g(); say EVAL(Q｢q(1)｣)»,
    "a2a3\nt1\n";
shows Q«my $s = "&q"; sub h(&c) { my sub q($x) { "h$x" }; c() }; sub q($x) { "t$x" }; sub g { my &q = -> $x { "a$x" }; EVAL("1"); say h({ EVAL(Q｢&q(3)｣) }); if 1 { my sub q($x) { "ai$x" }; say EVAL(Q｢::("&q")(2)｣) ~ ::($s)(3); my $c1 = { EVAL(Q｢::("&q")(2)｣) }; say $c1(); }; }; g(); g(); say ::($s)(1) ~ ::($s)(3)»,
    "a3\nai2ai3\nai2\na3\nai2ai3\nai2\nt1t3\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; sub q($x) { "t$x" }; { my &q = -> $x { "a$x" }; say &q(2); say h({ q(1) }); for 1,2 { sub q($x) { "ai$x" }; say ::("&q")(2) ~ ::($s)(3); say h({ &q(2) ~ q(1) }); say &::("q")(1) ~ ::("&q")(3); }; say ::("&q")(3) ~ ::($s)(1); }; say &::("q")(3)»,
    "a2\na1\nai2ai3\nai2ai1\nai1ai3\nai2ai3\nai2ai1\nai1ai3\na3a1\nt3\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; sub q($x) { "t$x" }; sub g { my &q = -> $x { "a$x" }; say EVAL(Q｢::("&q")(3)｣) ~ &q(2); for 1,2 { say &q(2) ~ &q(3) }; { my sub q($x) { "ai$x" }; EVAL("1"); say h({ EVAL(Q｢::("&q")(3)｣) ~ EVAL(Q｢q(2)｣) }); { sub q($x) { "aii$x" }; say &::("q")(2); for 1,2 { say &::("q")(3) ~ EVAL(Q｢&q(1)｣) }; { my sub q($x) { "aiii$x" }; say q(2) ~ EVAL(Q｢&q(2)｣); for 1,2 { say ::($s)(1) ~ &::("q")(1) }; }(); say q(3); }(); }; say EVAL(Q｢&q(3)｣) ~ EVAL(Q｢&q(3)｣); }; g(); g(); say EVAL(Q｢::("&q")(3)｣)»,
    "a3a2\na2a3\na2a3\nai3ai2\naii2\naii3aii1\naii3aii1\naiii2aiii2\naiii1aiii1\naiii1aiii1\naii3\na3a3\na3a2\na2a3\na2a3\nai3ai2\naii2\naii3aii1\naii3aii1\naiii2aiii2\naiii1aiii1\naiii1aiii1\naii3\na3a3\nt3\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my &q = -> $x { "t$x" }; sub g { my multi q(Int $x) { "a$x" }; say q(2); say h(-> { my $z = EVAL(Q｢::("&q")(1)｣); $z }); h({ my sub q($x) { "ai$x" }; EVAL("1"); my $c1 = { ::("&q")(1) }; say $c1();; 1 });; }; g(); g(); say EVAL(Q｢::("&q")(1)｣)»,
    "a2\na1\nai1\na2\na1\nai1\nt1\n";
shows Q«my $s = "&q"; sub h(&c) { c() }; my sub q($x) { "t$x" }; module M52 { our sub g { my sub q($x) { "a$x" }; say q(2) ~ ::($s)(3); my $c0 = { EVAL(Q｢::("&q")(3)｣) }; say $c0(); h({ my sub q($x) { "ai$x" }; say ::("&q")(3); my $c1 = { EVAL(Q｢::("&q")(1)｣) ~ ::($s)(2) }; say $c1(); if 1 { my &q = -> $x { "aii$x" }; EVAL("1"); say h({ EVAL(Q｢::("&q")(2)｣) ~ q(1) }); h({ my sub q($x) { "aiii$x" }; say &::("q")(2); for 1,2 { say &::("q")(1) }; say EVAL(Q｢q(2)｣);; 1 });; say ::("&q")(1) ~ EVAL(Q｢::("&q")(1)｣); }; say &q(2) ~ EVAL(Q｢::("&q")(2)｣);; 1 });; say EVAL(Q｢::("&q")(1)｣) ~ EVAL(Q｢&q(1)｣); } }; M52::g(); say &::("q")(3)»,
    "a2a3\na3\nai3\nai1ai2\naii2aii1\naiii2\naiii1\naiii1\naiii2\naii1aii1\nai2ai2\na1a1\nt3\n";
shows Q«role C53 { my $n = 93; sub h1 { { my $n = 42; EVAL "1" }; say $n }; method f() { my $n = 78; h1() } }; C53.f»,
    "93\n";
shows Q«role C54 { my $n = 93; sub h1 { { my $n = 42; EVAL "1"; (1, 2).map({ $n := 78 }).eager }; say $n }; method f() { my $n = 78; my $c = { $n++ }; $c(); h1() } }; C54.f»,
    "93\n";
shows Q«role C55 { my $n = 93; sub h1 { { my $n = 42; EVAL "1" }; say $n }; method f() { my $n = 78; h1() } }; class D55 does C55 { }; D55.f»,
    "93\n";
shows Q«role C56 { my $n = 93; sub h1 { { my $n = 42; EVAL "1" }; say $n; $n++; say $n }; method f() { my $n = 78; h1(); h1() } }; C56.f»,
    "93\n94\n94\n95\n";
shows Q«role C57 { my $n = 93; sub h1 { { my $n = 42; EVAL "1" }; my $c = { say $n }; $c() }; method f() { my $n = 78; h1() } }; C57.f»,
    "93\n";
shows Q«role C58 { my $n = 93; sub h1 { { my $n = 42; $n++ }; EVAL q[say $n] }; method f() { my $n = 78; h1() } }; C58.f»,
    "93\n";
shows Q«role C59 { my $n = 93; sub h1 { { my $n = 42; EVAL "1" }; say $n }; method f() { my $n = 78; EVAL "1"; h1() } }; C59.f»,
    "93\n";
shows Q«my $n = 5; role C60 { my $n = 93; sub h1 { { my $n = 42; EVAL "1" }; say $n }; method f() { my $n = 78; h1() } }; C60.f»,
    "93\n";
shows Q«module Y61 { our $v = 1; class Cb { method m { { my $v = 50; EVAL Q｢$v .= succ｣; $v .= succ } } }; our sub run { Cb.m; $v } }; say Y61::run(); say Y61::run()»,
    "1\n1\n";
shows Q«module Y62 { our $v = 1; class Cb { method m { { my $v = 50; EVAL Q｢$v++｣; $v++; say $v } } }; our sub run { Cb.m; $v } }; say Y62::run(); say Y62::run()»,
    "52\n1\n52\n1\n";
shows Q«module Y63 { our $v = 1; class Cb { method m { { my $v = 50; "x" ~~ /x { $v .= succ }/; $v .= succ; say $v } } }; our sub run { Cb.m; $v } }; say Y63::run(); say Y63::run()»,
    "52\n1\n52\n1\n";
shows Q«module Y64 { our $v = 1; class Cb { our sub m { { my $v = 50; EVAL Q｢$v++｣; $v++; say $v } } }; our sub run { Cb::m; $v } }; say Y64::run(); say Y64::run()»,
    "52\n1\n52\n1\n";
shows Q«my $n = 7; sub ou { my $n = 19; sub h1 { { my $n = 80; "x" ~~ m/x { $n = 85 }/; }; say $n }; h1() }; ou(); say $n»,
    "19\n7\n";
shows Q«my $n = 7; sub ou { my $n = 19; sub h1 { { my $n = 80; my token t { x { $n = 85 } }; "x" ~~ /<t>/; say $n }; say $n }; h1() }; ou(); say $n»,
    "85\n19\n7\n";
shows Q«my $n = 7; sub ou { my $n = 19; sub h1 { { my $n = 80; (1,2).map({ EVAL Q｢$n = 30｣ }).eager; say $n }; say $n }; h1() }; ou(); say $n»,
    "30\n19\n7\n";
shows Q«my %n = k => 1; sub ou { my %n = k => 2; sub h1 { { my %n = k => 3; "x" ~~ m/x { %n<k>:delete }/; say %n.raku }; say %n.raku }; h1() }; ou(); say %n.raku»,
    "\{}\n\{:k(2)}\n\{:k(1)}\n";
shows Q«module P69 { our $n = 1; our sub hof69(&c) is export { c() }; our sub f69 is export { my sub g { { my $n = 50; (1,).map: { hof69({ ++$n }); 1 } }; "$n" }; g() } }; import P69; say f69(); say $P69::n»,
    "1\n1\n";
shows Q«module P70 { our Int $n = 1; our sub hof70(&c) is export { c() }; our sub f70 is export { my sub g { { my $n = "a"; (1,).map: { hof70({ $n ~= "b" }); 1 } }; "$n" }; g() } }; import P70; say f70(); say $P70::n»,
    "1\n1\n";
shows Q«role C71 { my $n = 67; sub h1 { { my $n = 79; EVAL Q｢$n｣ }; say $n }; method f { h1() } }; C71.f»,
    "67\n";
shows Q«role C72 { my $n = 67; sub h1 { { my $n = 79; EVAL Q｢1｣; $n += 13 }; say $n }; method f { h1() } }; C72.f»,
    "67\n";
shows Q«role C73 { my $n = 67; sub h1 { { my $n = 79; EVAL Q｢$n｣ }; say $n }; method f { h1() } }; class D73 does C73 { }; D73.f; D73.new.f»,
    "67\n67\n";
shows Q«role C74 { my $n = 67; sub h1 { if 1 { my $n = 79; "x" ~~ /x { $n++ }/ }; say $n }; method f { h1() } }; C74.f»,
    "67\n";
