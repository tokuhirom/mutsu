use Test;

# A closure, a nested sub, a method or a default means the routine that is
# visible where it is written. One of the same name in a block that has ended,
# or in the block that the call comes from, is another routine (#26024).

plan 58;

# Each case is a program of its own: the routines are the unit's.
sub says($code, $expected) {
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close).words.join(' '), $expected, $code;
}

says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; my sub g2 { (1,).map({ q1() }).join }; say g2() }; w(); w()｣,
    'o o';
says ｢sub q1 { "o" }; { { my sub q1 { "i" }; q1() }; my sub g2 { (1,).map({ q1() }).join }; say g2() }｣,
    'o';
says ｢sub q1 { "o" }; { { my sub q1 { "i" }; q1() }; my sub g2 { { q1() }() }; say g2() }｣,
    'o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; my sub g2 { q1() }; say g2() }; w(); w()｣,
    'o o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; my &c = { (1,).map({ q1() }).join }; say c() }; w(); w()｣,
    'o o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; class K { has $.a = (1, 2).map({ q1() }).join }; say K.new.a }; w(); w()｣,
    'oo oo';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; class K { has $.a = { q1() } }; say K.new.a.() }; w(); w()｣,
    'o o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; class K { has $.a = q1() }; say K.new.a }; w(); w()｣,
    'o o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; class K { method m { { q1() }() } }; say K.new.m }; w(); w()｣,
    'o o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; my $c = -> $x = q1() { $x }; say $c() }; w(); w()｣,
    'o o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; say "ab".subst(/./, { q1() }); say (gather take q1()).join }; w(); w()｣,
    'ob o ob o';
says ｢sub q1 { "o" }; { { my sub q1 { "i" }; q1() }; say "ab".subst(/./, { q1() }); say (gather take q1()).join }｣,
    'ob o';
says ｢sub q1 { "o" }; sub w { { my sub q1 { "i" }; q1() }; my &c = { EVAL "q1()" }; say c() }; w(); w()｣,
    'o o';
says ｢class C1 { has $.a = q1() }; our sub q1 { "o" }; { my sub q1 { "i" }; multi g(Int $x) { q1() }; say C1.new.a }; say C1.new.a｣,
    'o o';
says ｢class C1 { has $.a = { q1() }() }; our sub q1 { "o" }; { my sub q1 { "i" }; sub g { q1() }; say C1.new.a }; say C1.new.a｣,
    'o o';
says ｢our sub q1 { "o" }; class C1 { has $.a = q1() }; { my sub q1 { "i" }; sub g { q1() }; say C1.new.a }; say C1.new.a｣,
    'o o';
says ｢our sub q1 { "o" }; class C1 { method a { q1() } }; { my sub q1 { "i" }; sub g { q1() }; say C1.new.a }; say C1.new.a｣,
    'o o';
says ｢our sub q1 { "o" }; my &c = { q1() }; { my sub q1 { "i" }; sub g { q1() }; say c() }; say c()｣,
    'o o';
says ｢sub q1 is export { "o" }; class C1 { has $.a = q1() }; { my sub q1 { "i" }; sub g { q1() }; say C1.new.a }; say C1.new.a｣,
    'o o';
says ｢multi q1() { "o" }; { if 1 { sub q1 { "i" }; q1() }; say "ab".subst(/./, { q1() }) }｣,
    'ob';
says ｢multi q1() { "o" }; { if 1 { sub q1 { "i" }; q1() }; say (gather take q1()).join }｣,
    'o';
says ｢multi q1() { "o" }; { if 1 { sub q1 { "i" }; q1() }; my &c = { q1() }; say c() }｣,
    'o';
says ｢multi q1() { "o" }; { { my sub q1 { "i" }; q1() }; class K { has $.a = q1(); method m { { q1() }() } }; say K.new.a, K.new.m }｣,
    'oo';
says ｢{ { my sub q1 { "i" }; q1() }; class K { method m { { q1() }() } }; say K.new.m }; multi q1() { "o" }｣,
    'o';
says ｢sub w { multi q1() { "o" }; { my sub q1 { "i" }; my &c = { q1() }; say c() }; my &d = { q1() }; say d() }; w(); w()｣,
    'i o i o';
says ｢sub w { multi q1() { "o" }; if 1 { my sub q1 { "i" }; say q1() }; my &d = { q1() }; say d() }; w(); w()｣,
    'i o i o';
says ｢sub w { if 1 { my sub q1 { "a" }; say q1() }; if 1 { multi q1() { "b" }; my &d = { q1() }; say d() } }; w(); w()｣,
    'a b a b';
says ｢if 1 { my sub q1 { "a" }; say q1() }; if 1 { multi q1() { "b" }; my &d = { q1() }; say d() }｣,
    'a b';
says ｢if 1 { my sub q1 { "a" }; say q1() }; if 1 { sub q1 { state $x = "b" }; my &d = { q1() }; say d() }｣,
    'a b';
says ｢class A { method w { multi q1() { "o" }; if 1 { my sub q1 { "i" }; say q1() }; my &d = { q1() }; say d(); class K { has $.a = q1() }; say K.new.a } }; A.w; A.w｣,
    'i o o i o o';
says ｢{ multi q1() { "o" }; if 1 { my sub q1 { "i" }; say q1() }; my &d = { q1() }; say d(); class K { has $.a = q1() }; say K.new.a; { my sub q1 { "z" }; say d() } }｣,
    'i o o o';
says ｢{ for ^2 { my sub q1 { "i" }; q1() }; my $c = -> $x = q1() { $x }; say $c() }; sub q1() { "o" }｣,
    'o';
says ｢multi q1() { "o" }; { for ^2 { my sub q1 { "i" }; q1() }; my $c = -> $x = q1() { $x }; say $c() }｣,
    'o';
says ｢{ for ^2 { my sub q1 { "i" }; q1() }; class K { method m { q1() } }; say K.m }; multi q1() { "o" }｣,
    'o';
says ｢multi q1() { "o" }; { for ^2 { my sub q1 { "i" }; q1() }; class K { has $.a = q1() }; say K.new.a }｣,
    'o';
says ｢my token q1 { "o" }; { { my token q1 { "i" }; say "i" ~~ /<q1>/ }; my &c = { so "o" ~~ /<q1>/ }; say c() }｣,
    '｢i｣ q1 => ｢i｣ True';
says ｢my regex q1 { "o" }; sub w { { my regex q1 { "i" }; say so "i" ~~ /<q1>/ }; class K { has $.a = so "o" ~~ /<q1>/ }; say K.new.a }; w(); w()｣,
    'True True True True';
says ｢sub infix:<§>($a, $b) { "o" }; sub w { { my sub infix:<§>($a, $b) { "i" }; say 1 § 2 }; my sub g2 { 1 § 2 }; say g2(); class K { has $.a = (1,).map({ $_ § 2 }).join }; say K.new.a }; w(); w()｣,
    'i o o i o o';
says ｢proto q1(|) { * }; multi q1() { "o" }; { for ^2 { my sub q1 { "i" }; q1() }; my $c = { q1() }; say $c() }｣,
    'o';
says ｢proto q1(|) { * }; multi q1() { "o" }; multi q1(Int) { "n" }; { { multi q1(Str) { "s" }; say q1("a") }; my $c = { q1(1) }; say $c(); class K { has $.a = q1(1) }; say K.new.a }｣,
    's n n';
says ｢my regex q1 { "o" }; sub w { { my regex q1 { "i" }; say so "i" ~~ /<q1>/ }; my sub g { so "o" ~~ /<q1>/ }; say g() }; w(); w()｣,
    'True True True True';
says ｢my regex q1 { "o" }; sub w { { my regex q1 { "i" }; say so "i" ~~ /<q1>/ }; class K { method m { so "o" ~~ /<q1>/ } }; say K.m }; w(); w()｣,
    'True True True True';
says ｢sub bb { "T" }; sub w { { sub bb { "in" }; say "x" }; say &bb(); my $c = &bb; say $c() }; w; w｣,
    'x T T x T T';
says ｢sub bb { "T" }; sub w { my &cc = { bb() }; say cc(); { sub bb { "in" }; say "x" };  say cc() }; w; w｣,
    'T x T T x T';
says ｢sub bb { "T" }; sub w { { my $y = "in"; sub bb { $y }; say bb() }; my &cc = { bb() }; say cc() }; w; w｣,
    'in T in T';
says ｢sub bb { "T" }; sub w { if 1 { sub bb { "in" }; say "x" }; my &cc = { bb() }; say cc() }; w; w｣,
    'x T x T';
says ｢sub bb { "T" }; sub w { for 1 { sub bb { "in" }; say "x" }; my &cc = { bb() }; say cc() }; w; w｣,
    'x T x T';
says ｢sub bb { "T" }; my $w = { { sub bb { "in" }; say "x" }; my &cc = { bb() }; say cc() }; $w(); $w()｣,
    'x T x T';
says ｢{ sub bb { "T" }; sub w { { sub bb { "in" }; say "x" }; my &cc = { bb() }; say cc() }; w; w }｣,
    'x T x T';
says ｢sub bb { "T" }; sub w { { sub bb { "in" }; say "x" }; my &cc = { EVAL 'bb()' }; say cc() }; w; w｣,
    'x T x T';
says ｢sub bb { "T" }; sub w { { sub bb { "in" }; say "x" }; say EVAL 'bb()' }; w; w｣,
    'x T x T';
says ｢sub bb { "T" }; sub w { { { sub bb(*@) { "in" }; say "x" }; say (&bb)(); my &cc = { &bb() }; say cc(); my &dd = { bb() }; say dd(); say (1,).map({ bb() }) } }; w; w｣,
    'x T T T (T) x T T T (T)';
says ｢sub bb { "T" }; { { sub bb { "in" }; bb() }; my &cc = { bb() }; say cc() }｣,
    'T';
says ｢sub bb { "T" }; sub w { { { sub bb(*@) { "in" }; say "x" }; my &dd = { bb() }; say dd() } }; w; w｣,
    'x T x T';
says ｢sub fq { "o" }; class C1 { has $.a = (1, 2).map({ fq() }).join }; { my sub fq { "i1" }; multi g(Int $x) { fq(|()) }; say C1.new.a }; say C1.new.a｣,
    'oo oo';
says ｢sub fq { "o" }; class C1 { has $.a = fq() }; { my sub fq { "i1" }; our sub g { fq() }; say C1.new.a }; say C1.new.a｣,
    'o o';
says ｢sub fq { "o" }; class C1 { method m { { fq() }() } }; { my sub fq { "i1" }; multi g(Int $x) { fq() }; say C1.m }; say C1.m｣,
    'o o';
says ｢sub fq { "o" }; sub h($x = (1,).map({ fq() }).join) { $x }; { my sub fq { "i1" }; multi g(Int $x) { fq() }; say h() }; say h()｣,
    'o o';
