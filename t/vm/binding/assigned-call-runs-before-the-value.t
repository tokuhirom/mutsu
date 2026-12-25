use Test;

# `f() = v` calls `f` before it evaluates `v`, and does not evaluate `v` when
# `f` dies.
plan 59;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @log; my @x; sub a is rw { @log.push("a "); @x }; sub b { @log.push("b "); 3 }; a() = b(), b(); @log.push((@x).gist); @log.join("|") })).raku,
    Q｢"a |b |b |[3 3]"｣;
is (e({ my @log; my %x; sub a is rw { @log.push("a "); %x }; sub b { @log.push("b "); 3 }; a() = (b() => 1); @log.push((%x).gist); @log.join("|") })).raku,
    Q｢"a |b |\{3 => 1}"｣;
is (e({ my @log; my $x; sub a is rw { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; @log.push(((a() = b())).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; sub a { @log.push("a "); 10 }; sub b { @log.push("b "); 3 }; try { a() = b() }; @log.push(($!.message).gist); @log.join("|") })).raku,
    Q｢"a |b |Cannot modify an immutable Int (10)"｣;
is (e({ my @log; my $x; sub a($p) is rw { @log.push("a$p "); $x }; sub b($p) { @log.push("b$p "); 3 }; a(b(1)) = b(2); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"b1 |a3 |b2 |3"｣;
is (e({ my @log; my $x = 1; my $y = 1; sub a is rw { $y++; $x }; a() = $y; @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @log; class B8 { has $.x is rw; method m is rw { @log.push("a "); $!x } }; sub b { @log.push("b "); 3 }; my $o = B8.new; $o.m = b(); @log.push(($o.x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; class B9 { has $.x is rw }; sub b { @log.push("b "); 3 }; my $o = B9.new; $o.x = b(); @log.push(($o.x).gist); @log.join("|") })).raku,
    Q｢"b |3"｣;
is (e({ my @log; my @a = 1,2; class C10 { method m($i) is rw { @log.push("a "); @a[$i] } }; sub b { @log.push("b "); 3 }; C10.new.m(1) = b(); @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"a |b |[1 3]"｣;
is (e({ my @log; my @a = 1,2; class C11 { method m is rw { @log.push("a "); @a } }; sub b { @log.push("b "); 3 }; C11.new.m = b(), 5; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"a |b |[3 5]"｣;
is (e({ my @log; class C12 { has @.a is rw; method m { @log.push("a "); @!a } }; sub b { @log.push("b "); 3 }; my $o = C12.new; $o.m = b(), 5; @log.push(($o.a).gist); @log.join("|") })).raku,
    Q｢"a |b |[3 5]"｣;
is (e({ my @log; my $s = "abc"; sub b { @log.push("b "); "ZZ" }; substr-rw($s, 1, 1) = b(); @log.push(($s).gist); @log.join("|") })).raku,
    Q｢"b |aZZc"｣;
is (e({ my @log; my $p = Proxy.new(FETCH => -> $ { @log.push("F "); 1 }, STORE => -> $, $v { @log.push("S$v ") }); sub a is rw { @log.push("a "); $p }; sub b { @log.push("b "); 3 }; a() = b(); @log.push(("").gist); @log.join("|") })).raku,
    Q｢"F |a |b |"｣;
is (e({ my @log; my $x; my $c = sub () is rw { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; $c() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; my $c = sub () is rw { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; $c.() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; class D18 { method CALL-ME is rw { @log.push("a "); $x } }; sub b { @log.push("b "); 3 }; D18.new.() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; class D19 { method !p is rw { @log.push("a "); $x }; method g { self!p = b() } }; sub b { @log.push("b "); 3 }; D19.new.g; @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my Int $x; sub a is rw { @log.push("a "); $x }; sub b { @log.push("b "); "s" }; try { a() = b() }; @log.push(($!.^name).gist); @log.join("|") })).raku,
    Q｢"a |b |X::TypeCheck::Assignment"｣;
is (e({ my @log; sub a { @log.push("a "); die "x" }; sub b { @log.push("b "); 3 }; try { a() = b() }; @log.push(($!.message).gist); @log.join("|") })).raku,
    Q｢"a |x"｣;
is (e({ my @log; my $x; class D22 { method m is rw { @log.push("a "); $x } }; sub o { @log.push("o "); D22 }; sub b { @log.push("b "); 3 }; o().m = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"o |a |b |3"｣;
is (e({ my @log; my $x = 5; sub a is rw { @log.push("a "); $x }; a() = a() + 1; @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |a |6"｣;
is (e({ my @log; my ($x, $y); sub a is rw { @log.push("a "); $x }; sub b is rw { @log.push("b "); $y }; sub c { @log.push("c "); 3 }; a() = b() = c(); @log.push(($x, $y).gist); @log.join("|") })).raku,
    Q｢"a |b |c |(3 3)"｣;
is (e({ my @log; my $x; class D25 { method m is rw { @log.push("a "); $x } }; my $n = "m"; sub b { @log.push("b "); 3 }; D25."$n"() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my @l = 1,2; sub b { @log.push("b "); 9 }; @l.head = b(); @log.push((@l).gist); @log.join("|") })).raku,
    Q｢"b |[9 2]"｣;
is (e({ my @log; my $x; class D27 { method m is rw { @log.push("a "); $x } }; sub b { @log.push("b "); 3 }; .m = b() given D27; @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; class D28 { method m { @log.push("a "); 10 } }; sub b { @log.push("b "); 3 }; try { D28.new.m = b() }; @log.push(($!.message).gist); @log.join("|") })).raku,
    Q｢"a |b |Cannot modify an immutable Int (10)"｣;
is (e({ my @log; class D29 { has $.x }; sub b { @log.push("b "); 3 }; try { D29.new.x = b() }; @log.push(($!.message).gist); @log.join("|") })).raku,
    Q｢"b |Cannot modify an immutable 'Any' type object"｣;
is (e({ my @log; my $x; multi a(Int $n) is rw { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; a(1) = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; class D31 { has Int $.x is rw; method m is rw { @log.push("a "); $!x } }; sub b { @log.push("b "); "s" }; my $o = D31.new(x => 1); try { $o.m = b() }; @log.push(($!.^name, $o.x).gist); @log.join("|") })).raku,
    Q｢"a |b |(X::TypeCheck::Assignment 1)"｣;
is (e({ my @log; class D32 { has $.x is rw is default(7); method m is rw { @log.push("a "); $!x } }; sub b { @log.push("b "); Nil }; my $o = D32.new(x => 1); $o.m = b(); @log.push(($o.x).gist); @log.join("|") })).raku,
    Q｢"a |b |7"｣;
is (e({ my @log; class D33 { has $.x is rw }; my $o = D33.new(x => 1); my $p = $o; $o.x = ($o = D33.new(x => 5)).x; @log.push(($o.x, $p.x).gist); @log.join("|") })).raku,
    Q｢"(5 5)"｣;
is (e({ my @log; class D35 { method m is rw { @log.push("a "); die "q" } }; sub b { @log.push("b "); 3 }; try { D35.new.m = b() }; @log.push(($!.message).gist); @log.join("|") })).raku,
    Q｢"a |q"｣;
is (e({ my @log; class D36 { has %.h; method m($k) is rw { @log.push("a "); %!h{$k} } }; sub b { @log.push("b "); 3 }; my $o = D36.new; $o.m("z") = b(); @log.push(($o.h).gist); @log.join("|") })).raku,
    Q｢"a |b |\{z => 3}"｣;
is (e({ my @log; class D37 { has $.x is rw; method m is rw { $!x //= 4; $!x } }; my $o = D37.new; $o.m = $o.m + 1; @log.push(($o.x).gist); @log.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @log; class D38 { has $!x; method m is rw { @log.push("a "); Proxy.new(FETCH => { 1 }, STORE => -> $, $v { @log.push("S$v ") }) } }; sub b { @log.push("b "); 3 }; D38.new.m = b(); @log.push(("").gist); @log.join("|") })).raku,
    Q｢"a |b |S3 |"｣;
is (e({ my @log; my @o = class D39 { has $.x is rw; method m is rw { @log.push("a "); $!x } }.new; sub b { @log.push("b "); 3 }; @o[0].m = b(); @log.push((@o[0].x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my %h; %h<a><b> = class D40 { has $.x is rw; method m is rw { @log.push("a "); $!x } }.new; sub b { @log.push("b "); 3 }; %h<a><b>.m = b(); @log.push((%h<a><b>.x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; my $c = { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; $c() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my @a = 3,4; sub f($i) is rw { @a[$i] }; my $i = 0; f($i) = ++$i; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[1 4]"｣;
is (e({ my @log; my @a = 3,4; class D43 { method f($i) is rw { @a[$i] } }; my $i = 0; D43.f($i++) = $i; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[1 4]"｣;
is (e({ my @log; my @x = 1; sub f { @log.push("a "); @x }; sub b { @log.push("b "); 3 }; f() = b(), 4; @log.push((@x).gist); @log.join("|") })).raku,
    Q｢"a |b |[3 4]"｣;
is (e({ my @log; my $s = "abc"; sub b { @log.push("b "); 7 }; try { uc($s) = b() }; @log.push(($!.message).gist); @log.join("|") })).raku,
    Q｢"b |Cannot modify an immutable Str (ABC)"｣;
is (e({ my @log; my ($p, $q); sub f($w) is rw { @log.push("f "); $w ?? $p !! $q }; sub g is rw { @log.push("g "); $q }; f(1) = g() = 8; @log.push(($p, $q).gist); @log.join("|") })).raku,
    Q｢"f |g |(8 8)"｣;
is (e({ my @log; role R47 { method m is rw { @log.push("a "); $!x }; has $.x is rw }; class D47 does R47 {}; sub b { @log.push("b "); 3 }; my $o = D47.new; $o.m = b(); @log.push(($o.x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; class D48 { has $.d handles <x>; }; class D48b { has $.x is rw }; sub b { @log.push("b "); 3 }; my $o = D48.new(d => D48b.new); $o.x = b(); @log.push(($o.x).gist); @log.join("|") })).raku,
    Q｢"b |3"｣;
is (e({ my @log; my $x; class D49 { method m is rw { @log.push("a "); $x } }; D49.^lookup("m").wrap(method () is rw { @log.push("w "); callsame }); sub b { @log.push("b "); 3 }; D49.m = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"w |a |b |3"｣;
is (e({ my @log; my $x; sub a is rw { @log.push("a "); return-rw $x }; sub b { @log.push("b "); 3 }; a() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; sub a is rw { @log.push("a "); $x }; a() = do { @log.push("b "); 3 }; @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; sub a is rw { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; a() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; my &a = sub () is rw { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; a() = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; class A51 { method m is rw { @log.push("a "); $x } }; sub b { @log.push("b "); 3 }; A51.m = b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my $x; sub a is rw { @log.push("a "); $x }; sub b { @log.push("b "); 3 }; a() += b(); @log.push(($x).gist); @log.join("|") })).raku,
    Q｢"a |b |3"｣;
is (e({ my @log; my @x; sub a { @log.push("a "); 1 }; sub b { @log.push("b "); 3 }; @x[a()] = b(); @log.push((@x).gist); @log.join("|") })).raku,
    Q｢"a |b |[(Any) 3]"｣;
is (e({ my @log; my $v = 1; multi f(Int $x) is rw { callsame }; multi f($x) is rw { $v }; f(3) = 4; @log.push(($v).gist); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; my $v = 1; multi f(Int $x) is rw { nextsame }; multi f($x) is rw { $v }; f(3) = 4; @log.push(($v).gist); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; my $v = 1; multi f(Int $x) is rw { my $c := callsame; $c }; multi f($x) is rw { $v }; f(3) = 4; @log.push(($v).gist); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; my $v = 1; multi f(Int $x) is rw { my $c := callsame; $c }; multi f($x) is rw { $v }; f(3)++; @log.push(($v).gist); @log.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @log; my $v = 1; multi f(Int $x) is rw { callsame }; multi f($x) is rw { $v }; f(3) += 4; @log.push(($v).gist); @log.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @log; my $v = 1; class C { multi method f(Int $x) is rw { callsame }; multi method f($x) is rw { $v } }; C.f(3) = 4; @log.push(($v).gist); @log.join("|") })).raku,
    Q｢"4"｣;
